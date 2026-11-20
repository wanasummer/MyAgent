;;;; lisp/context-manager.lisp
;;;; 上下文压缩器：head + omit + tail（主流 micro-compaction 做法）
;;;; DeepSeek 前缀缓存优化：追加式历史 / 惰性压缩 / 幂等省略 / 命中率观测

(in-package :cl-user)

;;; ── 参数 ─────────────────────────────────────────────

(defparameter *ctx-max-prompt-chars* 800000
  "触发消息级压缩的硬阈值（约 300k tokens，占 1M 窗口约 30%）。低于此值只做单条工具结果的 head/omit/tail。
    可用 MYAGENT_COMPACT_CHARS 覆盖；换用小窗口模型（128K）时应下调到 120000 左右。")

(defun ctx-compact-threshold ()
  "实际生效的消息级压缩阈值：MYAGENT_COMPACT_CHARS（.env 或系统环境变量）优先，否则用 *ctx-max-prompt-chars*；
   *ctx-max-prompt-chars* 被 eval_lisp 改成 nil / 非数值 / 非正数时退回 800000，保证本函数恒返回正数。"
  (or (let ((v (and (fboundp 'get-env)
                    (ignore-errors (get-env "MYAGENT_COMPACT_CHARS")))))
        (and v (let ((n (ignore-errors (parse-integer v))))
                 (and n (plusp n) n))))
      (if (and (numberp *ctx-max-prompt-chars*) (plusp *ctx-max-prompt-chars*))
          *ctx-max-prompt-chars*
          800000)))

(defparameter *ctx-hysteresis* 1.5
  "压缩后再增长 50% 才允许二次压缩，尽量拉长两次前缀重写之间的间隔，少打掉 DeepSeek 缓存。")

(defparameter *ctx-head-messages* 3
  "消息级压缩时原样保留的头部消息数（首条用户任务 + 最初的动作锚点）。")

(defparameter *ctx-tail-messages* 12
  "消息级压缩时原样保留的尾部消息数（最近约 6 轮完整上下文）。")

(defparameter *ctx-summary-max-chars* 6000
  "被省略中段生成的结构化摘要最大字符数。")

(defparameter *ctx-chars-per-token* 2.6
  "中英混合内容的字符/token 估算系数（仅用于日志与阈值判断）。")

(defparameter *ctx-omit-marker* "[...已省略中间"
  "省略标记；用于幂等判断，已省略过的内容不再二次截断。")

(defparameter *ctx-tier-small* 16000
  "工具结果不超过该长度时原样保留（小结果不裁剪以保持字节稳定、利于缓存复用）。")

(defparameter *ctx-tier-mid* 40000
  "工具结果不超过该长度时使用中档 head/tail，超过则用紧凑档。")

(defparameter *ctx-log* t
  "是否打印压缩与缓存统计日志。")

(defparameter *ctx-log-turn-line* nil
  "是否每轮打印上下文规模与缓存命中明细。
   默认关闭：每轮的数字明细噪声大，改为任务结束时统一汇总一次。
   需要排查缓存命中或上下文膨胀时，用 eval_lisp 把它设为 t。")

(defvar *ctx-compactions* 0)
(defvar *ctx-chars-after-compact* 0)
(defvar *ctx-run-cache-hit* 0)
(defvar *ctx-run-cache-miss* 0)

(defvar *ctx-last-prompt-tokens* 0
  "上一轮实际发送给模型的 prompt token 数（cache_read + 未命中部分）。")

(defvar *ctx-last-prompt-chars* 0
  "上一轮消息体的字符数估算。")

(defvar *ctx-session-cache-hit* 0)
(defvar *ctx-session-cache-miss* 0)
(defvar *ctx-session-requests* 0)

;;; ── 裁剪可逆快照（只写自省专属目录，不改真实注入）──────────

(defun ctx-fnv1a-hex (s)
  "纯函数：64 位 FNV-1a 哈希转 16 位大写十六进制；非字符串按空串处理。"
  (let ((h #xCBF29CE484222325))
    (when (stringp s)
      (loop for ch across s
            do (setf h (logand #xFFFFFFFFFFFFFFFF
                               (* (logxor h (char-code ch)) #x100000001B3)))))
    (format nil "~16,'0X" h)))

(defun ctx-self-memory-path-p (path)
  "纯函数：判断路径是否落在自省专属记忆目录内，正反斜杠均视为分隔符；
   路径含 .. 段时一律拒绝，防止用相对跳转逃逸隔离目录写入主进程记忆；
   同名后缀目录（如 self-iteration-memory-backup）不算命中，避免越界写入。"
  (let* ((p (and (stringp path) (substitute #\/ #\\ path)))
         (wrapped (and p (concatenate 'string "/" p "/")))
         (marker ".myagent/self-iteration-memory")
         (pos (and p (search marker p))))
    (when (and pos (not (search "/../" wrapped)))
      (let ((end (+ pos (length marker))))
        (and (or (= pos 0) (char= #\/ (char p (1- pos))))
             (or (>= end (length p)) (char= #\/ (char p end))))))))

(defun ctx-trim-snapshot-entries (messages kept-count)
  "纯函数：保留前 kept-count 条，其余消息生成快照条目（序号、角色、哈希前 12 位、内容前 80 字符）。"
  (let* ((msgs (if (listp messages) messages nil))
         (keep (if (and (integerp kept-count) (>= kept-count 0)) kept-count 0)))
    (loop for m in msgs
          for i from 1
          for n from 0
          when (>= n keep)
            collect (let* ((role (or (ignore-errors (ctx-role m)) 'unknown))
                           (text (or (ignore-errors
                                       (with-output-to-string (out)
                                         (dolist (b (ignore-errors (ctx-blocks m)))
                                           (let ((tx (ignore-errors (ctx-get b "text"))))
                                             (when (stringp tx) (write-string tx out))))))
                                     ""))
                           (hash (ctx-fnv1a-hex text)))
                      (list :index i :role role
                            :hash (subseq hash 0 (min 12 (length hash)))
                            :snippet (subseq text 0 (min 80 (length text))))))))

(defun ctx-trim-snapshot-line (e)
  "纯函数：把一条快照条目渲染为制表符分隔的单行。"
  (let* ((snippet (let ((s (getf e :snippet)))
                    (if (stringp s) s "")))
         (single-line
          (substitute #\Space #\Newline
            (substitute #\Space #\Return
              (substitute #\Space #\Tab snippet)))))
    (format nil "~D~C~A~C~A~C~A"
            (getf e :index) #\Tab (getf e :role) #\Tab
            (getf e :hash) #\Tab single-line)))

(defun ctx-trim-snapshot-write (entries path)
  "把裁剪快照写入自省专属目录中的单个文件；路径不在该目录内时拒绝并返回 nil。"
  (when (and (listp entries) (ctx-self-memory-path-p path))
    (ignore-errors
      (ensure-directories-exist (pathname path))
      (with-open-file (out path :direction :output :if-exists :supersede
                                :if-does-not-exist :create)
        (format out "# ctx-trim-snapshot ~D~%" (get-universal-time))
        (dolist (e entries)
          (format out "~A~%" (ctx-trim-snapshot-line e))))
      path)))

(defun ctx-trim-snapshot-read (path)
  "从自省专属目录快照文件读回被裁消息行，跳过注释与空行；路径非法或文件不存在时返回 nil。"
  (when (and (stringp path) (ctx-self-memory-path-p path) (probe-file path))
    (ignore-errors
      (with-open-file (in path :direction :input)
        (loop for line = (read-line in nil nil)
              while line
              when (and (plusp (length line)) (char/= #\# (char line 0)))
                collect line)))))

(defun ctx-trim-snapshot-report (messages kept-count path &key write)
  "只读优先入口：生成被裁消息快照；write 为真时同时写入自省专属目录。返回条目列表。"
  (let ((entries (ctx-trim-snapshot-entries messages kept-count)))
    (when write (ctx-trim-snapshot-write entries path))
    entries))

;;; ── 基础读取工具 ─────────────────────────────────────

(defun ctx-get (block key)
  (when (hash-table-p block) (ignore-errors (jget block key))))

(defun ctx-type (block)
  (let ((ty (ctx-get block "type"))) (and (stringp ty) ty)))

(defun ctx-role (msg)
  (let ((r (ctx-get msg "role"))) (and (stringp r) r)))

(defun ctx-blocks (msg)
  (let ((c (ctx-get msg "content")))
    (cond ((null c) nil)
          ((stringp c) (list (jobj "type" "text" "text" c)))
          ((vectorp c) (coerce c 'list))
          ((listp c) c)
          ;; 服务端偶有把 content 直接给成单个块对象（未包成数组）的返回；
          ;; 不归一化会被当成「空内容」，字符/token 估算偏低导致压缩触发过晚，摘要也会显示为空。
          ((hash-table-p c) (list c))
          (t nil))))

;;; ── 只读回查指针表（不改写压缩摘要、不写主记忆）──────────

(defun ctx-lookup-pointer-build (messages &optional (start-index 1))
  "纯函数：把被压缩中段消息归一化为只读回查指针（原索引、角色、内容指纹、原文）。
   非列表入参按空表处理；起始原索引取 start-index；不修改入参也不写盘。"
  (let ((msgs (if (listp messages) messages nil))
        (base (if (and (integerp start-index) (>= start-index 0)) start-index 1)))
    (loop for m in msgs
          for n from 0
          collect (let* ((role (or (ignore-errors (ctx-role m)) 'unknown))
                         (text (or (ignore-errors
                                     (with-output-to-string (out)
                                       (dolist (b (let ((bs (ignore-errors (ctx-blocks m))))
                                                    (if (listp bs) bs nil)))
                                         (let ((tx (ignore-errors (ctx-get b "text"))))
                                           (when (stringp tx) (write-string tx out))))))
                                   "")))
                    (list :index (+ base n) :role role
                          :fingerprint (ctx-fnv1a-hex text)
                          :text text)))))

(defun ctx-lookup-stale-p (entry)
  "纯函数：条目结构完整但内容指纹与原文重算不一致即返回 t。"
  (and (listp entry)
       (stringp (getf entry :text))
       (not (equal (getf entry :fingerprint)
                   (ctx-fnv1a-hex (getf entry :text))))))

(defun ctx-lookup-by-index (pointer-table index)
  "纯函数：按索引从只读指针表取回原文、stale 标记与指纹；未命中返回 nil、t、nil。"
  (let* ((table (if (listp pointer-table) pointer-table nil))
         (hit (and (integerp index)
                   (find index table
                         :key (lambda (e) (and (listp e) (getf e :index)))))))
    (if (and hit (stringp (getf hit :text)))
        (values (getf hit :text)
                (ctx-lookup-stale-p hit)
                (getf hit :fingerprint))
        (values nil t nil))))

(defun ctx-lookup-pointer-self-check ()
  "只读自检：空表回查必须走 stale 分支，构建与取回均不写盘。"
  (multiple-value-bind (text stale fp)
      (ctx-lookup-by-index (ctx-lookup-pointer-build nil) 1)
    (and (null text) (eq stale t) (null fp))))

(ignore-errors (ctx-lookup-pointer-self-check))

(defun ctx-lookup-snapshot-sorted (pointer-table)
  "纯函数：返回按索引升序排序的指针表副本；非列表按空表处理，不修改入参。"
  (stable-sort (copy-list (if (listp pointer-table) pointer-table nil)) #'<
               :key (lambda (e)
                      (if (and (listp e) (integerp (getf e :index)))
                          (getf e :index)
                          0))))

(defun ctx-lookup-snapshot-fingerprint (pointer-table)
  "纯函数：对排序后的指针表生成稳定指纹，连续两次调用结果一致且不修改入参。"
  (let ((sorted (ctx-lookup-snapshot-sorted pointer-table)))
    (ctx-fnv1a-hex
     (with-output-to-string (out)
       (let ((*print-readably* t) (*print-pretty* nil)
             (*print-circle* nil) (*print-length* nil) (*print-level* nil))
         (dolist (e sorted)
           (when (listp e)
             (prin1 (list (getf e :index) (getf e :role)
                          (getf e :fingerprint) (getf e :text))
                    out))))))))

(defun ctx-lookup-snapshot-line (e)
  "纯函数：把一条指针渲染为可 read 回的单行 s 表达式；非列表返回 nil。"
  (when (listp e)
    (with-output-to-string (out)
      (let ((*print-readably* t) (*print-pretty* nil) (*print-circle* nil)
            (*print-length* nil) (*print-level* nil))
        (prin1 (list (getf e :index) (getf e :role)
                     (getf e :fingerprint) (getf e :text))
               out)))))

(defun ctx-lookup-snapshot-parse-line (line)
  "纯函数：把导出单行解析回指针条目；结构不符或读取失败返回 nil。"
  (when (and (stringp line) (plusp (length line)))
    (let ((*read-eval* nil))
      (handler-case
          (let ((form (read-from-string line nil nil)))
            (when (and (listp form) (= (length form) 4)
                       (integerp (first form))
                       (stringp (third form)))
              (list :index (first form) :role (second form)
                    :fingerprint (third form) :text (fourth form))))
        (error () nil)))))

(defun ctx-lookup-snapshot-export (pointer-table path)
  "把只读指针表导出为自省专属目录下的单文件快照；路径越界时拒绝并返回 nil。"
  (when (and (listp pointer-table) (stringp path) (ctx-self-memory-path-p path))
    (ignore-errors
      (ensure-directories-exist (pathname path))
      (with-open-file (out path :direction :output :if-exists :supersede
                                :if-does-not-exist :create)
        (format out "# ctx-lookup-snapshot ~A~%"
                (ctx-lookup-snapshot-fingerprint pointer-table))
        (dolist (e (ctx-lookup-snapshot-sorted pointer-table))
          (let ((line (ctx-lookup-snapshot-line e)))
            (when line (format out "~A~%" line)))))
      path)))

(defun ctx-lookup-snapshot-load (path)
  "从自省专属目录读回快照指针表；路径非法或文件缺失返回 nil。"
  (when (and (stringp path) (ctx-self-memory-path-p path) (probe-file path))
    (ignore-errors
      (with-open-file (in path :direction :input)
        (loop for line = (read-line in nil nil)
              while line
              append (let ((entry (ctx-lookup-snapshot-parse-line line)))
                       (if entry (list entry) nil)))))))

(defun ctx-lookup-snapshot-replay (path index)
  "按索引从快照文件回查：返回原文、stale 与指纹；文件缺失或指纹漂移时 stale 为 t。"
  (let ((table (ctx-lookup-snapshot-load path)))
    (if table
        (ctx-lookup-by-index table index)
        (values nil t nil))))

(defun ctx-str-len (x)
  (cond ((null x) 0)
        ((stringp x) (length x))
        ((or (hash-table-p x) (listp x) (vectorp x))
         (length (or (ignore-errors (json-encode x)) "")))
        (t (length (princ-to-string x)))))

(defun ctx-messages-chars (messages)
  "估算消息序列的字符规模（文本 + 推理块 + 工具参数 + 工具结果）。
   推理块（thinking / reasoning_content）体积可能很大，漏算会让字符与 token 估算偏低，
   导致消息级压缩触发过晚，故一并计入。"
  (loop for m in (if (listp messages) messages nil)
        sum (or (ignore-errors
                  (loop for b in (ctx-blocks m)
                        sum (+ (ctx-str-len (ctx-get b "text"))
                               (ctx-str-len (ctx-get b "thinking"))
                               (ctx-str-len (ctx-get b "reasoning_content"))
                               (ctx-str-len (ctx-get b "content"))
                               (ctx-str-len (ctx-get b "input")))))
                0)))

(defun ctx-tokens (chars)
  "字符数换算 token 估算值；入参为 nil 或系数被改成非正数时退回默认 2.6，避免除零中断日志与状态栏。"
  (let ((c (if (and (numberp *ctx-chars-per-token*) (plusp *ctx-chars-per-token*))
               *ctx-chars-per-token*
               2.6))
        (n (if (numberp chars) chars 0)))
    (round (/ (float n 1.0) c))))

(defun ctx-token-estimate-drift (chars actual-tokens)
  "纯函数：比较字符估算 token 与实际 usage token 的偏差，返回 plist；数据不足返回 nil。
   :chars-per-token 为按本轮实测反推的系数建议值，仅供人工校准参考，本函数不改写任何全局参数。"
  (let* ((n (if (and (numberp chars) (plusp chars)) chars 0))
         (actual (cond ((and (integerp actual-tokens) (>= actual-tokens 0)) actual-tokens)
                       ((and (numberp actual-tokens) (plusp actual-tokens))
                        (round actual-tokens))
                       (t 0)))
         (est (ctx-tokens n)))
    (when (and (plusp n) (plusp est) (plusp actual))
      (list :estimated est
            :actual actual
            :ratio (/ (float actual 1.0) (float est 1.0))
            :chars-per-token
            (/ (round (* 10 (/ (float n 1.0) (float actual 1.0)))) 10.0)))))

;;; ── 文本级 head + omit + tail ────────────────────────

(defun ctx-line-start (s pos)
  "返回 pos 所在行的行首位置（不在行中间切断）。"
  (let* ((pos (max 0 (min pos (length s))))
         (nl (position #\Newline s :end pos :from-end t)))
    (if nl (1+ nl) 0)))

(defun ctx-line-end (s pos)
  "返回 pos 之后第一个换行的位置，确保 head 以整行结束。"
  (let* ((pos (max 0 (min pos (length s))))
         (nl (position #\Newline s :start pos)))
    (or nl (length s))))

(defun ctx-omit-marker-string ()
  "纯函数：返回省略标记的安全字符串；*ctx-omit-marker* 被 eval_lisp 改成 nil、非字符串或空串时退回默认值，避免 search 抛类型错误中断工具结果定型。"
  (if (and (stringp *ctx-omit-marker*) (plusp (length *ctx-omit-marker*)))
      *ctx-omit-marker*
      "[...已省略中间"))

(defun elide-middle-text (s head tail &optional (label "内容"))
  "保留头 head 字符、尾 tail 字符，中间替换为省略标记；幂等。非字符串入参原样返回；head/tail 非整数或负数时按默认值归一，不抛类型错误。"
  (let* ((head (if (and (integerp head) (>= head 0)) head 4000))
         (tail (if (and (integerp tail) (>= tail 0)) tail 1200))
         (len (if (stringp s) (length s) 0))
         (marker (ctx-omit-marker-string)))
    (if (or (<= len (+ head tail 400))
            (search marker s))
        s
        (let* ((he (ctx-line-end s head))
               (ts (ctx-line-start s (- len tail)))
               ;; 无换行（压缩后的 JSON / base64 / 单行日志）时行锚点会退化，改用硬字符切分
               ;; 行锚点仅在能稳定逼近目标切点时保留：换行稀疏时 ts 会停在极左，
               ;; 尾部几乎全留、省略形同虚设，此时回退到硬字符切分。
               (slack (max 1024 (floor head 2)))
               (anchor-ok (and (< he ts)
                               (<= (- he head) slack)
                               (<= (- (- len tail) ts) slack)))
               (he (if anchor-ok he (max 0 (min head (- len tail)))))
               (ts (if anchor-ok ts (max he (- len tail)))))
          (if (or (>= he ts) (< (- ts he) 200))
              s
              (let ((omitted (- ts he))
                    (lines (1+ (count #\Newline s :start he :end ts))))
                (format nil "~A~%~%[...已省略中间 ~D 行 / ~D 字符（原始 ~D 字符，~A）。如需细节请重新调用工具按范围读取，不要假设未展示的内容...]~%~%~A"
                        (subseq s 0 he) lines omitted len label
                        (subseq s ts))))))))

(defun ctx-elide-safety-self-check ()
  "只读断言：elide-middle-text 对 nil/负数 head/tail 不抛错，长文本仍省略且重复调用幂等。返回失败列表。"
  (let ((failures nil)
        (short "abc"))
    (dolist (pair '((nil nil) (-1 -1) (:bad 0)))
      (let ((out (ignore-errors (elide-middle-text short (first pair) (second pair)))))
        (unless (equal out short)
          (push (list "elide-bad-args" short out) failures))))
    (let* ((long (make-string 20000 :initial-element #\a))
           (once (ignore-errors (elide-middle-text long 4000 1200)))
           (twice (ignore-errors (elide-middle-text once 4000 1200))))
      (unless (and (stringp once) (< (length once) (length long))
                   (search (ctx-omit-marker-string) once))
        (push (list "elide-long" "truncated"
                    (and (stringp once) (length once)))
              failures))
      (unless (equal once twice)
        (push (list "elide-idempotent" "same" "diff") failures)))
    failures))

(when (fboundp 'elide-middle-text)
  (dolist (f (nreverse (ctx-elide-safety-self-check)))
    (ignore-errors
      (log-line "   [自检] 上下文省略失败：~A 期望 ~A 实际 ~A~%"
                (first f) (second f) (third f)))))

(defun elide-tool-result (s &optional tool-name)
  "工具结果写入历史时定型：小结果原样保留，大结果 head + omit + tail。
   写入即定型 => 历史保持追加式，后续每轮前缀完全一致，DeepSeek 缓存可持续命中。"
  (if (or (not (stringp s))
          (search (ctx-omit-marker-string) s))
      s
      (let* ((small (if (and (integerp *ctx-tier-small*) (>= *ctx-tier-small* 0))
                        *ctx-tier-small*
                        16000))
             (mid (max small
                       (if (and (integerp *ctx-tier-mid*) (>= *ctx-tier-mid* 0))
                           *ctx-tier-mid*
                           40000)))
             (len (length s))
             (label (if (and (stringp tool-name) (> (length tool-name) 0))
                        (format nil "工具 ~A 输出" tool-name)
                        "工具输出")))
        (if (<= len small)
            s
            (if (<= len mid)
                (elide-middle-text s 8000 2000 label)
                (elide-middle-text s 4000 1200 label))))))

;;; ── 消息级摘要 ───────────────────────────────────────

(defun ctx-brief-text (s n)
  "把 s 压成单行短摘要。非字符串入参按空串处理；超长时先截断再做换行替换，
   避免为了 n 个字符的摘要而复制整段大段工具输出（substitute 会复制全串）。"
  (let* ((s (cond ((stringp s) s)
                  ((null s) "")
                  (t (princ-to-string s))))
         (limit (if (and (integerp n) (>= n 0)) n 120)))
    (if (> (length s) limit)
        (concatenate 'string
                     (substitute #\Space #\Newline (subseq s 0 limit))
                     "…")
        (substitute #\Space #\Newline s))))

(defun ctx-brief-input (ht)
  (if (not (hash-table-p ht))
      ""
      (let ((parts nil))
        (dolist (k '("filePath" "dirPath" "path" "pattern" "searchText" "command" "target"))
          (let ((v (ignore-errors (jget ht k))))
            (when (stringp v)
              (push (format nil "~A=~A" k (ctx-brief-text v 50)) parts))))
        (if parts (format nil "~{~A~^, ~}" (nreverse parts)) ""))))

(defun ctx-message-brief (msg)
  (let ((parts nil))
    (dolist (b (ctx-blocks msg))
      (let ((ty (ctx-type b)))
        (cond ((equal ty "text")
               (let ((txt (ctx-get b "text")))
                 (when (and (stringp txt) (> (length txt) 0))
                   (push (ctx-brief-text txt 120) parts))))
              ((equal ty "tool_use")
               (push (format nil "调用 ~A(~A)" (or (ctx-get b "name") "?")
                             (ctx-brief-input (ctx-get b "input")))
                     parts))
              ((equal ty "tool_result")
               (push (format nil "结果 ~D 字符" (ctx-str-len (ctx-get b "content")))
                     parts)))))
    (format nil "[~A] ~A" (or (ctx-role msg) "?")
            (if parts (format nil "~{~A~^ | ~}" (nreverse parts)) "空"))))

(defun ctx-build-digest (dropped)
  "把被省略的中段压成结构化摘要（工具名 + 参数 + 结果规模）。"
  (with-output-to-string (o)
    ;; *ctx-summary-max-chars* 可能被 eval_lisp 改成 nil / 非整数 / 负数，
    ;; 直接参与比较会抛类型错误并让整条压缩路径中断，先归一化再使用。
    (let ((budget (if (and (integerp *ctx-summary-max-chars*)
                           (>= *ctx-summary-max-chars* 0))
                      *ctx-summary-max-chars*
                      6000))
          (n 0))
      (dolist (m dropped)
        (let ((line (ctx-message-brief m)))
          (when (<= (+ (length line) 1) budget)
            (format o "- ~A~%" line)
            (decf budget (1+ (length line)))
            (incf n))))
      (when (< n (length dropped))
        (format o "- ……其余 ~D 条消息已省略（工具参数与结果原文，需要时请重新读取）~%"
                (- (length dropped) n))))))

;;; ── 消息级 head + omit + tail ────────────────────────

(defun ctx-append-block (msg block)
  "把 block 追加到消息 content 末尾：用于把压缩摘要并入相邻 user 消息，保持 role 交替合法。"
  (let ((c (ctx-get msg "content")))
    (jobj "role" (or (ctx-role msg) "user")
          "content" (if (stringp c)
                        (list (jobj "type" "text" "text" c) block)
                        (append (ctx-blocks msg) (list block))))))

(defun ctx-assistant-tool-use-p (msg)
  (and (equal (ctx-role msg) "assistant")
       (some (lambda (b) (equal (ctx-type b) "tool_use")) (ctx-blocks msg))))

(defun ctx-orphan-tool-blocks (messages)
  "只读校验：返回孤立工具块列表，每项为 (:missing-result 索引 ID) 或 (:missing-use 索引 ID)。
   仅比较字符串 id / tool_use_id；缺失 id 的块跳过，避免误报。不修改入参。"
  (let ((use-ids (make-hash-table :test #'equal))
        (result-ids (make-hash-table :test #'equal))
        (uses nil)
        (results nil)
        (idx 0))
    (dolist (msg messages)
      (dolist (blk (ctx-blocks msg))
        (let ((ty (ctx-type blk)))
          (cond ((equal ty "tool_use")
                 (let ((id (ctx-get blk "id")))
                   (when (stringp id)
                     (setf (gethash id use-ids) t)
                     (push (cons idx id) uses))))
                ((equal ty "tool_result")
                 (let ((id (ctx-get blk "tool_use_id")))
                   (when (stringp id)
                     (setf (gethash id result-ids) t)
                     (push (cons idx id) results)))))))
      (incf idx))
    (let ((issues nil))
      (dolist (u (nreverse uses))
        (unless (gethash (cdr u) result-ids)
          (push (list :missing-result (car u) (cdr u)) issues)))
      (dolist (r (nreverse results))
        (unless (gethash (cdr r) use-ids)
          (push (list :missing-use (car r) (cdr r)) issues)))
      (nreverse issues))))

(defun compact-history (messages &key (head-n *ctx-head-messages*)
                                     (tail-n *ctx-tail-messages*))
  "对历史做 head + omit + tail：头部与尾部原样保留，中段折叠为一条摘要消息。
   返回 (values 新列表 省略条数 节省字符)；条件不满足时返回 (values nil 0 0)。
   切割点保证不拆散 tool_use / tool_result 配对。"
  (let* ((len (length messages))
         ;; head-n / tail-n 被配成 nil、非整数或负数时退回安全默认值，
         ;; 否则 (+ nil 2) 报类型错误、负 head-n 会让结尾的 subseq 越界崩溃
         (head-n (if (and (integerp head-n) (>= head-n 0))
                     head-n
                     (if (and (integerp *ctx-head-messages*) (>= *ctx-head-messages* 0))
                         *ctx-head-messages* 3)))
         (tail-n (if (and (integerp tail-n) (>= tail-n 0))
                     tail-n
                     (if (and (integerp *ctx-tail-messages*) (>= *ctx-tail-messages* 0))
                         *ctx-tail-messages* 12))))
    (if (<= len (+ head-n tail-n 2))
        (values nil 0 0)
        (let ((he (min len head-n)))
          ;; head 不能停在带 tool_use 的 assistant 上（否则其 tool_result 被孤立）
          (loop while (and (< he len)
                           (and (plusp he) (ctx-assistant-tool-use-p (nth (1- he) messages))))
                do (incf he))
          (let ((ts (max he (- len tail-n))))
            ;; tail 必须从 assistant 消息开始，确保摘要(user) → assistant 结构合法
            (loop while (and (< ts len)
                             (not (equal (ctx-role (nth ts messages)) "assistant")))
                  do (incf ts))
            (if (or (>= ts len) (<= ts he))
                (values nil 0 0)
                (let* ((dropped (subseq messages he ts))
                       (before (ctx-messages-chars messages))
                       (text (format nil "<compacted-history>~%[上下文压缩] 为控制上下文长度，历史中第 ~D 至 ~D 条消息（共 ~D 条）的原文已省略，以下为结构化摘要：~%~%~A~%以上为摘要；如需细节请重新调用工具读取，不要假设未展示的内容。~%</compacted-history>"
                                     (1+ he) ts (length dropped)
                                     (ctx-build-digest dropped)))
                       (summary-block (jobj "type" "text" "text" text))
                       (summary (jobj "role" "user" "content" (list summary-block)))
                       (head-msgs (subseq messages 0 he))
                       (new (let ((last-head (car (last head-msgs))))
                              (if (equal (ctx-role last-head) "user")
                                  (append (butlast head-msgs)
                                          (list (ctx-append-block last-head summary-block))
                                          (subseq messages ts))
                                  (append head-msgs (list summary) (subseq messages ts)))))
                       (after 0))
                  (when (fboundp 'fix-missing-tool-results)
                    (setf new (or (ignore-errors (funcall 'fix-missing-tool-results new)) new)))
                  ;; 裁剪后校验工具块配对完整性：只告警，不修改注入内容
                  (let ((orphans (ignore-errors (ctx-orphan-tool-blocks new))))
                    (when (and orphans *ctx-log*)
                      (log-line "  · 上下文裁剪后存在 ~D 处孤立工具块：~S~%"
                                (length orphans) orphans)))
                  (setf after (ctx-messages-chars new))
                  (values new (length dropped) (- before after)))))))))

(defun ctx-hysteresis-cap (threshold)
  "滞后上限：压缩后再增长 50% 才允许二次压缩，但上限不得高于硬阈值本身。
   否则上个会话残留的 *ctx-chars-after-compact*（或用户下调阈值）会让滞后条件恒真，
   硬阈值形同虚设、上下文无限膨胀。参数被改成非数值时退回 0 基线 / 1.5 系数。"
  (let ((base (if (and (numberp *ctx-chars-after-compact*)
                       (>= *ctx-chars-after-compact* 0))
                  *ctx-chars-after-compact*
                  0))
        (hyst (if (and (numberp *ctx-hysteresis*) (plusp *ctx-hysteresis*))
                  *ctx-hysteresis*
                  1.5))
        ;; threshold 也可能被 eval_lisp 改成 nil / 字符串 / 非正数，
        ;; 直接参与 min 会抛类型错误；这里与 ctx-compact-decision 使用同一兜底口径。
        (th (cond ((and (numberp threshold) (plusp threshold)) threshold)
                  ((and (numberp *ctx-max-prompt-chars*)
                        (plusp *ctx-max-prompt-chars*))
                   *ctx-max-prompt-chars*)
                  (t 800000))))
    (min (* base hyst) th)))

(defun ctx-compact-decision (chars threshold &optional (baseline *ctx-chars-after-compact*))
  "纯函数：判断本轮是否该做消息级压缩，返回 :compact 或 :skip。
   复用 ctx-hysteresis-cap 的夹取口径：滞后上限不得高于硬阈值，
   上个会话残留的超大基线或用户下调阈值都不会让滞后条件恒真。
   仅动态绑定基线的校验副本，调用结束后恢复原值，不产生可观测副作用。
   抽出纯函数是为让决策可离线复跑（见 ctx-compact-decision-self-check），不改变压缩行为。"
  (let* ((th (cond ((and (numberp threshold) (plusp threshold)) threshold)
                   ((and (numberp *ctx-max-prompt-chars*) (plusp *ctx-max-prompt-chars*))
                    *ctx-max-prompt-chars*)
                   (t 800000)))
         (c (if (numberp chars) chars 0))
         (*ctx-chars-after-compact* (if (and (numberp baseline) (>= baseline 0))
                                        baseline
                                        0)))
    (if (or (<= c th) (<= c (ctx-hysteresis-cap th))) :skip :compact)))

(defun compact-history-if-needed (messages &optional (turn 0))
  "超过硬阈值且满足滞后条件时才压缩一次（压缩即一次性重写前缀，之后恢复追加式）。"
  (let* ((chars (ctx-messages-chars messages))
         (threshold (ctx-compact-threshold)))
    (if (or (null messages)
            (eq (ctx-compact-decision chars threshold) :skip))
        messages
        (multiple-value-bind (new dropped saved) (compact-history messages)
          (if (null new)
              messages
              (progn
                (incf *ctx-compactions*)
                ;; 基线取「压缩前字符」与「实际压缩后字符」的较小值并夹到非负：
                ;; 摘要比被省略内容还大时 saved 可能为负，直接写 (- chars saved) 会让滞后基线
                ;; 超过硬阈值，下一轮立刻再次压缩、反复重写前缀打掉缓存。
                (setf *ctx-chars-after-compact*
                      (max 0 (min chars (- chars saved))))
                (when *ctx-log*
                  (log-line "  ~A 上下文压缩 · 第 ~D 轮 · 省略 ~D 条中间消息 · ~,1FK -> ~,1FK 字符（约 ~,1FK -> ~,1FK tokens，前缀缓存重建一次）~%"
                            (ui-dim "·") turn dropped
                            (/ chars 1000.0) (/ (- chars saved) 1000.0)
                            (/ (ctx-tokens chars) 1000.0)
                            (/ (ctx-tokens (- chars saved)) 1000.0)))
                new))))))

;;; ── DeepSeek 缓存命中观测 ────────────────────────────

(defun ctx-usage-number (v)
  "把 usage 里的用量字段归一成非负数值：接受数字与纯数字字符串（部分 OpenAI 兼容网关把用量序列化成字符串，
   甚至序列化成 \"123.0\" 这类小数串），其余类型（nil / 布尔 / 负数 / 带杂字符的字符串）返回 nil，
   避免污染缓存命中率统计。"
  (cond ((and (numberp v) (>= v 0)) v)
        ((stringp v)
         (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return) v))
                (n (and (plusp (length s))
                        (or (ignore-errors (parse-integer s))
                            ;; 小数串兜底：只接受整串被完整读成的非负整数/浮点数；
                            ;; 绑定 *read-eval* 为 nil，避免 #. 之类读取宏执行代码
                            (let ((*read-eval* nil))
                              (multiple-value-bind (form pos)
                                  (ignore-errors (read-from-string s nil nil))
                                (and (or (integerp form) (floatp form))
                                     (>= form 0)
                                     (= pos (length s))
                                     form)))))))
           (and (numberp n) (>= n 0) n)))
        (t nil)))

(defun ctx-int (ht &rest keys)
  (when (hash-table-p ht)
    (loop for k in keys
          for v = (ignore-errors (jget ht k))
          for n = (ctx-usage-number v)
          when n return n)))

(defun cache-hit-tokens (usage)
  "兼容 Anthropic 风格 cache_read_input_tokens、DeepSeek 风格 prompt_cache_hit_tokens，
   以及 OpenAI 兼容网关把命中数嵌在 prompt_tokens_details.cached_tokens /
   input_tokens_details.cached_tokens 的写法。全部缺失时返回 nil，
   调用方据此放弃统计，避免把未命中当成全部而误报 0%。"
  (or (ctx-int usage "cache_read_input_tokens" "prompt_cache_hit_tokens" "cache_hit_tokens")
      ;; 两张明细表都可能出现：任一张缺少 cached_tokens 时不能就此放弃命中数，
      ;; 逐张尝试，避免 prompt_tokens_details 只有其它字段时把命中误判为 nil。
      (loop for key in '("prompt_tokens_details" "input_tokens_details")
            for details = (and (hash-table-p usage)
                               (ignore-errors (jget usage key)))
            for hit = (and (hash-table-p details)
                           (ctx-int details "cached_tokens" "cache_read_input_tokens"))
            when hit return hit)))

(defun cache-miss-tokens (usage)
  "缓存未命中的输入 token 数。
   DeepSeek/OpenAI 风格直接给 prompt_cache_miss_tokens；
   Anthropic 风格下 input_tokens 本身就是未缓存部分（cache_read 不计入）。"
  (or (ctx-int usage "prompt_cache_miss_tokens" "cache_miss_tokens")
      ;; Anthropic 风格：input_tokens 本身就是未缓存部分，直接取用
      (ctx-int usage "input_tokens")
      ;; DeepSeek 风格只给 prompt_tokens（总量已含命中部分）时，扣除命中数才是真正的未命中数，
      ;; 否则 hit + prompt_tokens 会重复计入命中，导致缓存命中率统计偏低
      (let ((total (ctx-int usage "prompt_tokens"))
            (hit (cache-hit-tokens usage)))
        (cond ((null total) nil)
              ((and hit (< hit total)) (- total hit))
              ;; hit 达到或超过 total 表示整段 prompt 全命中（服务端口径差异时偶发），
              ;; 此时未命中数应为 0；直接返回 total 会把命中率算成约 50%，误报缓存失效
              ((and hit (>= hit total)) 0)
              (t total)))))

(defun ctx-cache-replay (usages)
  "纯函数：把一串历史 usage（哈希表或 JSON 字符串）离线回放成缓存命中统计。
   返回 plist：:samples 有效样本数、:hit 命中 token、:miss 未命中 token、
   :skipped 无用量字段的样本数、:ratio 命中率(0-1)。
   只读，不改写任何全局计数；用于把线上日志固化成可回归的缓存统计夹具。"
  (let ((hit 0) (miss 0) (samples 0) (skipped 0))
    (dolist (u (cond ((listp usages) usages)
                     ((vectorp usages) (coerce usages 'list))
                     (t nil)))
      (let* ((ht (cond ((hash-table-p u) u)
                       ((stringp u) (ignore-errors (json-decode u)))
                       (t nil)))
             (h (and (hash-table-p ht) (cache-hit-tokens ht)))
             (m (and (hash-table-p ht) (cache-miss-tokens ht))))
        (if (or h m)
            (progn (incf samples)
                   (incf hit (or h 0))
                   (incf miss (or m 0)))
            (incf skipped))))
    (let ((total (+ hit miss)))
      (list :samples samples :hit hit :miss miss :skipped skipped
            :ratio (if (plusp total)
                       (/ (float hit 1.0) (float total 1.0))
                       0.0)))))

(defun ctx-cache-replay-self-check ()
  "只读断言：Anthropic 风格、DeepSeek 风格、嵌套明细与 JSON 字符串四种用量回放一致。"
  (let ((failures nil))
    (flet ((check (name expected actual)
             (unless (equal expected actual)
               (push (list name expected actual) failures))))
      (let ((r (ctx-cache-replay
                (list (jobj "input_tokens" 200 "cache_read_input_tokens" 800)
                      (jobj "prompt_cache_hit_tokens" 300
                            "prompt_cache_miss_tokens" 100)
                      "{\"prompt_tokens\": 500, \"prompt_tokens_details\": {\"cached_tokens\": 400}}"
                      (jobj "prompt_tokens" 50)))))
        (check "replay-samples" 4 (getf r :samples))
        (check "replay-hit" 1500 (getf r :hit))
        (check "replay-miss" 450 (getf r :miss))
        (check "replay-skipped" 0 (getf r :skipped))
        ;; 明细表回退：首张明细表缺 cached_tokens 时必须尝试第二张，避免命中数被误判为 nil
        (check "hit-details-fallback" 400
               (cache-hit-tokens
                (jobj "prompt_tokens_details" (jobj "audio_tokens" 10)
                      "input_tokens_details" (jobj "cached_tokens" 400))))))
    failures))

;; 缓存统计离线回放自检：失败只打印，不阻断加载
(when (and (fboundp 'jobj) (fboundp 'ctx-cache-replay-self-check))
  (ignore-errors
    (dolist (f (nreverse (ctx-cache-replay-self-check)))
      (log-line "   [自检] 缓存统计回放失败：~A 期望 ~A 实际 ~A~%"
                (first f) (second f) (third f)))))

(defun reset-ctx-run-stats ()
  "新一轮对话开始：先把手头本轮统计并入会话累计，再清零本轮计数。
   注意 *ctx-chars-after-compact* 属于跨轮压缩基线，不在此清零，
   否则「压缩后再增长 50% 才允许二次压缩」的滞后条件失效。"
  (let ((hit (ctx-count *ctx-run-cache-hit*))
        (miss (ctx-count *ctx-run-cache-miss*)))
    (when (plusp (+ hit miss))
      (setf *ctx-session-cache-hit* (+ (ctx-count *ctx-session-cache-hit*) hit)
            *ctx-session-cache-miss* (+ (ctx-count *ctx-session-cache-miss*) miss))))
  ;; *ctx-chars-after-compact* 保留：清零会让滞后条件失效，导致每轮重写前缀、打掉缓存
  (setf *ctx-compactions* 0
        *ctx-run-cache-hit* 0
        *ctx-run-cache-miss* 0)
  nil)

(defun ctx-duplicate-result-stats (messages)
  "只读观测：统计同一批消息中内容完全相同的 tool_result 块，返回 (values 重复处数 可省字符数)。
   只比较字符串结果；不修改 messages，也不改变实际注入内容，因此可安全回滚。
   用途：为「工具结果去重注入」路线图条目提供可测的收益上限数据。"
  (let ((seen (make-hash-table :test #'equal))
        (dups 0)
        (saved 0))
    (dolist (msg messages)
      (dolist (blk (ctx-blocks msg))
        (when (equal (ctx-type blk) "tool_result")
          (let ((text (or (ctx-get blk "content") (ctx-get blk "text"))))
            (when (and (stringp text) (plusp (length text)))
              (if (gethash text seen)
                  (progn (incf dups) (incf saved (length text)))
                  (setf (gethash text seen) t)))))))
    (values dups saved)))

(defun ctx-dedup-receipt-line (replaced saved-chars)
  "纯函数：把一次去重的替换处数与节省字符格式化为汇总回执；无收益时返回 nil。
   供每轮汇总打印，不修改消息，也不改变实际注入内容。"
  (let ((n (if (and (numberp replaced) (plusp replaced)) replaced 0))
        (saved (if (and (numberp saved-chars) (plusp saved-chars)) saved-chars 0)))
    (when (or (plusp n) (plusp saved))
      (format nil "去重汇总：替换 ~D 处 · 节省 ~D 字符" n saved))))

;;; ── 上下文价值密度打分（只读纯函数） ──────────────
;; 目的：为「上下文价值密度计分」路线图条目提供可自测的打分与 Top5 裁剪候选，
;; 不修改真实消息序列，也不接入实际裁剪路径。
;; 回滚：删除本段与 ctx-value-density-self-check 的加载期调用即恢复仅按预算裁剪。

(defparameter *ctx-density-decision-keywords*
  '("决定" "结论" "方案" "必须" "禁止" "验收" "回滚")
  "价值密度打分使用的决策关键词；命中越多越应保留。")

(defun ctx-message-char-count (msg)
  "纯函数：单条消息的字符数，复用 ctx-blocks 与 ctx-str-len，不修改消息。"
  (loop for b in (ctx-blocks msg)
        sum (+ (ctx-str-len (ctx-get b "text"))
               (ctx-str-len (ctx-get b "thinking"))
               (ctx-str-len (ctx-get b "reasoning_content"))
               (ctx-str-len (ctx-get b "content"))
               (ctx-str-len (ctx-get b "input")))))

(defun ctx-message-density-score (msg &optional (ref-count 0))
  "纯函数：价值密度分（越高越应保留）。
   后续引用次数与决策关键词命中加分，体积按每 200 字符一档扣分；只读。"
  (let* ((chars (ctx-message-char-count msg))
         (text (or (ignore-errors (json-encode msg)) ""))
         (hits (loop for kw in *ctx-density-decision-keywords*
                     when (and (stringp kw) (search kw text)) count 1))
         (volume (max 1 (ceiling chars 200)))
         (refs (cond ((and (integerp ref-count) (>= ref-count 0)) ref-count)
                     ((and (numberp ref-count) (plusp ref-count))
                      (round ref-count))
                     (t 0))))
    (round (* 100.0 (/ (+ (* 3 refs) (* 2 hits) 1)
                       volume)))))

(defun ctx-value-density-top5 (messages)
  "纯函数：按价值密度升序取前五条可裁剪候选，返回 ((索引 分值 字符数) ...)。
   只读，不修改 messages；用于验证打分与排序，不改变真实裁剪行为。"
  (let* ((msgs (if (listp messages) messages nil))
         (items (loop for msg in msgs
                      for i from 0
                      collect (list i
                                   (ctx-message-density-score msg)
                                   (ctx-message-char-count msg)))))
    (subseq (sort items #'< :key #'second) 0 (min 5 (length items)))))

(defparameter *ctx-growth-window-sample-limit* 3
  "趋势预测只取最近三轮字符数样本，样本不足时置信度降低。")

(defvar *ctx-turn-char-history* nil
  "最近十二轮上下文字符数（按时间升序），仅用于增长趋势预测，不参与真实裁剪。")

(defun ctx-growth-forecast (samples &optional window-tokens)
  "纯函数：samples 为按时间升序的每轮字符数列表，返回 plist：
   :growth 平均每轮增量，:projected 下一轮预计字符，:overflow-prob 溢出概率(0-100)，
   :window 上下文窗口 tokens，:samples 实际参与拟合的样本数。只读，不改写消息。"
  (let* ((seq (cond ((listp samples) samples)
                    ((vectorp samples) (coerce samples 'list))
                    (t nil)))
         ;; samples 可能被 eval_lisp 传成字符串或单个数字，
         ;; *ctx-growth-window-sample-limit* 也可能被改成 nil / 字符串；
         ;; 不先归一化，remove-if-not 之后 last 与 max 会抛类型错误，整条趋势报告失效。
         (numeric (remove-if-not #'realp seq))
         (raw-limit (if (and (integerp *ctx-growth-window-sample-limit*)
                             (>= *ctx-growth-window-sample-limit* 1))
                        *ctx-growth-window-sample-limit*
                        3))
         (limit (min (max 2 raw-limit)
                     (length numeric)))
         (tail (last numeric limit))
         (n (length tail))
         (last-chars (or (car (last tail)) 0)))
    (if (< n 2)
        (list :growth 0 :projected last-chars :overflow-prob 0
              :window window-tokens :samples n)
        (let* ((deltas (loop for (a b) on tail while b collect (- b a)))
               (growth (round (/ (reduce #'+ deltas)
                                 (float (length deltas) 1.0))))
               (projected (max 0 (+ last-chars growth)))
               (chars-limit (and (numberp window-tokens)
                                 (plusp window-tokens)
                                 (* window-tokens
                                    (if (and (numberp *ctx-chars-per-token*)
                                             (plusp *ctx-chars-per-token*))
                                        *ctx-chars-per-token*
                                        2.6))))
               (ratio (if (and chars-limit (plusp chars-limit))
                          (/ projected (float chars-limit 1.0))
                          0.0))
               (prob (cond ((>= ratio 1.0) 100)
                           ((plusp ratio)
                            (round (* 100.0 (min 1.0 (expt ratio 2)))))
                           (t 0))))
          (list :growth growth :projected projected :overflow-prob prob
                :window window-tokens :samples n)))))

(defun ctx-growth-trim-suggestion (messages samples &optional window-tokens)
  "纯函数：结合趋势预测与价值密度给出建议裁剪顺序（索引列表，越靠前越先裁）。
   只读，不修改 messages；由 ctx-growth-report-print 作为只读命令输出。"
  (let* ((forecast (ctx-growth-forecast samples window-tokens))
         (cands (ctx-value-density-top5 messages)))
    (list :forecast forecast
          :trim-order (mapcar #'first cands)
          :candidates cands)))

(defun ctx-growth-report-render (report)
  "纯函数：把趋势建议渲染为字符串；report 非列表或缺 :forecast 时返回 nil，便于只读快照自测。"
  (when (listp report)
    (let ((f (getf report :forecast)))
      (when (listp f)
        (format nil "~&上下文趋势：增速 ~D 字符/轮 · 预计 ~D 字符 · 溢出概率 ~D% · 样本 ~D~%建议裁剪顺序：~{~D~^, ~}~%"
                (getf f :growth) (getf f :projected)
                (getf f :overflow-prob) (getf f :samples)
                (getf report :trim-order))))))

(defun ctx-growth-report-print (messages &optional samples window-tokens (stream *standard-output*))
  "只读命令：按 stream 输出增速、溢出概率与建议裁剪顺序；失败时返回 nil。
   默认仍写 *standard-output*，显式传字符串流即可做只读快照自测，避免输出硬编码不可测。"
  (handler-case
      (let* ((samples (or samples *ctx-turn-char-history*))
             (window (or window-tokens (ignore-errors (ctx-window))))
             (report (ctx-growth-trim-suggestion messages samples window)))
        (let ((text (ctx-growth-report-render report)))
          (when text (write-string text stream)))
        report)
    (error () nil)))

(defun ctx-growth-self-check ()
  "只读断言：递增三轮样本应给出正增速、稳定裁剪顺序且不改写输入消息。返回失败列表。"
  (let ((failures nil)
        (msgs (loop for i from 1 to 10
                    collect (jobj "role" "user"
                                  "content"
                                  (list (jobj "type" "text"
                                              "text" (format nil "m~D" i))))))
        (samples '(1000 2000 3000)))
    (let* ((before (length msgs))
           (report (ctx-growth-trim-suggestion msgs samples 100000))
           (forecast (getf report :forecast))
           (order (getf report :trim-order)))
      (unless (plusp (getf forecast :growth))
        (push (list "growth-positive" ">0" (getf forecast :growth)) failures))
      (unless (= 5 (length order))
        (push (list "growth-order-count" 5 (length order)) failures))
      (unless (= before (length msgs))
        (push (list "growth-input-intact" before (length msgs)) failures))
      (unless (equal order
                     (getf (ctx-growth-trim-suggestion msgs samples 100000)
                           :trim-order))
        (push (list "growth-order-stable" "same" "diff") failures))
      ;; 渲染可重定向：显式字符串流应收到非空且含标题的文本，供黄金快照式只读自测
      (let* ((sink (make-string-output-stream))
             (ret (ignore-errors
                    (ctx-growth-report-print msgs samples 100000 sink)))
             (rendered (get-output-stream-string sink)))
        (unless (and (listp ret) (search "上下文趋势" rendered))
          (push (list "growth-render-redirect" "non-empty" rendered)
                failures))))
    failures))

(when (and (fboundp 'jobj) (fboundp 'ctx-growth-self-check))
  (dolist (f (nreverse (ctx-growth-self-check)))
    (ignore-errors
      (log-line "   [自检] 上下文趋势预测失败：~A 期望 ~A 实际 ~A~%"
                (first f) (second f) (third f)))))

(defun ctx-value-density-self-check ()
  "只读断言：十条消息应产出五条候选，且入参消息数量不被修改。返回失败列表。"
  (let ((failures nil)
        (msgs (loop for i from 1 to 10
                    collect (jobj "role" "user"
                                  "content"
                                  (list (jobj "type" "text"
                                              "text" (format nil "m~D" i)))))))
    (let ((before (length msgs))
          (cands (ctx-value-density-top5 msgs)))
      (unless (= 5 (length cands))
        (push (list "density-top5-count" 5 (length cands)) failures))
      (unless (= before (length msgs))
        (push (list "density-input-intact" before (length msgs)) failures))
      ;; 推理块体积必须计入，否则超长推理消息的价值密度被高估、更难被裁掉
      (let ((reason-msg (jobj "role" "assistant"
                              "content"
                              (list (jobj "type" "text"
                                          "text" ""
                                          "reasoning_content" "abcde")))))
        (unless (= 5 (ctx-message-char-count reason-msg))
          (push (list "density-reasoning-count" 5
                      (ctx-message-char-count reason-msg))
                failures))))
    failures))

(when (and (fboundp 'jobj) (fboundp 'ctx-value-density-self-check))
  (dolist (f (nreverse (ctx-value-density-self-check)))
    (ignore-errors
      (log-line "   [自检] 上下文价值密度失败：~A 期望 ~A 实际 ~A~%"
                (first f) (second f) (third f)))))

(defun ctx-dedup-tool-results (messages &key (marker "[重复工具结果，正文同上]"))
  "纯函数：把同一批消息中内容完全相同的 tool_result 正文替换为引用标记。
   返回 (values 新消息列表 替换处数 节省字符数)；不修改入参，暂不接入真实注入路径。
   回滚：删除本函数与末尾自检调用即恢复无去重。"
  (let ((seen (make-hash-table :test #'equal))
        (replaced 0)
        (saved 0)
        (out nil))
    (dolist (msg messages)
      (let ((new-blocks nil)
            (changed nil))
        (dolist (blk (ctx-blocks msg))
          (if (equal (ctx-type blk) "tool_result")
              (let ((text (or (ctx-get blk "content") (ctx-get blk "text"))))
                (cond ((not (and (stringp text) (plusp (length text))))
                       (push blk new-blocks))
                      ((gethash text seen)
                       (incf replaced)
                       (incf saved (length text))
                       (setf changed t)
                       (push (jobj "type" "tool_result"
                                   "tool_use_id" (ctx-get blk "tool_use_id")
                                   "content" marker)
                             new-blocks))
                      (t
                       (setf (gethash text seen) t)
                       (push blk new-blocks))))
              (push blk new-blocks)))
        (push (if changed
                  (jobj "role" (or (ctx-role msg) "user")
                        "content" (nreverse new-blocks))
                  msg)
              out)))
    (values (nreverse out) replaced saved)))

(defun log-context-usage (usage messages &optional turn)
  "打印本轮上下文规模与 DeepSeek 缓存命中率，便于验证前缀缓存是否持续命中。"
  (let* ((chars (ctx-messages-chars messages))
         (hit (cache-hit-tokens usage))
         (miss (cache-miss-tokens usage))
         (prompt-tok (if (plusp (+ (or hit 0) (or miss 0)))
                         (+ (or hit 0) (or miss 0))
                         (or (ctx-int usage "input_tokens" "prompt_tokens") 0))))
    ;; 只有当命中数与未命中数都已知时才纳入统计。部分 OpenAI 兼容网关只回 prompt_tokens、
    ;; 不给任何命中字段；把这类请求的 prompt_tokens 当作未命中，会让状态栏与汇总长期
    ;; 显示「缓存命中 0%」，属于凭空捏造。宁可少报覆盖率，也不误报缓存失效。
    (when (and hit miss)
      ;; 计数可能被 eval_lisp 改成 nil / 字符串；先经 ctx-count 归一，避免 incf 抛类型错误中断本轮日志
      (setf *ctx-run-cache-hit* (+ (ctx-count *ctx-run-cache-hit*) (ctx-count hit))
            *ctx-run-cache-miss* (+ (ctx-count *ctx-run-cache-miss*) (ctx-count miss))))
    ;; 只读观测：内容完全相同的 tool_result 在同批消息里重复出现时，输出带替换处数与节省字符的汇总回执。
    ;; 默认不打印（*ctx-log-turn-line* 为 nil），需要时用 eval_lisp 打开；不影响实际注入内容。
    (when (and *ctx-log* *ctx-log-turn-line*)
      (multiple-value-bind (dups saved) (ctx-duplicate-result-stats messages)
        (let ((receipt (ctx-dedup-receipt-line dups saved)))
          (when receipt
            (log-line "    · ~A~%" receipt)))))
    (setf *ctx-last-prompt-chars* chars)
    ;; 只读记录最近十二轮字符数，供上下文增长趋势预测使用；不参与真实裁剪。
    (when (and (numberp chars) (not (minusp chars)))
      ;; 历史样本被 eval_lisp 改成非列表时按空历史处理，避免 append 对字符串等类型抛错
      (setf *ctx-turn-char-history*
            (last (append (if (listp *ctx-turn-char-history*)
                              *ctx-turn-char-history*
                              nil)
                          (list chars))
                  12)))
    ;; 本轮网关未返回任何 prompt token 字段时清零：否则上一轮的 token 数会与本轮字符数
    ;; 被 ctx-turn-summary-line 当成一对有效数据，虚报上下文规模。
    (if (plusp prompt-tok)
        (progn
          (setf *ctx-last-prompt-tokens* prompt-tok)
          ;; *ctx-session-requests* 也可能被 eval_lisp 改成 nil / 字符串；
          ;; 与命中计数保持同一口径，先归一再加一，避免 incf 抛类型错误中断日志路径
          (setf *ctx-session-requests* (1+ (ctx-count *ctx-session-requests*))))
        (setf *ctx-last-prompt-tokens* 0))
    (let* ((total (when (and hit miss) (+ hit miss)))
           (line (cond ((and total (> total 0))
                        (format nil "缓存命中 ~,1FK/~,1FK (~D%)"
                                (/ hit 1000.0) (/ total 1000.0)
                                (round (* 100.0 (/ hit (float total 1.0))))))
                       ((and hit (> hit 0))
                        (format nil "缓存命中 ~,1FK tokens" (/ hit 1000.0)))
                       (t nil))))
      (when (and *ctx-log* *ctx-log-turn-line*)
        (log-line "    ~A 上下文 ~D 条 · ~,1FK 字符 / 约 ~,1FK tokens~@[ · ~A~]~%"
                  (ui-dim "·") (length messages)
                  (/ chars 1000.0) (/ (ctx-tokens chars) 1000.0) line)
        ;; 只读观测：用本轮实测 prompt token 反推字符/token 系数，暴露估算漂移，不参与压缩决策。
        (let ((drift (ctx-token-estimate-drift chars prompt-tok)))
          (when drift
            (log-line "    · token 估算 ~D · 实测 ~D · 偏差 ~,2F 倍 · 建议系数 ~,1F~%"
                      (getf drift :estimated) (getf drift :actual)
                      (getf drift :ratio) (getf drift :chars-per-token))))))))

(defun ctx-turn-summary-line (&optional messages)
  "生成任务结束时的上下文汇总单行文本（字符数 / 估算 tokens / 本轮缓存命中率）。
   无有效数据时返回 nil，调用方据此决定是否打印。"
  (handler-case
      (let* ((last-chars (or *ctx-last-prompt-chars* 0))
             (last-tok (or *ctx-last-prompt-tokens* 0))
             ;; 字符与 token 必须成对取，避免「字符来自当前消息、token 来自上一轮」的错配
             (chars (cond ((plusp last-chars) last-chars)
                          ((and messages (> (length messages) 0))
                           (ctx-messages-chars messages))
                          ((plusp last-tok)
                           (round (* last-tok
                                     (if (and (numberp *ctx-chars-per-token*)
                                              (plusp *ctx-chars-per-token*))
                                         *ctx-chars-per-token*
                                         2.6))))
                          (t 0)))
             (tok (cond ((and (plusp last-tok) (plusp last-chars)) last-tok)
                        ((plusp chars) (ctx-tokens chars))
                        (t 0)))
             (hit (ctx-count *ctx-run-cache-hit*))
             (miss (ctx-count *ctx-run-cache-miss*))
             (total (+ hit miss))
             (parts nil))
        (when (plusp chars)
          (push (format nil "上下文 ~,1FK 字符 / 约 ~A tokens"
                        (/ chars 1000.0) (ctx-kfmt tok))
                parts))
        (when (plusp total)
          (push (format nil "缓存命中 ~D%"
                        (round (* 100.0 (/ (float hit 1.0) (float total 1.0)))))
                parts))
        (when parts
          (format nil "~{~A~^ · ~}" (nreverse parts))))
    (error () nil)))

;;; ── CLI 底部状态栏（缓存命中率 + 上下文占比） ───────

(defparameter *model-context-windows*
  '(("deepseek-flash" . 1048576)   ; DeepSeek-V4.1-Flash：官方 /models 返回 1M
    ("deepseek-v4-pro" . 1048576)  ; DeepSeek-V4-Pro：官方 /models 返回 1M
    ("deepseek-chat" . 131072)
    ("deepseek-reasoner" . 131072)
    ("deepseek-v3.2" . 131072)
    ("deepseek-v3.1" . 131072)
    ("deepseek-v3" . 65536)
    ("deepseek-r1" . 65536)
    ("deepseek-coder" . 65536))
  "静态兜底表：模型 → 最大上下文（tokens）。按最长前缀匹配。
    真正权威的数值来自官方 /models 接口（见 ctx-fetch-model-metadata），本表只在离线或未收录时兜底；
    仍未命中就不猜：状态栏只显示绝对 token 数，不显示百分比。")

(defparameter *ctx-window-tokens* nil
  "手工覆盖上下文窗口（tokens）；nil 表示按当前模型自动判定。")

(defparameter *ctx-model-metadata-ttl* 3600
  "模型元数据（上下文窗口）缓存有效期，单位秒。默认 1 小时刷新一次。")

(defparameter *ctx-model-metadata-enabled* t
  "是否允许向官方 /models 查询模型窗口。离线环境或不想联网时设为 nil。")

(defvar *ctx-model-window-cache* (make-hash-table :test 'equal)
  "model-id → context_window，来自官方 /models 的权威数值（会话级缓存）。")

(defvar *ctx-model-metadata-time* nil
  "上次尝试拉取 /models 的时间（universal-time）；nil 表示从未尝试。")

(defun ctx-current-model ()
  "当前生效的模型名（.env / 系统环境变量 / CLI /model 配置）。"
  (handler-case
      (let ((cfg (and (fboundp 'resolve-llm-config)
                      (resolve-llm-config :allow-empty-key t))))
        (and cfg (ignore-errors (llm-config-model cfg))))
    (error () nil)))

(defun ctx-models-url (base-url)
  "把 Anthropic 兼容地址（…/anthropic）归一化到 /models 端点。"
  (let* ((b (string-right-trim "/" (or base-url "")))
         (n (length b))
         (b (if (and (>= n 10) (string-equal b "/anthropic" :start1 (- n 10) :end1 n))
                (subseq b 0 (- n 10))
                b)))
    (format nil "~A/models"
            (if (plusp (length b)) b "https://api.deepseek.com"))))

(defun ctx-fetch-model-metadata (&key (timeout 6))
  "向官方 /models 拉取每个模型的 context_window，写入 *ctx-model-window-cache*。
    返回成功写入的模型个数；失败返回 nil（调用方无需处理）。
    无论成败都会刷新 *ctx-model-metadata-time*，避免网络异常时反复阻塞。"
  (setf *ctx-model-metadata-time* (get-universal-time))
  (let* ((cfg (ignore-errors (resolve-llm-config :allow-empty-key t)))
         (key (and cfg (ignore-errors (llm-config-api-key cfg)))))
    (when (and *ctx-model-metadata-enabled* (stringp key) (plusp (length key)))
      (handler-case
          (let* ((url (ctx-models-url (ignore-errors (llm-config-base-url cfg))))
                 (raw (string-trim '(#\Space #\Newline #\Return)
                                   (uiop:run-program
                                    (list "curl" "-sS" "-m" (princ-to-string timeout)
                                          "-H" (format nil "Authorization: Bearer ~A" key) url)
                                    :output :string :error-output :string :ignore-error-status t)))
                 (obj (ignore-errors (json-decode raw)))
                 (items (let ((d (and obj (ignore-errors (jget obj "data")))))
                          (cond ((vectorp d) (coerce d 'list))
                                ((listp d) d)
                                (t nil))))
                 (n 0))
            (dolist (it items)
              (let ((id (and (hash-table-p it) (ignore-errors (jget it "id"))))
                    (cw (and (hash-table-p it) (ignore-errors (jget it "context_window")))))
                (when (and (stringp id) (numberp cw) (plusp cw))
                  (setf (gethash id *ctx-model-window-cache*) (round cw))
                  (incf n))))
            n)
        (error () nil)))))

(defun ctx-model-metadata-stale-p ()
  "元数据缓存是否过期；TTL 被改成 nil 或非正数时退回默认 3600，避免类型错误中断状态栏取值链。"
  (let ((ttl (if (and (numberp *ctx-model-metadata-ttl*)
                      (plusp *ctx-model-metadata-ttl*))
                 *ctx-model-metadata-ttl*
                 3600)))
    (or (null *ctx-model-metadata-time*)
        (> (abs (- (get-universal-time) *ctx-model-metadata-time*)) ttl))))

(defun ctx-model-window-static (model)
  "静态表按最长前缀匹配模型名对应的窗口；未收录返回 nil（不猜）。"
  (when (and (stringp model) (plusp (length model)))
    (let ((best nil) (best-len 0))
      (dolist (pair *model-context-windows* best)
        (let ((prefix (car pair)))
          (when (and (>= (length model) (length prefix))
                     (string-equal prefix model :end2 (length prefix))
                     (> (length prefix) best-len))
            (setf best (cdr pair) best-len (length prefix))))))))

(defun ctx-model-window (model)
  "当前模型的上下文窗口：先查官方 /models 缓存（过期则刷新一次），再查静态兜底表。"
  (when (and (stringp model) (plusp (length model)))
    (or (gethash model *ctx-model-window-cache*)
        (progn
          (when (ctx-model-metadata-stale-p)
            (ignore-errors (ctx-fetch-model-metadata)))
          (or (gethash model *ctx-model-window-cache*)
              (ctx-model-window-static model))))))

;;; 注意：ctx-window 只服务于 CLI 状态栏展示。
;;; Agent 循环里的压缩、截断、重试、轮数控制都不读取它，
;;; 所以即使某个数值不准，也不会引起误压缩或误限流。

(defun ctx-window ()
  "当前模型的最大上下文（tokens），取值顺序：
    1. MYAGENT_CONTEXT_WINDOW（.env 或系统环境变量）；
    2. *ctx-window-tokens* 程序内覆盖；
    3. 官方 /models 返回的 context_window（缓存 1 小时）；
    4. *model-context-windows* 静态兜底表。
    都不命中返回 nil，状态栏只显示绝对 token 数，不编造上限。"
  (or (let ((v (and (fboundp 'get-env)
                    (ignore-errors (get-env "MYAGENT_CONTEXT_WINDOW")))))
        (and v (let ((n (ignore-errors (parse-integer v))))
                 (and n (plusp n) n))))
      ;; *ctx-window-tokens* 是程序内手工覆盖值，可能被设成字符串、nil 或非正数；
      ;; 直接原样返回会让下游 (plusp win) 抛类型错误，整条状态栏渲染链随之中断，故先归一化。
      (let ((w *ctx-window-tokens*))
        (and (numberp w) (plusp w) (round w)))
      (ctx-model-window (ctx-current-model))))

(defun ctx-kfmt (n)
  "把 token 数格式化为 950 / 2.9K / 128K / 1.0M。
   入参为 nil、负数或非数值（统计变量被手工改动）时按 0 处理，避免 round 抛类型错误中断状态栏渲染。"
  (let ((n (round (if (and (numberp n) (>= n 0)) n 0))))
    (cond ((< n 1000) (format nil "~D" n))
          ((< n 10000) (format nil "~,1FK" (/ n 1000.0)))
          ((< n 1000000) (format nil "~DK" (round (/ n 1000))))
          ((< n 10000000) (format nil "~,1FM" (/ n 1000000.0)))
          (t (format nil "~DM" (round (/ n 1000000)))))))

(defun ctx-pct (part total)
  "百分比取整：part / total 为非数值或 total 非正时返回 0，
   避免状态栏取值链因类型错误中断（nil 与 bignum 都已归一）。"
  (let ((part (if (and (numberp part) (>= part 0)) part 0))
        (total (if (and (numberp total) (plusp total)) total 0)))
    (cond ((<= total 0) 0)
          ((and (> part 0) (< (/ (float part 1.0) total) 0.01)) 1)
          (t (round (* 100.0 (/ (float part 1.0) total)))))))

(defun ctx-count (v)
  "把缓存计数与 prompt token 归一成非负整数：nil / 非数值 / 负数退回 0，
   避免状态栏与汇总取值链因 eval_lisp 误改计数而抛出类型错误。"
  (cond ((and (integerp v) (>= v 0)) v)
        ((and (numberp v) (plusp v)) (round v))
        (t 0)))

(defun ctx-status-line (&optional messages)
  "生成底部状态栏：本轮 DeepSeek 缓存命中率 + 当前上下文使用占比（并附会话均值）。
   无数据时返回 nil。messages 仅在缺用量数据时用于估算上下文规模。"
  (let* ((run-hit (ctx-count *ctx-run-cache-hit*))
         (run-miss (ctx-count *ctx-run-cache-miss*))
         (run-total (+ run-hit run-miss))
         (use-run (plusp run-total))
         (sess-hit (ctx-count *ctx-session-cache-hit*))
         (sess-miss (ctx-count *ctx-session-cache-miss*))
         (sess-total (+ sess-hit sess-miss))
         (hit (if use-run run-hit (+ sess-hit run-hit)))
         (miss (if use-run run-miss (+ sess-miss run-miss)))
         (total (+ hit miss))
         (prompt-tok (cond ((and (numberp *ctx-last-prompt-tokens*)
                                 (plusp *ctx-last-prompt-tokens*))
                            *ctx-last-prompt-tokens*)
                           ((and messages (> (length messages) 0))
                            (ctx-tokens (ctx-messages-chars messages)))
                           (t 0)))
         (parts nil))
    (when (plusp total)
      (push (format nil "~A缓存命中 ~D% (~A/~A)"
                    (if use-run "本轮" "")
                    (ctx-pct hit total) (ctx-kfmt hit) (ctx-kfmt total))
            parts))
    (let ((win (ctx-window)))
      (when (plusp prompt-tok)
        (push (if (and (numberp win) (plusp win))
                  (format nil "~@[~A ~]上下文 ~D% (~A/~A)"
                          (ctx-current-model) (ctx-pct prompt-tok win)
                          (ctx-kfmt prompt-tok) (ctx-kfmt win))
                  (format nil "~@[~A ~]上下文 ~A tokens（上限未知）" (ctx-current-model) (ctx-kfmt prompt-tok)))
              parts)))
    (when (and use-run (plusp sess-total))
      (push (format nil "会话均 ~D%" (ctx-pct sess-hit sess-total)) parts))
    (when parts
      (format nil "~{~A~^  ·  ~}" (nreverse parts)))))

(defun ctx-status-render (&optional messages)
  "返回带颜色的状态栏文本；无数据时返回 nil。占用越高颜色越警示。"
  (let ((line (ctx-status-line messages)))
    (when line
      (let* ((tok (ctx-count *ctx-last-prompt-tokens*))
             (win (ctx-window))
             (ratio (and (numberp win) (plusp win) (plusp tok)
                         (/ tok (float win 1.0)))))
        (cond ((and ratio (>= ratio 0.80)) (ui-colorize "1;31" line))
              ((and ratio (>= ratio 0.50)) (ui-colorize "1;33" line))
              (t (ui-dim line)))))))

(defvar *cli-last-print-source* nil
  "最近一次终端打印的来源：:status 表示刚打印过底部状态栏，供自省状态灯吸附到该行最右侧。")

(defvar *cli-status-line-width* 0
  "最近一次底部状态栏的显示宽度（列）。")

(defun ctx-status-print (&optional messages)
  "在 CLI 底部打印一行状态栏（无数据时不打印）。"
  (let ((line (ctx-status-render messages)))
    (when line
      (setf *cli-last-print-source* :status
            *cli-status-line-width* (display-width* line))
      (format t "~A~%" line)
      (finish-output)))
  nil)

(defun ctx-reset-session-stats ()
  "清空会话级统计（/clear 时调用）。"
  (setf *ctx-session-cache-hit* 0
        *ctx-session-cache-miss* 0
        *ctx-session-requests* 0
        *ctx-last-prompt-tokens* 0
        *ctx-last-prompt-chars* 0
        *ctx-run-cache-hit* 0
        *ctx-run-cache-miss* 0
        *ctx-compactions* 0
        *ctx-chars-after-compact* 0)
  nil)

;;; ── 统计口径冒烟自检（只读纯函数） ───────────────────
;; 目的：把「token 估算 / 缓存命中与未命中口径」变成可复跑的断言，
;; 避免后续调整 usage 字段兼容顺序时悄悄把命中率算错。
;; 回滚：删除本段与文件末尾的加载期调用即恢复无自检行为。

(defun ctx-accounting-self-check ()
  "返回失败样例列表；全部通过时返回 nil。只读，不修改任何统计变量。"
  (let ((failures nil))
    (flet ((check (name expected actual)
             (unless (equal expected actual)
               (push (list name expected actual) failures))))
      (check "ctx-tokens-nil" 0 (ctx-tokens nil))
      (check "ctx-tokens-zero" 0 (ctx-tokens 0))
      (check "ctx-brief-nil" "" (ctx-brief-text nil 10))
      ;; 小数串用量：部分网关把 token 数序列化成 "800.0"，必须仍能解析
      (check "usage-number-decimal-string" 800
             (round (or (ctx-usage-number " 800.0 ") 0)))
      (check "usage-number-garbage" nil (ctx-usage-number "800abc"))
      ;; DeepSeek 风格：只给总量时必须扣掉命中数
      (check "miss-deepseek-total" 400
             (cache-miss-tokens (jobj "prompt_tokens" 1000
                                      "prompt_cache_hit_tokens" 600)))
      ;; 命中数达到总量（服务端口径差异）：未命中应为 0，而非把总量重复计入
      (check "miss-full-hit" 0
             (cache-miss-tokens (jobj "prompt_tokens" 100
                                      "prompt_cache_hit_tokens" 100)))
      ;; Anthropic 风格：input_tokens 本身就是未缓存部分
      (check "miss-anthropic" 120
             (cache-miss-tokens (jobj "input_tokens" 120
                                      "cache_read_input_tokens" 880)))
      ;; 嵌套 details 写法也必须识别命中数
      (check "hit-nested-details" 300
             (cache-hit-tokens
              (jobj "prompt_tokens_details" (jobj "cached_tokens" 300))))
      ;; 部分兼容网关把用量序列化成带空白的字符串
      (check "usage-number-string" 1200 (ctx-usage-number " 1200 "))
      (check "usage-number-negative" nil (ctx-usage-number -5))
      ;; 趋势预测必须容忍非列表样本：传字符串时按无样本处理而非抛错
      (check "growth-non-list-samples" 0
             (getf (ctx-growth-forecast "not-a-list") :samples)))
    failures))

(defun ctx-accounting-self-check-print ()
  "加载期调用：打印自检失败项，全部通过返回 t；任何异常都不阻断加载。"
  (handler-case
      (let ((failures (ctx-accounting-self-check)))
        (dolist (f (nreverse failures))
          (ignore-errors
            (log-line "   [自检] 上下文统计口径失败：~A 期望 ~A 实际 ~A~%"
                      (first f) (second f) (third f))))
        (null failures))
    (error () nil)))

(defun ctx-tool-pairing-self-check ()
  "只读断言：完整配对零误报，缺失 result 或缺失 use 各报一条。返回失败列表。"
  (let ((failures nil))
    (flet ((check (name expected actual)
             (unless (equal expected actual)
               (push (list name expected actual) failures))))
      (let* ((u (jobj "type" "tool_use" "id" "t1"))
             (r (jobj "type" "tool_result" "tool_use_id" "t1"))
             (orphan-u (jobj "type" "tool_use" "id" "t2"))
             (orphan-r (jobj "type" "tool_result" "tool_use_id" "t3")))
        (check "pairing-complete" nil
               (ctx-orphan-tool-blocks
                (list (jobj "content" (list u))
                      (jobj "content" (list r)))))
        (check "pairing-missing-result" 1
               (length (ctx-orphan-tool-blocks
                        (list (jobj "content" (list orphan-u))))))
        (check "pairing-missing-use" 1
               (length (ctx-orphan-tool-blocks
                        (list (jobj "content" (list orphan-r))))))))
    failures))

(when (fboundp 'jobj)
  (ctx-accounting-self-check-print))

(defun ctx-dedup-self-check ()
  "只读断言：三条同正文结果应替换两处、节省字符等于两倍正文长度，且入参不被修改。
   返回失败列表；不接入真实注入路径。"
  (let ((failures nil)
        (body "same-body"))
    (flet ((check (name expected actual)
             (unless (equal expected actual)
               (push (list name expected actual) failures))))
      (let* ((r1 (jobj "type" "tool_result" "tool_use_id" "a" "content" body))
             (r2 (jobj "type" "tool_result" "tool_use_id" "b" "content" body))
             (r3 (jobj "type" "tool_result" "tool_use_id" "c" "content" body))
             (msgs (list (jobj "role" "user" "content" (list r1 r2 r3)))))
        (multiple-value-bind (out replaced saved) (ctx-dedup-tool-results msgs)
          (check "dedup-replaced" 2 replaced)
          (check "dedup-saved" (* 2 (length body)) saved)
          (check "dedup-input-intact" body
                 (ctx-get (first (ctx-blocks (first msgs))) "content"))
          (check "dedup-marker" "[重复工具结果，正文同上]"
                 (ctx-get (second (ctx-blocks (first out))) "content")))))
    failures))

;; 工具块配对完整性自检：失败只打印，不阻断加载
(when (and (fboundp 'jobj) (fboundp 'ctx-tool-pairing-self-check))
  (ignore-errors
    (dolist (f (nreverse (ctx-tool-pairing-self-check)))
      (log-line "   [自检] 工具块配对失败：~A 期望 ~A 实际 ~A~%"
                (first f) (second f) (third f)))))

;; 工具结果去重自检：失败只打印，不阻断加载
(when (and (fboundp 'jobj) (fboundp 'ctx-dedup-self-check))
  (ignore-errors
    (dolist (f (nreverse (ctx-dedup-self-check)))
      (log-line "   [自检] 工具结果去重失败：~A 期望 ~A 实际 ~A~%"
                (first f) (second f) (third f)))))

(defun ctx-compact-decision-self-check ()
  "只读断言：压缩决策的硬阈值、滞后上下界与基线夹取口径。返回失败列表，不残留全局状态。"
  (let ((failures nil))
    (flet ((check (name expected actual)
             (unless (equal expected actual)
               (push (list name expected actual) failures))))
      (check "decision-under-threshold" :skip (ctx-compact-decision 500 1000 0))
      (check "decision-over-threshold" :compact (ctx-compact-decision 1200 1000 0))
      ;; 上个会话残留的超大基线若不上夹，滞后上限会高于硬阈值，阈值以下也会误压缩
      (check "decision-stale-baseline-clamped" :compact
             (ctx-compact-decision 1050 1000 5000))
      ;; 基线较小时的滞后区间：750 以内跳过，超过才允许二次压缩
      (check "decision-hysteresis-skip" :skip (ctx-compact-decision 700 1000 500))
      (check "decision-hysteresis-compact" :compact (ctx-compact-decision 800 1000 500))
      ;; 坏入参不抛类型错误
      (check "decision-nil-chars" :skip (ctx-compact-decision nil 1000 0)))
    failures))

;; 压缩决策自检：失败只打印，不阻断加载
(when (fboundp 'ctx-compact-decision-self-check)
  (ignore-errors
    (dolist (f (nreverse (ctx-compact-decision-self-check)))
      (log-line "   [自检] 压缩决策失败：~A 期望 ~A 实际 ~A~%"
                (first f) (second f) (third f)))))


