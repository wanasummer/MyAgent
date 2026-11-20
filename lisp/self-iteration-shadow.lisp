;;;; lisp/self-iteration-shadow.lisp
;;;; 自省子 Agent 的影子克隆流程（带只读源码探查 + 独立 SBCL 编译与全量加载验证 + 主任务结束后合并）
;;;;
;;;; 核心流程：
;;;;   1. 触发：只要用户未在执行前台任务（*self-iteration-main-busy* 为 nil）且满足空闲/间隔/配额条件即触发；
;;;;   2. 探查：在给出修改建议前，允许调用只读工具（read_file / search_text / list_directory）查看真实源码，
;;;;      核实需求是否已完成、目标函数真实内容是什么，彻底杜绝盲猜；
;;;;   3. 后台继续：若自省进行中用户发起了前台主任务，后台自省继续完成克隆与独立 SBCL 验证，不中断；
;;;;   4. 延迟合并：验证通过的改动存入 *self-iteration-pending-merge*；若前台正在执行主任务或用户正在输入，
;;;;      严格等待主任务执行结束后（self-iteration-end-task 或下一轮空闲心跳）再原子写回并热重载；
;;;;   5. 失败保护：任何编译/加载/冒烟测试失败均直接丢弃克隆，连续失败触发冷却熔断。

(in-package :cl-user)

(defparameter *self-iteration-shadow-enabled*
  (self-iteration-env-flag "MYAGENT_SELF_ITERATION_SHADOW" t)
  "是否启用影子克隆模式。默认开启；设置 MYAGENT_SELF_ITERATION_SHADOW=0 可关闭。")

(defvar *self-iteration-shadow-merge-idle-seconds* 2
  "影子分支验证通过后，要求主控闲置至少多少秒才真正合并到主代码。
   真实值由 self-iteration-apply-intensity 按强度档位统一设定；
   此处仅作「本文件先于 self-iteration.lisp 加载」时的兜底默认。")

;; 历史问题：这里原为 defparameter，会在 self-iteration.lisp 之后加载时
;; 把强度档位设定的 merge-idle 再次覆盖（高档 1 被改回 2），
;; 造成「状态显示高档、实际参数是中档」的漂移。
;; 改为加载后按当前强度档位重新同步，defvar 本身不会覆盖已生效值。
(ignore-errors
  (when (and (fboundp 'self-iteration-apply-intensity)
             (boundp '*self-iteration-intensity*)
             *self-iteration-intensity*)
    (self-iteration-apply-intensity *self-iteration-intensity* :save nil)))

(defparameter *self-iteration-shadow-max-files* 3
  "一次影子迭代最多允许改动的文件数。")

(defparameter *self-iteration-shadow-max-tool-turns* 4
  "单次自省分析允许调用只读探查工具的最大轮数。")

(defparameter *self-iteration-shadow-verification-max-lines* 5000
  "验证记录报告最多保留最近多少行；防止追加型记录文件无限增长后一次性读入全部行占用内存。")

(defparameter *self-iteration-shadow-cleanup-seconds* 86400
  "影子目录超过该秒数（默认 1 天）未合并则自动清理。")

(defvar *self-iteration-shadow-current-edits* nil
  "最近一次进入预检的候选 edits，仅在内存中保留，供验证失败时计算指纹写复盘卡。")

(defvar *self-iteration-shadow-state* :idle
  "影子流程状态：:idle / :inspecting / :building / :verifying / :pending-merge / :merging / :rejected。")

(defvar *self-iteration-pending-merge* nil
  "等待主任务结束后合并的改动：(:dir 克隆目录 :files ((相对路径 . 原始内容) ...) :changed 相对路径列表 :parsed 结论plist :reason 触发原因)。")

;;; ── 影子目录管理 ─────────────────────────────────────

(defun self-iteration-shadow-root ()
  "影子克隆根目录（项目根下的 .myagent/shadow）。"
  (resolve-path (format nil "~A/.myagent/shadow" (resolve-path "."))))

(defun self-iteration-shadow-cleanup ()
  "清理超时的影子目录。"
  (let ((root (self-iteration-shadow-root)))
    (when (uiop:file-exists-p (native-file-pathname root))
      (dolist (d (ignore-errors (uiop:subdirectories (uiop:ensure-directory-pathname root))))
        (let* ((pending (and (boundp '*self-iteration-pending-merge*)
                             *self-iteration-pending-merge*))
               (pending-dir (and (listp pending)
                                 (self-iteration-safe-plist-get pending :dir)))
               ;; 待合并克隆仍在队列里时绝不清理：合并阶段需要从克隆目录读取新内容，
               ;; 目录被删会让已验证改动在合并时静默失败。
               (in-use (and pending-dir
                            (ignore-errors
                              (uiop:pathname-equal
                               (uiop:ensure-directory-pathname d)
                               (uiop:ensure-directory-pathname pending-dir)))))
               (mt (ignore-errors (file-write-date d))))
          (when (and mt (not in-use)
                     (> (- (get-universal-time) mt) *self-iteration-shadow-cleanup-seconds*))
            (ignore-errors (uiop:delete-directory-tree d :validate t)))))))
  t)

(defun self-iteration-shadow-create ()
  "基于当前主版本创建轻量克隆，返回克隆目录字符串。"
  (let* ((stamp (format nil "~D-~D" (get-universal-time) (random 1000000)))
         (dir (format nil "~A/~A" (self-iteration-shadow-root) stamp))
         (files (append *core-lisp-files* '("run.lisp" "Agents.md" "notes/roadmap.md"))))
    (ensure-directories-exist (native-file-pathname (format nil "~A/x" dir)))
    (dolist (rel files)
      (let ((src (ignore-errors (resolve-path rel))))
        (when (and src (uiop:file-exists-p (native-file-pathname src)))
          (let ((dst (format nil "~A/~A" dir rel)))
            (ensure-directories-exist (native-file-pathname dst))
            (ignore-errors (uiop:copy-file (native-file-pathname src)
                                           (native-file-pathname dst)))))))
    dir))

;;; ── 只读探查工具集（供自省子 Agent 查看真实代码，杜绝盲猜） ──

(defun self-iteration-shadow-read-only-tools ()
  "返回供自省子 Agent 使用的探查与自省记忆工具定义列表。
   只读探查（read_file / search_text / list_directory）+ 自省专属记忆
   （save_self_memory / list_self_memories）；后者只写
   .myagent/self-iteration-memory，绝不会触碰主进程记忆目录。"
  (list
   (jobj "name" "read_file"
         "description" "只读读取项目文件内容（支持指定起始行与结束行），用于在提出代码修改前查看目标文件的真实源码。"
         "input_schema"
         (jobj "type" "object"
               "properties"
               (jobj "filePath" (prop-spec "string" "相对路径，如 lisp/cli.lisp 或 lisp/ui.lisp")
                     "startLine" (prop-spec "integer" "起始行号（1基，可选）")
                     "endLine" (prop-spec "integer" "结束行号（含，可选）"))
               "required" '("filePath")))
   (jobj "name" "search_text"
         "description" "在指定文件中搜索关键词，返回匹配的行号与行内容。"
         "input_schema"
         (jobj "type" "object"
               "properties"
               (jobj "filePath" (prop-spec "string" "要搜索的文件路径，如 lisp/cli.lisp")
                     "searchText" (prop-spec "string" "要搜索的关键词或函数名"))
               "required" '("filePath" "searchText")))
   (jobj "name" "list_directory"
         "description" "列出目录下的文件列表。"
         "input_schema"
         (jobj "type" "object"
               "properties"
               (jobj "dirPath" (prop-spec "string" "目录路径，默认为 ."))
               "required" '("dirPath")))
   ;; 自省专属记忆：唯一允许写入的目标是自省记忆目录，绝不触碰主进程记忆
   (jobj "name" "save_self_memory"
         "description" "把一条经验写入自省专属记忆目录（与主进程记忆物理隔离）。只写跨轮次可复用的机制契约、防回归要点与长期目标的稳定结论；一次性任务细节不要写。"
         "input_schema"
         (jobj "type" "object"
               "properties"
               (jobj "name" (prop-spec "string" "记忆名称，kebab-case，不含路径分隔符")
                     "description" (prop-spec "string" "一行概要")
                     "content" (prop-spec "string" "完整 Markdown 内容"))
               "required" '("name" "description" "content")))
   (jobj "name" "list_self_memories"
         "description" "列出自省专属记忆（名称 / 描述 / 类型）。只读自省记忆目录，看不到主进程记忆。"
         "input_schema"
         (jobj "type" "object"
               "properties" (jobj)
               "required" '()))))

(defun self-iteration-shadow-read-slice (filepath start-line end-line)
  "读取文件指定行区间（最多返回 8000 字符），供自省探查使用。"
  (let* ((resolved (ignore-errors (resolve-path filepath)))
         (text (and resolved (self-iteration-read-text resolved))))
    (if (not (stringp text))
        (jobj "success" :false "error" (format nil "文件不存在或无法读取: ~A" filepath))
        (let* ((lines (uiop:split-string text :separator '(#\Newline)))
               (total (length lines))
               (s (min total (max 1 (or (and (integerp start-line) start-line) 1))))
               (e (min total (max s (or (and (integerp end-line) end-line) (min total (+ s 160))))))
               (slice (if (and (plusp total) (<= 1 s e))
                          (subseq lines (1- s) e)
                          nil))
               (joined (format nil "~{~A~^~%~}" slice)))
          (jobj "success" t
                "filePath" filepath
                "totalLines" total
                "startLine" s
                "endLine" e
                "content" (self-iteration-truncate joined 8000))))))

(defun self-iteration-shadow-exec-readonly-tool (name input)
  "执行单个自省探查或自省记忆工具调用，返回 JSON 字符串。"
  (let ((args (if (hash-table-p input) input (jobj))))
    (handler-case
        (let ((res
                (cond
                  ((string= name "read_file")
                   (self-iteration-shadow-read-slice
                    (or (jget args "filePath") "")
                    (jget args "startLine")
                    (jget args "endLine")))
                  ((string= name "search_text")
                   (search-in-file (or (jget args "filePath") "")
                                   (or (jget args "searchText") "")))
                  ((string= name "list_directory")
                   (list-directory-entries (or (jget args "dirPath") ".")
                                           :recursive nil))
                  ((string= name "save_self_memory")
                   (jobj "success"
                         (if (self-iteration-save-memory
                              (jget args "name")
                              (jget args "description")
                              (jget args "content"))
                             t :false)
                         "dir" (self-iteration-memory-dir)))
                  ((string= name "list_self_memories")
                   (let ((entries (or (ignore-errors (self-iteration-memory-entries 20)) nil)))
                     (jobj "count" (length entries)
                           "memories" (mapcar (lambda (e)
                                                (jobj "name" (getf e :name)
                                                      "description" (getf e :description)
                                                      "type" (getf e :type)))
                                              entries))))
                  (t
                   (jobj "error" (format nil "自省探查工具不支持: ~A（只读探查 + 自省记忆写入）" name))))))
          (let ((s (if (stringp res) res (json-encode res))))
            (self-iteration-truncate s 6000)))
      (error (e)
        (json-encode (jobj "error" (format nil "~A" e)))))))

;;; ── 改动合法性校验（防止破坏包头或注入无效代码） ─────

(defun self-iteration-shadow-valid-lisp-structure-p (rel new-text)
  "校验修改后的 .lisp 文件结构合法性：
1. 若文件包含 (in-package ...)，则其前面只允许注释或空行，绝不允许把 (defun / (defvar 等插到 (in-package ...) 之前；
2. 只做包声明位置检查，不做括号平衡校验（括号层面的错误交由独立 SBCL 编译/加载验证环节拦截）。"
  (if (not (and (>= (length rel) 5)
                (string-equal ".lisp" (subseq rel (- (length rel) 5)))))
      t
      (let* ((lines (uiop:split-string new-text :separator '(#\Newline)))
             (pkg-index
               (loop for line in lines
                     for i from 0
                     for trimmed = (string-left-trim '(#\Space #\Tab #\Return) line)
                     when (and (>= (length trimmed) 11)
                               (string-equal "(in-package" (subseq trimmed 0 11)))
                       return i)))
        ;; 只有行首的 (in-package 才算包声明起点：注释或文档字符串里提到的
        ;; (in-package 不再被误当作声明，避免真正的包声明之前插入代码却检查通过。
        (when pkg-index
          (loop for line in (subseq lines 0 pkg-index)
                for trimmed = (string-left-trim '(#\Space #\Tab #\Return) line)
                when (and (plusp (length trimmed))
                          (not (char= (char trimmed 0) #\;)))
                  do (return-from self-iteration-shadow-valid-lisp-structure-p nil)))
        t)))

(defun self-iteration-shadow-edit-allowed-p (edit)
  "检查单个 edit 对象的字段完整性与安全边界。"
  (let ((file (self-iteration-safe-plist-get edit :file))
        (find-text (self-iteration-safe-plist-get edit :find))
        (replace-text (self-iteration-safe-plist-get edit :replace)))
    (and (stringp file)
         (plusp (length (trim-whitespace file)))
         (let ((trimmed (trim-whitespace file)))
           (and (not (search ".." trimmed))
                (not (char= (char trimmed 0) #\/))
                (not (char= (char trimmed 0) #\\))
                (null (search ":" trimmed))))
         (not (search ".env" file :test #'char-equal))
         (not (search ".myagent" file :test #'char-equal))
         (not (search "self-iteration-log" file :test #'char-equal))
         (not (search "self-iteration-backlog" file :test #'char-equal))
         (stringp find-text)
         (>= (length (trim-whitespace find-text)) 8)
         (stringp replace-text)
         (<= (length replace-text) 8000)
         (string/= find-text replace-text))))

(defun self-iteration-safe-plist-get (plist key)
  "安全读取 plist：非真列表（含点对）、长度非整数或为奇数时返回 nil。
避免 SBCL 的 getf 在奇数长度列表上抛 malformed property list，
也避免 length 在点对列表上抛 type-error，把可用的自省改动误判为解析失败。"
  (and (listp plist)
       (let ((len (ignore-errors (length plist))))
         (and (integerp len) (evenp len)))
       (ignore-errors (getf plist key))))

(defun self-iteration-shadow-normalize-edits (parsed)
  "从 parsed 中提取归一化后的 edits 列表（兼容单个 :edit 与多个 :edits）。
判断单个 edit 与 edit 列表时必须经过 self-iteration-safe-plist-get：
模型只给 1 条或 3 条 edits 时，getf 会因奇数长度报 malformed property list。"
  (let ((edits (self-iteration-safe-plist-get parsed :edits))
        (single (self-iteration-safe-plist-get parsed :edit)))
    (cond
      ;; 单个 edit 对象（plist）
      ((self-iteration-safe-plist-get edits :file) (list edits))
      ;; 多个 edit 对象（list of plist）
      ((and (listp edits)
            (consp edits)
            (self-iteration-safe-plist-get (car edits) :file))
       edits)
      ((self-iteration-safe-plist-get single :file) (list single))
      (t nil))))

;;; ── 独立 SBCL 子进程执行改动与全量编译+加载验证 ──────

(defun self-iteration-sbcl-executable ()
  "用于独立验证的 SBCL 可执行文件；优先使用 MYAGENT_SBCL 或项目内置 bin/sbcl.exe。"
  (let ((env-sbcl (and (fboundp 'get-env) (ignore-errors (get-env "MYAGENT_SBCL"))))
        (bundled (ignore-errors (resolve-path "bin/sbcl.exe"))))
    (cond
      ((and (stringp env-sbcl) (plusp (length (trim-whitespace env-sbcl))))
       (trim-whitespace env-sbcl))
      ((and bundled (uiop:file-exists-p (native-file-pathname bundled)))
       (uiop:native-namestring (native-file-pathname bundled)))
      (t #+win32 "sbcl.exe" #-win32 "sbcl"))))

(defun self-iteration-shadow-edit-fingerprint (edits)
  "纯函数：对一组 edits 计算稳定指纹（文件 + find + replace 的字符加权和）。
不调用 sxhash，保证同一片段跨会话得到相同指纹；非字符串字段直接跳过。"
  (let ((sum 17))
    (dolist (edit (if (listp edits) edits nil))
      (dolist (key '(:file :find :replace))
        (let ((text (self-iteration-safe-plist-get edit key)))
          (when (stringp text)
            (dotimes (i (length text))
              (setf sum (mod (+ (* sum 31) (char-code (char text i))) 2147483647))))))
      (setf sum (mod (+ (* sum 31) 7) 2147483647)))
    (format nil "~8,'0X" sum)))

(defun self-iteration-shadow-failure-card-path ()
  "失败复盘卡落盘路径（自省专属目录，与主进程记忆物理隔离）。"
  (merge-pathnames "failure-cards.txt"
                   (uiop:ensure-directory-pathname (self-iteration-memory-dir))))

(defun self-iteration-shadow-record-failure-card (edits stage reason)
  "验证失败后追加一条复盘卡：时间戳|指纹|文件列表|阶段|摘要。
只写自省专属目录；任何写盘异常都被吸收，不影响验证主流程。"
  (let* ((path (self-iteration-shadow-failure-card-path))
         (clean (let ((s (and (stringp reason) (substitute #\Space #\Newline reason))))
                  (if s (subseq s 0 (min 120 (length s))) "")))
         (stage-text (let ((s (and (stringp stage) (trim-whitespace stage))))
                       (if (and s (plusp (length s))) (substitute #\Space #\| (substitute #\Space #\Newline (substitute #\Space #\Return s))) "-")))
         (files (let (acc)
                  (dolist (edit (if (listp edits) edits nil))
                    (let ((file (self-iteration-safe-plist-get edit :file)))
                      (when (and (stringp file) (plusp (length (trim-whitespace file))))
                        (pushnew (substitute #\Space #\| (trim-whitespace file))
                                 acc :test #'string=))))
                  (nreverse acc))))
    (ignore-errors
      (ensure-directories-exist path)
      (with-open-file (s path :direction :output :if-exists :append
                              :if-does-not-exist :create
                              :external-format :utf-8)
        (format s "~A|~A|~{~A~^,~}|~A|~A~%"
                (if (fboundp 'self-iteration-timestamp) (self-iteration-timestamp) "")
                (self-iteration-shadow-edit-fingerprint edits)
                files stage-text clean)))
    path))

(defun self-iteration-shadow-fragment-cooldown-p (edits &key (window 20))
  "只读查询：最近 WINDOW 条失败复盘卡中是否已有同一补丁片段指纹。
命中返回 t；只读自省专属目录，不修改任何状态。"
  (let* ((path (self-iteration-shadow-failure-card-path))
         (fingerprint (self-iteration-shadow-edit-fingerprint edits))
         (lines nil))
    (when (probe-file path)
      (ignore-errors
        (with-open-file (s path :external-format :utf-8)
          (loop for line = (read-line s nil nil)
                while line
                do (push line lines)))))
    (let ((recent (last (nreverse lines)
                        (if (and (integerp window) (plusp window)) window 20))))
      (some (lambda (line)
              (let ((fields (ignore-errors
                              (uiop:split-string line :separator '(#\|)))))
                (and (consp fields)
                     (>= (length fields) 2)
                     (string= (string-upcase (trim-whitespace (second fields)))
                              fingerprint))))
            recent))))

(defun self-iteration-shadow-failure-card-fields (line)
  "纯函数：把一行失败复盘卡解析为 plist，结构不完整时返回 nil。
字段格式与 record-failure-card 一致：timestamp|fingerprint|file1,file2|stage|summary。
只解析字符串，不读盘、不写盘，可独立自测。"
  (let* ((trimmed (and (stringp line) (trim-whitespace line)))
         (fields (and trimmed
                      (plusp (length trimmed))
                      (ignore-errors
                        (uiop:split-string trimmed :separator '(#\|))))))
    (when (and (consp fields) (>= (length fields) 5))
      (let ((fingerprint (string-upcase (trim-whitespace (second fields))))
            (stage (trim-whitespace (fourth fields))))
        (when (and (plusp (length fingerprint)) (plusp (length stage)))
          (list :time (trim-whitespace (first fields))
                :fingerprint fingerprint
                :files (remove-if (lambda (s) (zerop (length s)))
                                  (mapcar #'trim-whitespace
                                          (ignore-errors
                                            (uiop:split-string (third fields)
                                                               :separator '(#\,)))))
                :stage stage
                :summary (trim-whitespace (fifth fields))))))))

(defun self-iteration-shadow-avoidance-rules (lines &key resolved-files (min-count 1))
  "纯函数：从失败复盘卡行提炼可检索避坑短规则（只读）。
同一文件的多张卡片合并为一条规则，记录覆盖阶段、证据指纹、出现次数与最新摘要；
RESOLVED-FILES 中的文件视为已解决并跳过。每条规则含 :scope、:stages、:trigger、
:revocation 与稳定 :rule-id，返回 :rules、:total、:resolved-skipped 与稳定指纹。
不读盘、不写盘、不碰自省记忆目录，连续两次调用结果一致。"
  (let ((table nil)
        (resolved nil)
        (skipped nil))
    (dolist (f (if (listp resolved-files) resolved-files nil))
      (when (stringp f)
        (let ((name (trim-whitespace f)))
          (when (plusp (length name))
            (pushnew name resolved :test #'string-equal)))))
    (dolist (line (if (listp lines) lines nil))
      (let ((parsed (self-iteration-shadow-failure-card-fields line)))
        (when parsed
          (dolist (file (getf parsed :files))
            (cond
              ((member file resolved :test #'string-equal)
               (pushnew file skipped :test #'string-equal))
              (t
               (let ((cell (assoc file table :test #'string-equal)))
                 (if cell
                     (let* ((entry (cdr cell))
                            (stages (getf entry :stages))
                            (stage (getf parsed :stage)))
                       (unless (member stage stages :test #'string=)
                         (setf stages (append stages (list stage))))
                       (setf (getf entry :stages) stages
                             (getf entry :count) (1+ (getf entry :count))
                             (getf entry :summary) (or (getf parsed :summary)
                                                       (getf entry :summary)))
                       (pushnew (getf parsed :fingerprint)
                                (getf entry :fingerprints) :test #'string=)
                       (setf (cdr cell) entry))
                     (push (cons file
                                 (list :scope file
                                       :stages (list (getf parsed :stage))
                                       :count 1
                                       :fingerprints (list (getf parsed :fingerprint))
                                       :summary (getf parsed :summary)))
                           table)))))))))
    (let ((rules (loop for (file . entry) in (nreverse table)
                       when (>= (getf entry :count)
                                (if (and (integerp min-count) (plusp min-count))
                                    min-count
                                    1))
                         collect (list :rule-id (sxhash file)
                                       :scope file
                                       :stages (getf entry :stages)
                                       :count (getf entry :count)
                                       :fingerprints (nreverse (getf entry :fingerprints))
                                       :trigger (format nil "文件 ~A 在阶段 ~{~A~^、~} 累计失败 ~D 次"
                                                        file (getf entry :stages)
                                                        (getf entry :count))
                                       :revocation "该文件验证通过或此后连续两轮无新失败卡即撤销"
                                       :summary (getf entry :summary))
                         into acc
                       finally (return acc))))
      (list :rules rules
            :total (length rules)
            :resolved-skipped (length skipped)
            :fingerprint (sxhash (mapcar (lambda (r)
                                           (list (getf r :scope)
                                                 (getf r :stages)
                                                 (getf r :count)))
                                         rules))))))

(defun self-iteration-shadow-avoidance-rules-selftest ()
  "纯函数自检：同文件不同阶段两张失败卡加另一文件一条已解决结果，断言仅一条规则且指纹稳定。"
  (let* ((lines (list "t1|FP-A|lisp/a.lisp|compile|阶段一失败"
                      "t2|FP-B|lisp/a.lisp|verify|阶段二失败"
                      "t3|FP-C|lisp/b.lisp|verify|已修复"))
         (r1 (self-iteration-shadow-avoidance-rules lines :resolved-files '("lisp/b.lisp")))
         (r2 (self-iteration-shadow-avoidance-rules lines :resolved-files '("lisp/b.lisp")))
         (rule (first (getf r1 :rules))))
    (list :total (getf r1 :total)
          :scope (getf rule :scope)
          :revocation-p (and (stringp (getf rule :revocation))
                             (plusp (length (getf rule :revocation))))
          :stable-p (= (getf r1 :fingerprint) (getf r2 :fingerprint))
          :fingerprint (getf r1 :fingerprint))))

(defun self-iteration-shadow-failure-repair-hint (lines &key fingerprint)
  "纯函数：把失败复盘卡行按指纹归并，返回一条只读修复建议 plist。
同一指纹取文件中靠后（最新）一条卡片作为阶段与文件来源，并累计出现次数；
给定 FINGERPRINT 时只汇总该指纹，未命中返回 nil。只读 LINES，不写盘、
不修改复盘卡文件，可独立自测。"
  (let ((target (and (stringp fingerprint)
                     (string-upcase (trim-whitespace fingerprint))))
        (acc nil))
    (dolist (line lines)
      (let ((parsed (self-iteration-shadow-failure-card-fields line)))
        (when parsed
          (let ((fp (getf parsed :fingerprint)))
            (when (or (null target) (string= fp target))
              (let ((cell (assoc fp acc :test #'string=)))
                (if cell
                    (setf (cdr cell) (list (1+ (second cell)) parsed))
                    (push (cons fp (list 1 parsed)) acc))))))))
    (when acc
      (let* ((hit (if target
                      (assoc target acc :test #'string=)
                      (first acc)))
             (latest (and hit (third hit))))
        (when latest
          (list :fingerprint (first hit)
                :count (second hit)
                :stage (getf latest :stage)
                :files (getf latest :files)
                :summary (getf latest :summary)))))))

(defun self-iteration-shadow-failure-repair-hint-query (&key fingerprint (window 60))
  "只读查询：读取最近 WINDOW 行失败复盘卡并聚合出一条修复建议。
返回 plist 或 nil；只读自省专属目录，异常全部吸收，不影响验证主流程。"
  (let* ((path (self-iteration-shadow-failure-card-path))
         (lines nil))
    (when (probe-file path)
      (ignore-errors
        (with-open-file (s path :external-format :utf-8)
          (loop for line = (read-line s nil nil)
                while line
                do (push line lines)))))
    (let ((recent (last (nreverse lines)
                        (if (and (integerp window) (plusp window)) window 60))))
      (ignore-errors
        (self-iteration-shadow-failure-repair-hint recent :fingerprint fingerprint)))))

(defun self-iteration-shadow-precheck-edits (edits)
  "对应候选 EDITS 做克隆应用前的纯函数预检，返回首个失败原因字符串；全部通过时返回 nil。
四重预检：file 必须是非空字符串；find 去除首尾空白后至少 8 字符；
replace 必须是字符串（缺失时 concatenate 会把 nil 当空串，find 片段会被静默删除）；
同一文件内不得出现重复的 find 片段（重复等价于唯一性无法满足）。
额外校验整批目标文件数上限。函数不读文件、不写盘，仅把候选记入 *self-iteration-shadow-current-edits* 供失败复盘使用，可独立自测。"
  (setf *self-iteration-shadow-current-edits* edits)
  (cond
    ((not (listp edits)) "edits 不是列表")
    ((null edits) "edits 为空")
    ((self-iteration-shadow-fragment-cooldown-p edits)
     (format nil "补丁片段处于失败冷却期，拒绝重复提交: ~A"
             (self-iteration-shadow-edit-fingerprint edits)))
    (t
     (let ((seen nil)
           (files nil)
           (first-reason nil))
       (dolist (edit edits)
         (unless first-reason
           (let ((file (self-iteration-safe-plist-get edit :file))
                 (find-text (self-iteration-safe-plist-get edit :find)))
             (cond
               ((not (stringp file))
                (setf first-reason (format nil "file 字段不是字符串: ~S" file)))
               ((zerop (length (trim-whitespace file)))
                (setf first-reason "file 字段为空字符串"))
               ((let ((tfile (trim-whitespace file)))
                  (or (search ".." tfile)
                      (char= (char tfile 0) #\/)
                      (char= (char tfile 0) #\\)
                      (search ":" tfile)))
                (setf first-reason (format nil "file 路径不安全: ~S" file)))
               ((not (stringp find-text))
                (setf first-reason (format nil "find 字段不是字符串: ~S" find-text)))
               ((< (length (trim-whitespace find-text)) 8)
                (setf first-reason (format nil "find 片段过短（不足 8 字符）: ~S" find-text)))
               ((not (stringp (self-iteration-safe-plist-get edit :replace)))
                (setf first-reason
                      (format nil "replace 字段不是字符串: ~S"
                              (self-iteration-safe-plist-get edit :replace))))
               (t
                (let ((key (list file find-text)))
                  (cond
                    ((member key seen :test #'equal)
                     (setf first-reason (format nil "同一文件内 find 片段重复: ~A" file)))
                    (t
                     (push key seen)
                     (pushnew file files :test #'string=)))))))))
       (cond
         (first-reason first-reason)
         ((> (length files) *self-iteration-shadow-max-files*)
          (format nil "目标文件数 ~D 超过上限 ~D"
                  (length files) *self-iteration-shadow-max-files*))
         (t nil))))))

(defun self-iteration-shadow-snapshot-originals (edits)
  "在创建克隆之前记录 EDITS 目标文件在主工作区的原始内容，返回 (相对路径 . 内容) 列表。
合并阶段用这份『克隆基线』同时做冲突检测与失败回滚：若主文件在克隆构建或验证期间被
改动，当前内容与基线不一致即判冲突并放弃合并，绝不静默覆盖用户改动。
任一目标文件读取失败时返回 nil，调用方据此整批放弃，避免基线缺失导致冲突检测与回滚同时失效。"
  (let ((files nil))
    (dolist (edit edits)
      (let ((rel (self-iteration-safe-plist-get edit :file)))
        (when (and (stringp rel) (plusp (length (trim-whitespace rel))))
          (pushnew rel files :test #'string=))))
    (let ((out nil))
      (dolist (rel files)
        (let ((text (ignore-errors
                      (uiop:read-file-string
                       (native-file-pathname (resolve-path rel))
                       :external-format :utf-8))))
          (unless (stringp text)
            (return-from self-iteration-shadow-snapshot-originals nil))
          (push (cons rel text) out)))
      (nreverse out))))

(defun self-iteration-shadow-apply-edits (dir edits)
  "在克隆目录 DIR 中依次应用 EDITS 列表；
要求每一处 find 在目标文件中精确唯一出现，且修改后的 Lisp 结构合法。
全部成功返回被修改的相对路径列表（去重），任一失败返回 nil。"
  (let ((changed nil))
    ;; 克隆应用前先做纯函数预检：file 类型、find 长度、同文件 find 重复与文件数上限。
    ;; 任一不满足仍整批拒绝，拒绝结果不变，但把首个原因写 stderr 以便定位。
    (let ((reason (self-iteration-shadow-precheck-edits edits)))
      (when reason
        (ignore-errors
          (format *error-output* "~&[self-iteration] edits 预检拒绝: ~A~%" reason))
        (return-from self-iteration-shadow-apply-edits nil)))
    (dolist (edit edits)
      (unless (self-iteration-shadow-edit-allowed-p edit)
        ;; 预检通过但单条规则（路径黑名单 / replace 过长 / find 与 replace 相同）
        ;; 不通过时把目标文件写到 stderr，避免候选被静默丢弃后无从排查。
        (ignore-errors
          (format *error-output*
                  "~&[self-iteration] 单条 edit 规则拒绝: ~A~%"
                  (self-iteration-safe-plist-get edit :file)))
        (return-from self-iteration-shadow-apply-edits nil))
      (let* ((rel (self-iteration-safe-plist-get edit :file))
             (find-text (self-iteration-safe-plist-get edit :find))
             (replace-text (self-iteration-safe-plist-get edit :replace))
             (src (format nil "~A/~A" dir rel))
             (text (ignore-errors
                     (uiop:read-file-string (native-file-pathname src)
                                            :external-format :utf-8))))
        (unless (and (stringp text) (stringp replace-text))
          (return-from self-iteration-shadow-apply-edits nil))
        (let* ((pos (search find-text text))
               (next (and pos (search find-text text :start2 (+ pos (length find-text))))))
          (unless (and pos (null next))
            (return-from self-iteration-shadow-apply-edits nil))
          (let ((new-text (concatenate 'string
                                       (subseq text 0 pos)
                                       replace-text
                                       (subseq text (+ pos (length find-text))))))
            (unless (self-iteration-shadow-valid-lisp-structure-p rel new-text)
              (return-from self-iteration-shadow-apply-edits nil))
            (unless (myagent-write-file-direct src new-text)
              (return-from self-iteration-shadow-apply-edits nil))
            (pushnew rel changed :test #'string=)))))
    (nreverse changed)))

(defun self-iteration-shadow-verification-record-path ()
  "沙箱验证结构化记录的落盘路径（自省专属目录，与主进程记忆物理隔离）。"
  (merge-pathnames "verification-records.txt"
                   (uiop:ensure-directory-pathname (self-iteration-memory-dir))))

(defun self-iteration-shadow-record-verification (ok files summary &key stage elapsed)
  "把一次影子克隆验证的结果、涉及文件与摘要追加到自省专属记录文件，返回记录路径。
可选 STAGE（失败阶段，如 compile/load/smoke）与 ELAPSED（毫秒）以追加字段落盘；
旧的四字段记录仍可被校验函数与报告解析，保证向后兼容。"
  (let* ((path (self-iteration-shadow-verification-record-path))
         (clean0 (substitute #\Space #\| (substitute #\Space #\Newline (or summary ""))))
         (clean (subseq clean0 0 (min 200 (length clean0)))))
    (ignore-errors
      (ensure-directories-exist path)
      (with-open-file (s path :direction :output :if-exists :append
                              :if-does-not-exist :create
                              :external-format :utf-8)
        (let ((stage-text (or (and (stringp stage)
                                   (plusp (length (trim-whitespace stage)))
                                   (substitute #\Space #\| (substitute #\Space #\Newline (substitute #\Space #\Return (trim-whitespace stage)))))
                              "-"))
              (elapsed-text (if (and (numberp elapsed) (>= elapsed 0))
                                (format nil "~D" (round elapsed))
                                "-")))
          (format s "~A|~A|~{~A~^,~}|~A|~A|~A~%"
                  (if (fboundp 'self-iteration-timestamp)
                      (self-iteration-timestamp) "")
                  (if ok "ok" "fail")
                  files
                  clean
                  stage-text
                  elapsed-text))))
    (unless ok
      (ignore-errors
        (self-iteration-shadow-record-failure-card
         *self-iteration-shadow-current-edits* stage summary)))
    path))

(defun self-iteration-shadow-verification-line-p (line)
  "纯函数：判断一行是否为结构完整的沙箱验证记录。
记录格式为 timestamp|status|files|summary，要求至少四个字段且状态为 ok 或 fail，
用于滤掉手工编辑或写盘中断产生的空白行与残行，避免污染通过率统计。"
  (let* ((trimmed (and (stringp line) (trim-whitespace line)))
         (fields (and trimmed
                      (plusp (length trimmed))
                      (ignore-errors
                        (uiop:split-string trimmed :separator '(#\|))))))
    (and (consp fields)
         (>= (length fields) 4)
         (let ((status (string-downcase (trim-whitespace (second fields)))))
           (or (string= status "ok") (string= status "fail"))))))

(defun self-iteration-shadow-failure-stage-tally (lines)
  "纯函数：从验证记录行统计失败阶段分布，返回按次数降序的 (阶段名 . 次数) 列表。
只统计状态为 fail 且第五字段（stage）非空的记录，旧四字段样本自动跳过。"
  (let ((table (make-hash-table :test #'equal)))
    (dolist (line lines)
      (let* ((fields (and (stringp line)
                          (ignore-errors
                            (uiop:split-string line :separator '(#\|)))))
             (status (and (consp fields) (>= (length fields) 3)
                          (string-downcase (trim-whitespace (second fields)))))
             (stage (and (consp fields) (>= (length fields) 5)
                         (trim-whitespace (fifth fields)))))
        (when (and (stringp status) (string= status "fail")
                   (stringp stage) (plusp (length stage))
                   (not (string= stage "-")))
          (incf (gethash stage table 0)))))
    (sort (loop for k being the hash-keys of table using (hash-value v)
                collect (cons k v))
          (lambda (a b)
            (or (> (cdr a) (cdr b))
                (and (= (cdr a) (cdr b))
                     (string< (car a) (car b))))))))

(defun self-iteration-shadow-verification-parse-fields (line)
  "纯函数：把一条验证记录行解析为 :status / :stage / :elapsed（毫秒）plist。
残行、状态非法或耗时非整数时对应字段为空，供聚合函数安全消费，不抛错。"
  (let* ((trimmed (and (stringp line) (trim-whitespace line)))
         (fields (and trimmed (plusp (length trimmed))
                      (ignore-errors
                        (uiop:split-string trimmed :separator '(#\|))))))
    (when (and (consp fields) (>= (length fields) 4))
      (let* ((status (string-downcase (trim-whitespace (second fields))))
             (stage (and (>= (length fields) 5)
                         (let ((s (trim-whitespace (fifth fields))))
                           (and (plusp (length s)) (not (string= s "-")) s))))
             (elapsed-text (and (>= (length fields) 6)
                                (trim-whitespace (sixth fields))))
             (elapsed (and elapsed-text (plusp (length elapsed-text))
                           (not (string= elapsed-text "-"))
                           (ignore-errors (parse-integer elapsed-text)))))
        (when (or (string= status "ok") (string= status "fail"))
          (list :status status
                :stage stage
                :elapsed (and (integerp elapsed) (>= elapsed 0) elapsed)))))))

(defun self-iteration-shadow-verification-gate-advice (lines)
  "纯函数：聚合验证记录的最慢阶段与高频失败阶段，产出编辑放行建议。
返回 plist：:advice 取 :proceed / :narrow / :log_only，:reason 为中文依据，
:slowest-stage 与 :slowest-elapsed 为累计耗时最高阶段及其单次峰值耗时，
:top-failure-stage 与 :top-failure-count 为失败次数最多阶段与次数。
只读、不改入参，同输入连续两次结果一致。"
  (let ((fail-table (make-hash-table :test #'equal))
        (elapsed-table (make-hash-table :test #'equal))
        (max-elapsed 0)
        (fail-total 0))
    (dolist (line lines)
      (let ((rec (self-iteration-shadow-verification-parse-fields line)))
        (when rec
          (let ((stage (getf rec :stage))
                (elapsed (getf rec :elapsed))
                (status (getf rec :status)))
            (when stage
              (when (string= status "fail")
                (incf fail-total)
                (incf (gethash stage fail-table 0)))
              (when elapsed
                (incf (gethash stage elapsed-table 0) elapsed)
                (setf max-elapsed (max max-elapsed elapsed))))))))
    (let* ((slowest
             (let ((best nil))
               (maphash (lambda (stage total)
                          (when (or (null best)
                                    (> total (cdr best))
                                    (and (= total (cdr best))
                                         (string< stage (car best))))
                            (setf best (cons stage total))))
                        elapsed-table)
               best))
           (top-fail
             (let ((best nil))
               (maphash (lambda (stage n)
                          (when (or (null best)
                                    (> n (cdr best))
                                    (and (= n (cdr best))
                                         (string< stage (car best))))
                            (setf best (cons stage n))))
                        fail-table)
               best))
           (top-count (if top-fail (cdr top-fail) 0))
           (advice (cond ((and (>= top-count 2) (>= max-elapsed 1000)) :log_only)
                         ((or (plusp top-count) (>= max-elapsed 1000)) :narrow)
                         (t :proceed))))
      (list :advice advice
            :slowest-stage (if slowest (car slowest) nil)
            :slowest-elapsed max-elapsed
            :slowest-total (if slowest (cdr slowest) 0)
            :top-failure-stage (if top-fail (car top-fail) nil)
            :top-failure-count top-count
            :fail-count fail-total
            :reason (format nil "最慢阶段 ~A（单次峰值 ~Dms，累计 ~Dms）；失败最多阶段 ~A（~D 次）；失败总数 ~D"
                            (if slowest (car slowest) "无")
                            max-elapsed
                            (if slowest (cdr slowest) 0)
                            (if top-fail (car top-fail) "无")
                            top-count
                            fail-total)))))

(defun self-iteration-shadow-verification-gate-calibration (records)
  "纯函数：按门禁建议与实际验证结果统计误放行与误降级，输出调整建议。
RECORDS 每项为含 :advice 与 :status 的 plist；:advice 接受 :proceed/:narrow/:log_only
或同名字符串，:status 接受 ok 或 fail 字面串。返回 :false-release、:false-downgrade、
:correct-count、:total 与 :advice（:tighten/:loosen/:keep）。
只读、不改入参、不写任何文件，同输入连续两次结果一致。"
  (let ((false-release 0)
        (false-downgrade 0)
        (correct 0)
        (total 0))
    (dolist (rec records)
      (when (listp rec)
        (let* ((raw (getf rec :advice))
               (advice (cond
                         ((keywordp raw) raw)
                         ((stringp raw)
                          (let ((s (string-downcase (trim-whitespace raw))))
                            (cond ((member s '("log_only" "log-only" "downgrade" "降级")
                                           :test #'string=) :log_only)
                                  ((member s '("narrow" "缩范围") :test #'string=) :narrow)
                                  ((member s '("proceed" "release" "放行")
                                           :test #'string=) :proceed)
                                  (t nil))))
                         (t nil)))
               (status (let ((s (getf rec :status)))
                         (and (stringp s)
                              (string-downcase (trim-whitespace s))))))
          (when (and advice (member status '("ok" "fail") :test #'string=))
            (incf total)
            (cond ((and (eq advice :proceed) (string= status "fail"))
                   (incf false-release))
                  ((and (eq advice :log_only) (string= status "ok"))
                   (incf false-downgrade))
                  (t (incf correct)))))))
    (list :total total
          :false-release false-release
          :false-downgrade false-downgrade
          :correct-count correct
          :advice (cond ((> false-release false-downgrade) :tighten)
                        ((> false-downgrade false-release) :loosen)
                        (t :keep)))))

(defun self-iteration-shadow-verification-gate-threshold-proposal (calibration)
  "纯函数：把门禁自校正计数转为只读阈值提案草案，返回 plist：
:min-failures 建议最小失败次数，:max-elapsed 建议单次耗时阈值（毫秒），
:stance 为 :tighten/:loosen/:keep，:reason 为中文依据。
只读入参、不写文件、不改任何阈值变量，同输入连续两次结果一致。"
  (let* ((false-release (let ((v (getf calibration :false-release)))
                          (if (and (integerp v) (>= v 0)) v 0)))
         (false-downgrade (let ((v (getf calibration :false-downgrade)))
                            (if (and (integerp v) (>= v 0)) v 0)))
         (total (let ((v (getf calibration :total)))
                  (if (and (integerp v) (>= v 0)) v 0)))
         (stance (cond ((> false-release false-downgrade) :tighten)
                       ((> false-downgrade false-release) :loosen)
                       (t :keep)))
         (min-failures (case stance (:tighten 1) (:loosen 3) (t 2)))
         (max-elapsed (case stance (:tighten 800) (:loosen 1500) (t 1000))))
    (list :min-failures min-failures
          :max-elapsed max-elapsed
          :stance stance
          :reason (format nil "误放行 ~D / 误降级 ~D / 样本 ~D，建议最小失败次数 ~D、耗时阈值 ~Dms"
                          false-release false-downgrade total min-failures max-elapsed))))

(defun self-iteration-shadow-verification-gate-counterfactual-replay
    (lines current-min-failures current-max-elapsed
           proposed-min-failures proposed-max-elapsed)
  "纯函数：对同一批验证记录分别按当前阈值与提案阈值重算放行建议并比对。
返回 plist：:total 可判定记录数、:diff-count 差异条数、:first-diff-stage 首个差异阶段、
:avoidable-false-release 当前放行但实际失败且提案不再放行的条数、:fingerprint 稳定指纹。
阶段失败次数按整批记录聚合，只读入参、不写任何文件、不改任何阈值变量，
同输入连续两次结果一致。"
  (let ((fail-table (make-hash-table :test #'equal))
        (diff-count 0)
        (avoidable 0)
        (first-stage nil)
        (total 0))
    (dolist (line lines)
      (let ((rec (self-iteration-shadow-verification-parse-fields line)))
        (when rec
          (let ((stage (getf rec :stage))
                (status (getf rec :status)))
            (when (and stage (string= status "fail"))
              (incf (gethash stage fail-table 0)))))))
    (dolist (line lines)
      (let ((rec (self-iteration-shadow-verification-parse-fields line)))
        (when rec
          (let* ((stage (getf rec :stage))
                 (status (getf rec :status))
                 (elapsed (or (getf rec :elapsed) 0))
                 (fails (if stage (gethash stage fail-table 0) 0))
                 (current (cond ((and (>= fails current-min-failures)
                                      (>= elapsed current-max-elapsed)) :log_only)
                                ((or (plusp fails) (>= elapsed current-max-elapsed)) :narrow)
                                (t :proceed)))
                 (proposed (cond ((and (>= fails proposed-min-failures)
                                       (>= elapsed proposed-max-elapsed)) :log_only)
                                 ((or (plusp fails) (>= elapsed proposed-max-elapsed)) :narrow)
                                 (t :proceed))))
            (when (member status '("ok" "fail") :test #'string=)
              (incf total)
              (unless (eq current proposed)
                (incf diff-count)
                (unless first-stage (setf first-stage stage)))
              (when (and (eq current :proceed) (string= status "fail")
                         (not (eq proposed :proceed)))
                (incf avoidable)))))))
    (list :total total
          :diff-count diff-count
          :first-diff-stage first-stage
          :avoidable-false-release avoidable
          :fingerprint (sxhash (list total diff-count first-stage avoidable)))))

(defun self-iteration-shadow-verification-gate-flip-fixture
    (counterexample &key (label "threshold-flip-regression"))
  "纯函数：把阈值翻转最小反例固化为可离线执行的回归夹具表单。
counterexample 读取 :stage、:elapsed、:fails、:current-min-failures、
:current-max-elapsed、:proposed-min-failures、:proposed-max-elapsed。
返回 plist：:fixture-id 稳定指纹、:stage、:elapsed、:fails、阈值前后建议、
:assertions 断言数据与 :rollback 回滚说明。
只读入参、不写盘、不执行断言，同一入参连续两次结果一致。"
  (let* ((stage (getf counterexample :stage))
         (elapsed (let ((v (getf counterexample :elapsed)))
                    (if (and (integerp v) (>= v 0)) v 0)))
         (fails (let ((v (getf counterexample :fails)))
                  (if (and (integerp v) (>= v 0)) v 0)))
         (cur-min (or (getf counterexample :current-min-failures) 2))
         (cur-max (or (getf counterexample :current-max-elapsed) 1000))
         (pro-min (or (getf counterexample :proposed-min-failures) 1))
         (pro-max (or (getf counterexample :proposed-max-elapsed) 800))
         (cur-expect (if (and (>= fails cur-min) (>= elapsed cur-max))
                         :log_only
                         (if (or (plusp fails) (>= elapsed cur-max)) :narrow :proceed)))
         (pro-expect (if (and (>= fails pro-min) (>= elapsed pro-max))
                         :log_only
                         (if (or (plusp fails) (>= elapsed pro-max)) :narrow :proceed)))
         (flip (not (eq cur-expect pro-expect))))
    (list :fixture-id (sxhash (list label stage elapsed fails
                                    cur-min cur-max pro-min pro-max
                                    cur-expect pro-expect))
          :label label
          :stage stage
          :elapsed elapsed
          :fails fails
          :current-threshold (list cur-min cur-max)
          :proposed-threshold (list pro-min pro-max)
          :current-expect cur-expect
          :proposed-expect pro-expect
          :flip flip
          :assertions (list (list :field :stage :expect stage)
                            (list :field :elapsed :expect elapsed)
                            (list :field :current-expect :expect cur-expect)
                            (list :field :proposed-expect :expect pro-expect)
                            (list :field :flip :expect flip))
          :rollback "删除本函数与夹具登记入口即恢复仅输出最小反例文本")))

(defun self-iteration-shadow-verification-gate-flip-fixture-rerun
    (fixtures &key relaxed-min-failures relaxed-max-elapsed)
  "纯函数：离线复跑阈值翻转夹具表单，逐条断言阶段、耗时、阈值前后期望与翻转标记。
可选 :relaxed-min-failures/:relaxed-max-elapsed 覆盖当前阈值以模拟放宽，
不匹配的夹具标记失败并给出首个翻转字段名。不写盘、不执行真实门禁、
不修改入参，同一入参连续两次结果一致。"
  (let ((passed 0) (failed 0) (first-field nil) (results nil))
    (dolist (fx fixtures)
      (let* ((stage (getf fx :stage))
             (elapsed (or (getf fx :elapsed) 0))
             (fails (or (getf fx :fails) 0))
             (cur-threshold (getf fx :current-threshold))
             (pro-threshold (getf fx :proposed-threshold))
             (cur-min (if (and (integerp relaxed-min-failures)
                               (>= relaxed-min-failures 0))
                          relaxed-min-failures
                          (or (first cur-threshold) 2)))
             (cur-max (if (and (integerp relaxed-max-elapsed)
                               (>= relaxed-max-elapsed 0))
                          relaxed-max-elapsed
                          (or (second cur-threshold) 1000)))
             (pro-min (or (first pro-threshold) 1))
             (pro-max (or (second pro-threshold) 800))
             (cur (if (and (>= fails cur-min) (>= elapsed cur-max))
                      :log_only
                      (if (or (plusp fails) (>= elapsed cur-max)) :narrow :proceed)))
             (pro (if (and (>= fails pro-min) (>= elapsed pro-max))
                      :log_only
                      (if (or (plusp fails) (>= elapsed pro-max)) :narrow :proceed)))
             (actual (list :stage stage :elapsed elapsed
                           :current-expect cur :proposed-expect pro
                           :flip (not (eq cur pro))))
             (bad (loop for a in (getf fx :assertions)
                        for f = (getf a :field)
                        when (not (equal (getf actual f) (getf a :expect)))
                          return f)))
        (if bad
            (progn (incf failed)
                   (unless first-field (setf first-field bad)))
            (incf passed))
        (push (list :fixture-id (getf fx :fixture-id)
                    :ok (null bad) :first-flip-field bad)
              results)))
    (list :total (length fixtures) :passed passed :failed failed
          :first-flip-field first-field :results (nreverse results)
          :fingerprint (sxhash (list (length fixtures) passed failed first-field)))))

(defun self-iteration-shadow-verification-gate-adoption-preview
    (lines current-min-failures current-max-elapsed
           proposed-min-failures proposed-max-elapsed)
  "纯函数：给出采纳提案阈值前后的放行分布对比与误放行风险，仅供预演。
返回 plist：:current-proceed/:proposed-proceed、:current-narrow/:proposed-narrow、
:current-log-only/:proposed-log-only、:risk-proceed-fail 当前放行但提案降级且实际失败的条数、
:fingerprint 稳定指纹。只读入参，不改任何阈值变量、不写文件，同输入连续两次结果一致。"
  (let ((fail-table (make-hash-table :test #'equal))
        (cur (list 0 0 0))
        (pro (list 0 0 0))
        (risk 0))
    (dolist (line lines)
      (let ((rec (self-iteration-shadow-verification-parse-fields line)))
        (when (and rec (getf rec :stage) (string= (getf rec :status) "fail"))
          (incf (gethash (getf rec :stage) fail-table 0)))))
    (dolist (line lines)
      (let ((rec (self-iteration-shadow-verification-parse-fields line)))
        (when rec
          (let* ((stage (getf rec :stage))
                 (status (getf rec :status))
                 (elapsed (or (getf rec :elapsed) 0))
                 (fails (if stage (gethash stage fail-table 0) 0))
                 (current (cond ((and (>= fails current-min-failures)
                                      (>= elapsed current-max-elapsed)) :log_only)
                                ((or (plusp fails) (>= elapsed current-max-elapsed)) :narrow)
                                (t :proceed)))
                 (proposed (cond ((and (>= fails proposed-min-failures)
                                       (>= elapsed proposed-max-elapsed)) :log_only)
                                 ((or (plusp fails) (>= elapsed proposed-max-elapsed)) :narrow)
                                 (t :proceed))))
            (when (member status '("ok" "fail") :test #'string=)
              (incf (nth (case current (:proceed 0) (:narrow 1) (t 2)) cur))
              (incf (nth (case proposed (:proceed 0) (:narrow 1) (t 2)) pro))
              (when (and (eq current :proceed) (string= status "fail")
                         (not (eq proposed :proceed)))
                (incf risk)))))))
    (list :current-proceed (nth 0 cur)
          :current-narrow (nth 1 cur)
          :current-log-only (nth 2 cur)
          :proposed-proceed (nth 0 pro)
          :proposed-narrow (nth 1 pro)
          :proposed-log-only (nth 2 pro)
          :risk-proceed-fail risk
          :fingerprint (sxhash (list cur pro risk)))))

(defun self-iteration-shadow-verification-gate-synthetic-fixture ()
  "纯函数：离线生成覆盖放行、缩范围、降级三档及阈值边界的验证记录行，
驱动反事实回放与采纳预演并断言各档计数、翻转次数与指纹稳定。
只返回 plist，不写盘、不改任何阈值变量与验证记录文件，同输入连续两次结果一致。"
  (let* ((current-min-failures 2)
         (current-max-elapsed 1000)
         (proposed-min-failures 1)
         (proposed-max-elapsed 800)
         (lines (list "2026-11-14T00:00:00|ok|-|docs pass|docs|100"
                      "2026-11-14T00:00:01|ok|-|lint pass|lint|900"
                      "2026-11-14T00:00:02|ok|-|smoke pass|smoke|100"
                      "2026-11-14T00:00:03|fail|-|smoke fail|smoke|850"
                      "2026-11-14T00:00:04|fail|-|compile fail|compile|1200"
                      "2026-11-14T00:00:05|fail|-|compile fail|compile|1200"))
         (classify
           (lambda (min-failures max-elapsed)
             (let ((fail-table (make-hash-table :test #'equal))
                   (proceed 0) (narrow 0) (log-only 0))
               (dolist (line lines)
                 (let ((rec (self-iteration-shadow-verification-parse-fields line)))
                   (when rec
                     (let ((stage (getf rec :stage)))
                       (when (and stage (stringp stage)
                                  (string= (getf rec :status) "fail"))
                         (incf (gethash stage fail-table 0)))))))
               (dolist (line lines)
                 (let ((rec (self-iteration-shadow-verification-parse-fields line)))
                   (when rec
                     (let* ((stage (getf rec :stage))
                            (elapsed (or (getf rec :elapsed) 0))
                            (fails (if stage (gethash stage fail-table 0) 0)))
                       (when (member (getf rec :status) '("ok" "fail") :test #'string=)
                         (cond ((and (>= fails min-failures) (>= elapsed max-elapsed))
                                (incf log-only))
                               ((or (plusp fails) (>= elapsed max-elapsed))
                                (incf narrow))
                               (t (incf proceed))))))))
               (list :proceed proceed :narrow narrow :log-only log-only))))
         (current (funcall classify current-min-failures current-max-elapsed))
         (proposed (funcall classify proposed-min-failures proposed-max-elapsed))
         (replay-a (self-iteration-shadow-verification-gate-counterfactual-replay
                    lines current-min-failures current-max-elapsed
                    proposed-min-failures proposed-max-elapsed))
         (replay-b (self-iteration-shadow-verification-gate-counterfactual-replay
                    lines current-min-failures current-max-elapsed
                    proposed-min-failures proposed-max-elapsed))
         (preview-a (self-iteration-shadow-verification-gate-adoption-preview
                     lines current-min-failures current-max-elapsed
                     proposed-min-failures proposed-max-elapsed))
         (preview-b (self-iteration-shadow-verification-gate-adoption-preview
                     lines current-min-failures current-max-elapsed
                     proposed-min-failures proposed-max-elapsed)))
    (list :ok (and (plusp (getf current :proceed))
                   (plusp (getf current :narrow))
                   (plusp (getf current :log-only))
                   (plusp (getf proposed :proceed))
                   (plusp (getf proposed :narrow))
                   (plusp (getf proposed :log-only))
                   (eql (getf replay-a :diff-count) 2)
                   (string= (or (getf replay-a :first-diff-stage) "") "lint")
                   (eql (getf replay-a :fingerprint) (getf replay-b :fingerprint))
                   (eql (getf preview-a :fingerprint) (getf preview-b :fingerprint)))
          :lines lines
          :current current
          :proposed proposed
          :diff-count (getf replay-a :diff-count)
          :first-diff-stage (getf replay-a :first-diff-stage)
          :fingerprint (getf replay-a :fingerprint))))

(defun self-iteration-shadow-verification-gate-calibration-from-lines (lines)
  "纯函数：把验证记录行按固定放行口径推导建议并配对实际状态，返回与
self-iteration-shadow-verification-gate-calibration 相同的 plist。
口径：状态为 fail 且耗时不低于 1000ms 视为应降级，其余视为应放行。"
  (let ((records nil))
    (dolist (line lines)
      (let ((rec (self-iteration-shadow-verification-parse-fields line)))
        (when rec
          (let ((status (getf rec :status))
                (elapsed (getf rec :elapsed)))
            (push (list :advice (if (and (string= status "fail")
                                         (integerp elapsed)
                                         (>= elapsed 1000))
                                    :log_only
                                    :proceed)
                        :status status)
                  records)))))
    (self-iteration-shadow-verification-gate-calibration (nreverse records))))

(defun self-iteration-shadow-verification-record-lines ()
  "只读：读取验证记录文件并返回结构完整的行（按写入顺序）。
文件不存在时返回 nil，不修改文件、不写任何缓存。"
  (let ((path (self-iteration-shadow-verification-record-path)))
    (when (probe-file path)
      (let ((raw nil))
        (with-open-file (s path :external-format :utf-8)
          (loop for line = (read-line s nil nil)
                while line
                do (push line raw)
                when (> (length raw)
                        *self-iteration-shadow-verification-max-lines*)
                  do (setf raw (nbutlast raw))))
        (remove-if-not #'self-iteration-shadow-verification-line-p
                       (nreverse raw))))))

(defun self-iteration-shadow-regression-fixture-make (label input expected &key rollback)
  "纯函数：把一条自省结论固化为（输入样例、期望字段、指纹）回归夹具。
EXPECTED 为字段到期望值的偶数长度 plist，否则按空期望处理。
返回 :fixture-id、:label、:input、:expected、:rollback。
只读入参、不写盘，同一入参连续两次结果一致。"
  (let ((safe (if (and (listp expected) (evenp (length expected))) expected nil)))
    (list :fixture-id (sxhash (list label input safe))
          :label (or label "unnamed")
          :input input
          :expected safe
          :rollback (or rollback
                        "删除夹具写入与复跑函数并移出事实注入行即恢复无夹具复跑"))))

(defun self-iteration-shadow-regression-fixture-rerun (fixtures &key (evaluator #'identity))
  "纯函数：只读复跑回归夹具，默认以 identity 求值并用 EXPECTED 逐字段比对。
FIXTURES 中非 cons 项跳过；EVALUATOR 出错或返回非 plist 时按空结果比对。
返回 :total、:passed、:failed、:regressions（含 :fixture-id、:label、
:first-diff-field、:expected、:actual、:rollback）、:first-diff-field 与
:fingerprint 稳定指纹。不写盘、不改入参，连续两次结果一致。"
  (let ((total 0) (passed 0) (failed 0) (regressions nil) (first-field nil))
    (dolist (fx fixtures)
      (when (consp fx)
        (incf total)
        (let* ((raw (ignore-errors (funcall evaluator (getf fx :input))))
               (actual (if (listp raw) raw nil))
               (expected (let ((e (getf fx :expected)))
                           (if (and (listp e) (evenp (length e))) e nil)))
               (bad (loop for (field value) on expected by #'cddr
                          when (not (equal (getf actual field) value))
                            return field)))
          (if bad
              (progn
                (incf failed)
                (unless first-field (setf first-field bad))
                (push (list :fixture-id (getf fx :fixture-id)
                            :label (getf fx :label)
                            :first-diff-field bad
                            :expected (getf expected bad)
                            :actual (getf actual bad)
                            :rollback (getf fx :rollback))
                      regressions))
              (incf passed)))))
    (let ((ordered (nreverse regressions)))
      (list :total total :passed passed :failed failed
            :regressions ordered
            :first-diff-field first-field
            :fingerprint (sxhash (list total passed failed first-field
                                        (mapcar (lambda (r) (getf r :fixture-id))
                                                ordered)))))))

(defun self-iteration-shadow-regression-fixture-library-self-check ()
  "纯函数自检：三条恒等夹具中篡改一条期望字段，断言只报一条回归且两次指纹一致。"
  (let* ((fixtures (list
                    (self-iteration-shadow-regression-fixture-make
                     "identity-a" (list :x 1) (list :x 1))
                    (self-iteration-shadow-regression-fixture-make
                     "identity-b" (list :x 2) (list :x 2))
                    (self-iteration-shadow-regression-fixture-make
                     "identity-c" (list :x 3) (list :x 3))))
         (tampered (list (first fixtures)
                         (second fixtures)
                         (let ((fx (third fixtures)))
                           (list :fixture-id (getf fx :fixture-id)
                                 :label (getf fx :label)
                                 :input (getf fx :input)
                                 :expected (list :x 999)
                                 :rollback (getf fx :rollback)))))
         (run-a (self-iteration-shadow-regression-fixture-rerun tampered))
         (run-b (self-iteration-shadow-regression-fixture-rerun tampered)))
    (and (= (getf run-a :total) 3)
         (= (getf run-a :passed) 2)
         (= (getf run-a :failed) 1)
         (eq (getf run-a :first-diff-field) :x)
         (eql (getf run-a :fingerprint) (getf run-b :fingerprint)))))

(defun self-iteration-shadow-avoidance-rules-to-fixtures (report &key (limit 8))
  "纯函数：把避坑规则报告中的每条规则转为自包含回归夹具（只读）。
规则需含 :scope；夹具输入含 :scope、:stages、:count、:fingerprints，
期望为同名字段副本，交由 regression-fixture-rerun 以 identity 离线复跑。
LIMIT 为正整数时最多转换该条数。不写盘、不改入参，连续两次指纹一致。"
  (let* ((cap (if (and (integerp limit) (plusp limit))
                  limit
                  most-positive-fixnum))
         (rules (and (listp report) (getf report :rules)))
         (fixtures nil))
    (dolist (rule (if (listp rules) rules nil))
      (when (and (< (length fixtures) cap)
                 (listp rule)
                 (getf rule :scope))
        (let* ((scope (getf rule :scope))
               (input (list :scope scope
                            :stages (copy-list (getf rule :stages))
                            :count (getf rule :count)
                            :fingerprints (copy-list (getf rule :fingerprints)))))
          (push (self-iteration-shadow-regression-fixture-make
                 (format nil "avoidance-rule-~A" scope)
                 input
                 (copy-list input))
                fixtures))))
    (let ((ordered (nreverse fixtures)))
      (list :fixtures ordered
            :total (length ordered)
            :fingerprint (sxhash (mapcar (lambda (fx) (getf fx :fixture-id))
                                         ordered))))))

(defun self-iteration-shadow-avoidance-rule-fixture-bridge-self-check ()
  "纯函数自检：同文件不同阶段两张失败卡提炼出一条规则，批量转夹具后仅一条且复跑 passed=1。"
  (let* ((lines (list "t1|FP-A|lisp/a.lisp|compile|阶段一失败"
                      "t2|FP-B|lisp/a.lisp|verify|阶段二失败"))
         (report (self-iteration-shadow-avoidance-rules lines))
         (batch-a (self-iteration-shadow-avoidance-rules-to-fixtures report))
         (batch-b (self-iteration-shadow-avoidance-rules-to-fixtures report))
         (run (self-iteration-shadow-regression-fixture-rerun
               (getf batch-a :fixtures))))
    (and (= (getf report :total) 1)
         (= (getf batch-a :total) 1)
         (= (getf run :total) 1)
         (= (getf run :passed) 1)
         (= (getf run :failed) 0)
         (eql (getf batch-a :fingerprint) (getf batch-b :fingerprint))
         (self-iteration-shadow-review-candidate-self-check)
         t)))

(defun self-iteration-shadow-regression-fixture-store-path ()
  "只读：回归夹具持久化文件路径，固定落在自省专属记忆目录。"
  (resolve-path ".myagent/self-iteration-memory/regression-fixtures.sexp"))

(defun self-iteration-shadow-review-candidate-from-alert (diff &optional alert)
  "纯函数：把避坑夹具快照差异门禁的告警聚合为下一轮优先复核候选（只读）。
DIFF 读取 :added-count 与 :added；ALERT 读取 :alert-p、:scope 与 :message。
新增数大于零且首个新增 id 存在时返回单条候选 plist，否则返回 nil。
不写盘、不改入参，连续两次指纹一致。"
  (let* ((safe (and (listp diff) diff))
         (count (and safe (getf safe :added-count)))
         (added (and safe (getf safe :added)))
         (first-id (and (listp added) (first added)))
         (safe-alert (and (listp alert) alert))
         (scope (and safe-alert (getf safe-alert :scope)))
         (reason (and safe-alert (getf safe-alert :message))))
    (when (and (integerp count)
               (plusp count)
               first-id
               (or (null safe-alert) (getf safe-alert :alert-p)))
      (list :candidate-id (format nil "review-~A" first-id)
            :fixture-id first-id
            :scope (or scope first-id)
            :reason (or reason "新增避坑夹具")
            :added-count count
            :fingerprint (sxhash (list first-id scope reason count))))))

(defun self-iteration-shadow-review-candidate-self-check ()
  "纯函数自检：新增两条与新增零条两组输入，前者输出一条候选且含首个新增 id，后者无候选。"
  (let* ((alert (list :alert-p t :scope "lisp/a.lisp" :message "新增避坑夹具 2 条"))
         (two (list :added-count 2 :added (list "fx-a" "fx-b") :alert alert))
         (zero (list :added-count 0 :added nil :alert alert))
         (candidate-a (self-iteration-shadow-review-candidate-from-alert two alert))
         (candidate-b (self-iteration-shadow-review-candidate-from-alert two alert))
         (candidate-c (self-iteration-shadow-review-candidate-from-alert zero alert)))
    (and candidate-a
         (equal (getf candidate-a :fixture-id) "fx-a")
         (equal (getf candidate-a :scope) "lisp/a.lisp")
         (getf candidate-a :reason)
         (eql (getf candidate-a :fingerprint) (getf candidate-b :fingerprint))
         (null candidate-c))))

(defun self-iteration-shadow-regression-fixture-normalize (fixtures &key (limit 32))
  "纯函数：过滤非 cons 夹具、按 :fixture-id 去重并截断到 LIMIT 条。
保持首次出现顺序，不写盘、不改入参，连续两次结果 equal。"
  (let ((seen nil) (out nil) (cap (if (and (integerp limit) (plusp limit)) limit 32)))
    (dolist (fx fixtures)
      (when (and (consp fx) (getf fx :fixture-id) (< (length out) cap))
        (let ((id (getf fx :fixture-id)))
          (unless (member id seen :test #'equal)
            (push id seen)
            (push fx out)))))
    (nreverse out)))

(defun self-iteration-shadow-regression-fixture-snapshot-path ()
  "只读：上一版夹具快照路径，固定落在自省专属记忆目录。"
  (resolve-path ".myagent/self-iteration-memory/regression-fixtures-prev.sexp"))

(defun self-iteration-shadow-regression-fixture-snapshot-id (fixtures)
  "纯函数：按归一化内容计算快照标识，空夹具返回 nil，同一内容两次一致。"
  (let ((safe (self-iteration-shadow-regression-fixture-normalize fixtures)))
    (and safe (format nil "~16,'0X" (sxhash safe)))))

(defun self-iteration-shadow-regression-fixture-snapshot-diff
    (current previous &key (limit 32))
  "纯函数：比较当前与上一版归一化夹具，输出新增、消失、首个差异夹具 id 与稳定指纹；不写盘、不改入参，连续两次结果一致。"
  (let* ((cur (self-iteration-shadow-regression-fixture-normalize current :limit limit))
         (prev (self-iteration-shadow-regression-fixture-normalize previous :limit limit))
         (cur-ids (mapcar (lambda (fx) (getf fx :fixture-id)) cur))
         (prev-ids (mapcar (lambda (fx) (getf fx :fixture-id)) prev))
         (added (remove-if (lambda (id) (member id prev-ids :test #'equal)) cur-ids))
         (removed (remove-if (lambda (id) (member id cur-ids :test #'equal)) prev-ids))
         (first-diff (or (first added) (first removed))))
    (list :added added
          :removed removed
          :added-count (length added)
          :removed-count (length removed)
          :first-diff-id first-diff
          :current-snapshot-id (self-iteration-shadow-regression-fixture-snapshot-id cur)
          :previous-snapshot-id (self-iteration-shadow-regression-fixture-snapshot-id prev)
          :fingerprint (sxhash (list (length added) (length removed)
                                     first-diff cur-ids prev-ids)))))

(defun self-iteration-shadow-avoidance-rule-fixture-snapshot-gate
    (report &key previous (limit 8))
  "只读：把避坑规则报告批量转夹具后与上一版快照做差异门禁；PREVIOUS 缺省时只读加载自省专属快照，不写快照文件、不改入参。"
  (let* ((batch (self-iteration-shadow-avoidance-rules-to-fixtures report :limit limit))
         (prev (or previous
                   (self-iteration-shadow-regression-fixture-snapshot-read)))
         (diff (self-iteration-shadow-regression-fixture-snapshot-diff
                (getf batch :fixtures) prev :limit limit)))
    (append diff
            (list :batch-total (getf batch :total)
                  :batch-fingerprint (getf batch :fingerprint)
                  :previous-available (and prev t)
                  :alert (self-iteration-shadow-avoidance-rule-fixture-added-alert diff)
                  :rollback "删除差异门禁纯函数与查询入口即恢复仅人工比对快照"))))

(defun self-iteration-shadow-avoidance-rule-fixture-added-alert (gate)
  "纯函数：把差异门禁的新增夹具 id 聚合为只读告警字段；新增为零时静默返回 nil 消息与 nil alert-p，不改入参，连续两次指纹一致。"
  (let* ((added (and (consp gate) (getf gate :added)))
         (count (if (listp added) (length added) 0))
         (first-id (first added)))
    (list :alert-p (and (> count 0) t)
          :added-count count
          :first-added-id first-id
          :message (and (> count 0)
                        (format nil "新增避坑夹具 ~D 条，首个 ~A" count first-id))
          :fingerprint (sxhash (list count first-id)))))

(defun self-iteration-shadow-avoidance-rule-fixture-snapshot-gate-self-check ()
  "纯函数自检：规则集 A 与 A 加一条后，门禁仅报新增 1、消失 0 且首个差异为新增夹具 id。"
  (let* ((rule-a (list :scope "a" :stages (list "compile")
                       :count 1 :fingerprints (list "FP-A")))
         (rule-b (list :scope "b" :stages (list "verify")
                       :count 1 :fingerprints (list "FP-B")))
         (report-a (list :rules (list rule-a)))
         (report-b (list :rules (list rule-a rule-b)))
         (batch-a (self-iteration-shadow-avoidance-rules-to-fixtures report-a))
         (expected-b (self-iteration-shadow-regression-fixture-make
                      "avoidance-rule-b"
                      (list :scope "b" :stages (list "verify")
                            :count 1 :fingerprints (list "FP-B"))
                      (list :scope "b" :stages (list "verify")
                            :count 1 :fingerprints (list "FP-B"))))
         (g1 (self-iteration-shadow-avoidance-rule-fixture-snapshot-gate
              report-b :previous (getf batch-a :fixtures)))
         (g2 (self-iteration-shadow-avoidance-rule-fixture-snapshot-gate
              report-b :previous (getf batch-a :fixtures)))
         (g3 (self-iteration-shadow-avoidance-rule-fixture-snapshot-gate
              report-a :previous (getf batch-a :fixtures))))
    (and (= (getf g1 :added-count) 1)
         (= (getf g1 :removed-count) 0)
         (eql (getf g1 :first-diff-id) (getf expected-b :fixture-id))
         (eql (getf g1 :fingerprint) (getf g2 :fingerprint))
         (getf (getf g1 :alert) :alert-p)
         (eql (getf (getf g1 :alert) :first-added-id)
              (getf expected-b :fixture-id))
         (null (getf (getf g3 :alert) :alert-p))
         (null (getf (getf g3 :alert) :message))
         (equal (getf g1 :alert) (getf g2 :alert)))))

(defun self-iteration-shadow-regression-fixture-snapshot-write (fixtures)
  "只读边界写入：把当前夹具按内容指纹写入上一版快照并返回标识与哈希。
写入失败返回 nil，只写自省专属目录。"
  (let* ((safe (self-iteration-shadow-regression-fixture-normalize fixtures))
         (path (self-iteration-shadow-regression-fixture-snapshot-path)))
    (when (and safe
               (ignore-errors
                 (ensure-directories-exist path)
                 (with-open-file (s path :direction :output :if-exists :supersede
                                         :external-format :utf-8)
                   (with-standard-io-syntax
                     (let ((*print-readably* t) (*print-pretty* nil))
                       (prin1 safe s))))
                 t))
      (list :snapshot-id (self-iteration-shadow-regression-fixture-snapshot-id safe)
            :fingerprint (sxhash safe)
            :path (namestring path)))))

(defun self-iteration-shadow-regression-fixture-snapshot-read ()
  "只读：读取上一版快照，文件缺失或解析失败时返回 nil，不写盘。"
  (let ((path (self-iteration-shadow-regression-fixture-snapshot-path)))
    (when (probe-file path)
      (ignore-errors
        (with-open-file (s path :external-format :utf-8)
          (with-standard-io-syntax
            (let ((*read-eval* nil))
              (self-iteration-shadow-regression-fixture-normalize (read s nil nil)))))))))

(defun self-iteration-shadow-regression-fixture-snapshot-restore-preview
    (latest previous &key expected-hash)
  "纯函数：模拟用上一版快照复原当前夹具，返回快照标识与复原前后哈希。
给定 EXPECTED-HASH 时校验复原后哈希是否一致。"
  (let* ((lv (self-iteration-shadow-regression-fixture-normalize latest))
         (pv (self-iteration-shadow-regression-fixture-normalize previous))
         (after (and pv (sxhash pv))))
    (list :snapshot-id (self-iteration-shadow-regression-fixture-snapshot-id pv)
          :before-hash (and lv (sxhash lv))
          :after-hash after
          :consistent (and pv (if expected-hash (eql after expected-hash) t))
          :restored (length pv))))

(defun self-iteration-shadow-regression-fixture-snapshot-report (current)
  "只读：读取上一版快照并对当前夹具做模拟复原预览。"
  (let ((previous (self-iteration-shadow-regression-fixture-snapshot-read)))
    (list :available (and previous t)
          :restore-preview
          (self-iteration-shadow-regression-fixture-snapshot-restore-preview
           current previous))))

(defun self-iteration-shadow-regression-fixture-rollback-draft-with-snapshot (run)
  "只读：在回滚草案基础上附加上一版快照标识与模拟复原前后哈希。"
  (let* ((draft (self-iteration-shadow-regression-fixture-rollback-draft run))
         (snapshot (self-iteration-shadow-regression-fixture-snapshot-report
                    (self-iteration-shadow-regression-fixture-store-read))))
    (append draft (list :snapshot snapshot))))

(defun self-iteration-shadow-regression-fixture-snapshot-self-check ()
  "纯函数自检：两版夹具模拟复原后快照标识稳定，期望哈希匹配且错误哈希被拒。"
  (let* ((v1 (list (self-iteration-shadow-regression-fixture-make
                    "snap-1" (list :x 1) (list :x 1))))
         (v2 (list (self-iteration-shadow-regression-fixture-make
                    "snap-1" (list :x 1) (list :x 2))))
         (p1 (self-iteration-shadow-regression-fixture-snapshot-restore-preview
              v2 v1 :expected-hash (sxhash v1)))
         (p2 (self-iteration-shadow-regression-fixture-snapshot-restore-preview
              v2 v1 :expected-hash 0)))
    (and (equal (self-iteration-shadow-regression-fixture-snapshot-id v1)
                (self-iteration-shadow-regression-fixture-snapshot-id v1))
         (eql (getf p1 :after-hash) (sxhash v1))
         (getf p1 :consistent)
         (not (getf p2 :consistent)))))

(defun self-iteration-shadow-regression-fixture-store-write (fixtures)
  "只读边界写入：把归一化夹具写入自省专属目录并返回条数与内容指纹。
写入失败返回 nil，不抛错、不触碰主进程记忆目录。"
  (let* ((safe (self-iteration-shadow-regression-fixture-normalize fixtures))
         (path (self-iteration-shadow-regression-fixture-store-path))
         (previous (self-iteration-shadow-regression-fixture-store-read)))
    (when previous
      (self-iteration-shadow-regression-fixture-snapshot-write previous))
    (when (ignore-errors
            (ensure-directories-exist path)
            (with-open-file (s path :direction :output :if-exists :supersede
                                    :external-format :utf-8)
              (with-standard-io-syntax
                (let ((*print-readably* t) (*print-pretty* nil))
                  (prin1 safe s))))
            t)
      (list :count (length safe)
            :fingerprint (sxhash safe)
            :path (namestring path)))))

(defun self-iteration-shadow-regression-fixture-store-read ()
  "只读：读取持久化夹具，文件缺失或解析失败时返回 nil，不写盘。"
  (let ((path (self-iteration-shadow-regression-fixture-store-path)))
    (when (probe-file path)
      (ignore-errors
        (with-open-file (s path :external-format :utf-8)
          (with-standard-io-syntax
            (let ((*read-eval* nil))
              (self-iteration-shadow-regression-fixture-normalize (read s nil nil)))))))))

(defun self-iteration-shadow-regression-fixture-rollback-draft (run)
  "纯函数：把复跑结果压缩为受影响夹具、建议回滚命令与稳定指纹。
RUN 为 self-iteration-shadow-regression-fixture-rerun 的返回值。
无回归时 :breached 为 nil、:affected 为空、:fingerprint 为 nil。
只读入参、不写盘，同一入参连续两次结果 equal。"
  (let* ((regressions (and (consp run) (getf run :regressions)))
         (affected (remove nil
                           (mapcar (lambda (r)
                                     (when (consp r)
                                       (list :fixture-id (getf r :fixture-id)
                                             :label (getf r :label)
                                             :first-diff-field (getf r :first-diff-field)
                                             :expected (getf r :expected)
                                             :actual (getf r :actual))))
                                   regressions)))
         (commands (remove-duplicates
                    (remove nil
                            (mapcar (lambda (r) (and (consp r) (getf r :rollback)))
                                    regressions))
                    :test #'equal))
         (field (and (consp run) (getf run :first-diff-field)))
         (fp (and affected (sxhash (list field affected commands)))))
    (list :breached (and affected t)
          :affected affected
          :first-diff-field field
          :rollback-commands commands
          :fingerprint fp)))

(defun self-iteration-shadow-regression-fixture-rollback-draft-self-check ()
  "纯函数自检：篡改一条夹具后期望字段与回滚命令可读，两次指纹一致。"
  (let* ((a (self-iteration-shadow-regression-fixture-make "d-a" (list :x 1) (list :x 1)))
         (b (self-iteration-shadow-regression-fixture-make
             "d-b" (list :x 2) (list :x 999)
             :rollback "恢复 d-b 的期望字段即还原"))
         (run (self-iteration-shadow-regression-fixture-rerun (list a b)))
         (draft-a (self-iteration-shadow-regression-fixture-rollback-draft run))
         (draft-b (self-iteration-shadow-regression-fixture-rollback-draft run)))
    (and (getf draft-a :breached)
         (= (length (getf draft-a :affected)) 1)
         (eq (getf draft-a :first-diff-field) :x)
         (equal (getf draft-a :rollback-commands) (list "恢复 d-b 的期望字段即还原"))
         (eql (getf draft-a :fingerprint) (getf draft-b :fingerprint)))))

(defun self-iteration-shadow-regression-fixture-store-summary (&key (evaluator #'identity))
  "只读：读取并复跑持久化夹具，返回通过数、回归数、首个差异字段、回滚草案与事实行文本。
不写盘、不改入参；无夹具时通过数与回归数均为 0。"
  (let* ((run (self-iteration-shadow-regression-fixture-rerun
               (self-iteration-shadow-regression-fixture-store-read)
               :evaluator evaluator))
         (passed (getf run :passed))
         (failed (getf run :failed))
         (field (getf run :first-diff-field))
         (draft (self-iteration-shadow-regression-fixture-rollback-draft-with-snapshot run)))
    (list :total (getf run :total) :passed passed :failed failed
          :first-diff-field field
          :fingerprint (getf run :fingerprint)
          :rollback-draft draft
          :summary-line (format nil "夹具复跑: ~D 通过/~D 回归（首个差异字段 ~A；回滚草案 ~A）"
                                passed failed (or field "无")
                                (if (getf draft :breached)
                                    (format nil "受影响 ~D 条，回滚命令 ~A，指纹 ~D"
                                            (length (getf draft :affected))
                                            (or (first (getf draft :rollback-commands)) "无")
                                            (getf draft :fingerprint))
                                    "无")))))

(defun self-iteration-shadow-roadmap-acceptance-probe-plan (entry-line)
  "纯函数：从路线图单行条目解析验收句式，生成只读探针骨架 plist。
返回 :input-sample、:assertion-fields、:gap-flags、:rollback-present-p 与稳定指纹。
不写盘、不改入参，同输入连续两次结果一致。"
  (let* ((line (if (stringp entry-line) entry-line ""))
         (accept-pos (search "验收：" line))
         (accept (if accept-pos (subseq line (+ accept-pos 3)) ""))
         (rollback-p (and (search "回滚：" line) t))
         (fingerprint-p (and (search "指纹一致" line) t))
         (construct-p (and (search "构造" line) t))
         (bytes-p (and (search "字节不变" line) t))
         (gaps (append (unless rollback-p (list :missing-rollback))
                       (unless fingerprint-p (list :missing-fingerprint))
                       (unless construct-p (list :missing-construct)))))
    (list :input-sample (if construct-p accept "待人工补构造样例")
          :assertion-fields (append (when fingerprint-p (list :stable-p))
                                    (when bytes-p (list :bytes-unchanged-p)))
          :gap-flags gaps
          :rollback-present-p rollback-p
          :fingerprint (sxhash (list line rollback-p fingerprint-p construct-p bytes-p)))))

(defun self-iteration-shadow-roadmap-probe-generator-self-check ()
  "纯函数自检：两条含验收文本条目生成两份骨架，缺回滚条目标缺口，两次指纹一致。"
  (let* ((a "- [进行中][P1] 样例甲 | 验收：构造输入后输出两条且连续两次指纹一致；回滚：删除函数即恢复")
         (b "- [进行中][P1] 样例乙 | 验收：构造输入后输出一条且连续两次指纹一致")
         (r1 (mapcar #'self-iteration-shadow-roadmap-acceptance-probe-plan (list a b)))
         (r2 (mapcar #'self-iteration-shadow-roadmap-acceptance-probe-plan (list a b))))
    (and (= (length r1) 2)
         (getf (first r1) :rollback-present-p)
         (not (getf (second r1) :rollback-present-p))
         (member :missing-rollback (getf (second r1) :gap-flags))
         (getf (first r1) :assertion-fields)
         (every (lambda (x y) (eql (getf x :fingerprint) (getf y :fingerprint))) r1 r2)
         (let ((s1 (self-iteration-shadow-roadmap-acceptance-probe-shadow-run (list a b)))
               (s2 (self-iteration-shadow-roadmap-acceptance-probe-shadow-run (list a b))))
           (and (= (getf s1 :pass-count) 1)
                (= (getf s1 :fail-count) 1)
                (member :missing-rollback
                        (getf (first (getf s1 :failures)) :gap-flags))
                (getf s1 :rollback-drafts)
                (eql (getf s1 :fingerprint) (getf s2 :fingerprint)))))))

(defun self-iteration-shadow-roadmap-acceptance-probe-shadow-run (entry-lines)
  "纯函数：在影子中逐条试跑路线图验收探针骨架，返回通过/缺口清单、回滚草案与稳定指纹。
不写盘、不改入参；输入非列表时按空清单处理，连续两次调用结果一致。"
  (let* ((lines (if (listp entry-lines) entry-lines nil))
         (results
           (loop for line in lines
                 for plan = (self-iteration-shadow-roadmap-acceptance-probe-plan line)
                 for runnable = (self-iteration-shadow-probe-skeleton-runnable-p plan)
                 collect (list :verdict (if runnable :pass :fail)
                               :gap-flags (getf plan :gap-flags)
                               :rollback-draft
                               (unless runnable
                                 (format nil "撤销探针 ~A 的临时插入即回滚"
                                         (getf plan :fingerprint))))))
         (failed (remove-if (lambda (r) (eq (getf r :verdict) :pass)) results))
         (fp (sxhash (mapcar (lambda (r)
                               (list (getf r :verdict) (getf r :gap-flags)))
                             results))))
    (list :total (length results)
          :pass-count (- (length results) (length failed))
          :fail-count (length failed)
          :failures failed
          :rollback-drafts (remove nil (mapcar (lambda (r) (getf r :rollback-draft)) failed))
          :fingerprint fp)))

(defun self-iteration-shadow-probe-skeleton-runnable-p (skeleton)
  "纯函数：骨架可通过判定——至少一个断言字段且无缺口标记。不写盘、不改入参。"
  (and (getf skeleton :assertion-fields)
       (null (getf skeleton :gap-flags))
       t))

(defun self-iteration-shadow-probe-skeleton-dependency-order (skeletons)
  "纯函数：按 :depends-on 稳定拓扑排序；缺失依赖或成环时保留原相对顺序。
不写盘、不改入参，同输入连续两次结果一致。"
  (let ((pending (copy-list skeletons))
        (done-ids nil)
        (ordered nil)
        (progress t))
    (loop while (and pending progress)
          do (setf progress nil)
             (let ((next nil))
               (dolist (s pending)
                 (let ((deps (getf s :depends-on)))
                   (when (or (null deps)
                             (every (lambda (d)
                                      (member d done-ids :test #'equal))
                                    deps))
                     (setf next s)
                     (return))))
               (when next
                 (setf pending (remove next pending :count 1 :test #'eq))
                 (push (getf next :id) done-ids)
                 (push next ordered)
                 (setf progress t))))
    (append (nreverse ordered) pending)))

(defun self-iteration-shadow-probe-batch-dry-run (skeletons)
  "纯函数：把多份探针骨架按依赖顺序排成只读试跑队列并逐份判定通过。
返回 :order、:passed-count、:failed-count、:first-failure-id、:results 与稳定指纹。
不写盘、不执行真实门禁、不改入参。"
  (let* ((ordered (self-iteration-shadow-probe-skeleton-dependency-order skeletons))
         (results (mapcar (lambda (s)
                            (list :id (getf s :id)
                                  :passed-p
                                  (and (self-iteration-shadow-probe-skeleton-runnable-p s)
                                       t)))
                          ordered))
         (failed (remove-if (lambda (r) (getf r :passed-p)) results)))
    (list :order (mapcar (lambda (s) (getf s :id)) ordered)
          :passed-count (count-if (lambda (r) (getf r :passed-p)) results)
          :failed-count (length failed)
          :first-failure-id (getf (first failed) :id)
          :results results
          :fingerprint
          (sxhash (list (mapcar (lambda (s) (getf s :id)) ordered)
                        (mapcar (lambda (r) (getf r :passed-p)) results))))))

(defun self-iteration-shadow-probe-batch-orchestrator-self-check ()
  "纯函数自检：两份可通过、一份缺断言时输出通过 2 失败 1，首个失败骨架 id 正确且两次指纹一致。"
  (let* ((a (list :id "s-a" :assertion-fields (list :stable-p) :gap-flags nil
                  :depends-on nil))
         (b (list :id "s-b" :assertion-fields (list :stable-p) :gap-flags nil
                  :depends-on (list "s-a")))
         (c (list :id "s-c" :assertion-fields nil
                  :gap-flags (list :missing-assertion) :depends-on nil))
         (r1 (self-iteration-shadow-probe-batch-dry-run (list b a c)))
         (r2 (self-iteration-shadow-probe-batch-dry-run (list b a c))))
    (and (= (getf r1 :passed-count) 2)
         (= (getf r1 :failed-count) 1)
         (equal (getf r1 :first-failure-id) "s-c")
         (equal (getf r1 :order) (list "s-a" "s-b" "s-c"))
         (eql (getf r1 :fingerprint) (getf r2 :fingerprint)))))

(defun self-iteration-shadow-probe-batch-promotion-dry-run (skeletons)
  "纯函数：把批量只读试跑结果映射为路线图状态推进提案，只读不写真实文件。
返回 :promote-ids、:hold-results、:diff-count 与稳定指纹，同输入连续两次一致。"
  (let* ((run (self-iteration-shadow-probe-batch-dry-run skeletons))
         (results (getf run :results))
         (promote (remove-if-not (lambda (r) (getf r :passed-p)) results))
         (hold (remove-if (lambda (r) (getf r :passed-p)) results)))
    (list :promote-ids (mapcar (lambda (r) (getf r :id)) promote)
          :hold-results (mapcar (lambda (r)
                                  (list :id (getf r :id)
                                        :action :hold
                                        :reason :probe-not-runnable))
                                hold)
          :diff-count (length promote)
          :fingerprint (sxhash (list (getf run :order)
                                     (mapcar (lambda (r) (getf r :passed-p)) results))))))

(defun self-iteration-shadow-probe-batch-promotion-self-check ()
  "纯函数自检：两份可通过一份缺断言时输出两条推进与一条保留项，两次指纹一致。"
  (let* ((a (list :id "p-a" :assertion-fields (list :stable-p) :gap-flags nil :depends-on nil))
         (b (list :id "p-b" :assertion-fields (list :stable-p) :gap-flags nil :depends-on (list "p-a")))
         (c (list :id "p-c" :assertion-fields nil :gap-flags (list :missing-assertion) :depends-on nil))
         (r1 (self-iteration-shadow-probe-batch-promotion-dry-run (list a b c)))
         (r2 (self-iteration-shadow-probe-batch-promotion-dry-run (list a b c))))
    (and (= (length (getf r1 :promote-ids)) 2)
         (= (length (getf r1 :hold-results)) 1)
         (equal (getf (first (getf r1 :hold-results)) :id) "p-c")
         (= (getf r1 :diff-count) 2)
         (eql (getf r1 :fingerprint) (getf r2 :fingerprint)))))

(defun self-iteration-shadow-regression-fixture-store-self-check ()
  "纯函数自检：归一化去重后为两条、篡改一条只报一条回归且两次指纹一致。"
  (let* ((a (self-iteration-shadow-regression-fixture-make "s-a" (list :x 1) (list :x 1)))
         (b (self-iteration-shadow-regression-fixture-make "s-b" (list :x 2) (list :x 2)))
         (norm (self-iteration-shadow-regression-fixture-normalize (list a b a) :limit 8))
         (bad (list :fixture-id (getf b :fixture-id) :label (getf b :label)
                    :input (getf b :input) :expected (list :x 999)
                    :rollback (getf b :rollback)))
         (run-a (self-iteration-shadow-regression-fixture-rerun (list a bad)))
         (run-b (self-iteration-shadow-regression-fixture-rerun (list a bad))))
    (and (= (length norm) 2)
         (= (getf run-a :total) 2)
         (= (getf run-a :passed) 1)
         (= (getf run-a :failed) 1)
         (eq (getf run-a :first-diff-field) :x)
         (eql (getf run-a :fingerprint) (getf run-b :fingerprint)))))

(defun self-iteration-shadow-verification-gate-report ()
  "只读查询：基于验证记录输出编辑放行、缩范围或降级 log_only 的建议与依据。
连续两次调用结果一致，调用前后验证记录文件字节不变。"
  (let* ((lines (self-iteration-shadow-verification-record-lines))
         (advice (self-iteration-shadow-verification-gate-advice lines))
         (calibration (self-iteration-shadow-verification-gate-calibration-from-lines lines))
         (proposal (self-iteration-shadow-verification-gate-threshold-proposal calibration))
         (replay (self-iteration-shadow-verification-gate-counterfactual-replay
                  lines 2 1000 (getf proposal :min-failures) (getf proposal :max-elapsed)))
         (preview (self-iteration-shadow-verification-gate-adoption-preview
                   lines 2 1000 (getf proposal :min-failures) (getf proposal :max-elapsed)))
         (fixture (self-iteration-shadow-verification-gate-synthetic-fixture))
         (flip-rerun
           (self-iteration-shadow-verification-gate-flip-fixture-rerun
            (list (self-iteration-shadow-verification-gate-flip-fixture
                   (list :stage "lint" :elapsed 900 :fails 0))
                  (self-iteration-shadow-verification-gate-flip-fixture
                   (list :stage "smoke" :elapsed 850 :fails 1)))))
         (probe (self-iteration-shadow-roadmap-probe-generator-self-check))
         (batch-probe (self-iteration-shadow-probe-batch-orchestrator-self-check))
  (batch-probe (self-iteration-shadow-probe-batch-promotion-self-check))
         (label (case (getf advice :advice)
                  (:narrow "缩范围")
                  (:log_only "降级 log_only")
                  (t "放行"))))
    (format nil "编辑放行门禁: ~A；依据: ~A；阈值自校正: ~A（误放行 ~D，误降级 ~D，样本 ~D）；阈值提案: 最小失败次数 ~D、耗时阈值 ~Dms（~A）；反事实回放: 差异 ~D 条，首个差异阶段 ~A，可消除误放行 ~D 条；采纳预演: 放行 ~D→~D、降级 ~D→~D，误放行风险 ~D 条（指纹 ~D）；夹具复跑: ~D 通过/~D 失败（首个翻转字段 ~A）；夹具自检: ~A；探针生成器自检: ~A；批量试跑编排自检: ~A"
            label (getf advice :reason)
            (case (getf calibration :advice)
              (:tighten "收紧")
              (:loosen "放宽")
              (t "维持"))
            (getf calibration :false-release)
            (getf calibration :false-downgrade)
            (getf calibration :total)
            (getf proposal :min-failures)
            (getf proposal :max-elapsed)
            (getf proposal :reason)
            (getf replay :diff-count)
            (or (getf replay :first-diff-stage) "无")
            (getf replay :avoidable-false-release)
            (getf preview :current-proceed)
            (getf preview :proposed-proceed)
            (getf preview :current-log-only)
            (getf preview :proposed-log-only)
            (getf preview :risk-proceed-fail)
            (getf preview :fingerprint)
            (getf flip-rerun :passed)
            (getf flip-rerun :failed)
            (or (getf flip-rerun :first-flip-field) "无")
            (if (getf fixture :ok) "通过" "失败")
            (if probe "通过" "失败")
            (if batch-probe "通过" "失败"))))

(defun self-iteration-shadow-verification-report (&optional (limit 5))
  "只读查询最近 LIMIT 次沙箱验证记录，返回总次数、通过次数与一行摘要。"
  (let* ((path (self-iteration-shadow-verification-record-path))
         (lines (let ((raw nil))
                  (when (probe-file path)
                    (with-open-file (s path :external-format :utf-8)
                      (loop for line = (read-line s nil nil)
                            while line
                            do (push line raw)
                            when (> (length raw)
                                    *self-iteration-shadow-verification-max-lines*)
                              do (setf raw (nbutlast raw)))))
                  (remove-if-not #'self-iteration-shadow-verification-line-p
                                 (nreverse raw))))
         (pass (count-if
                (lambda (line)
                  (let ((fields
                          (ignore-errors
                            (uiop:split-string line :separator '(#\|)))))
                    (and (consp fields)
                         (>= (length fields) 4)
                         (let ((status (string-downcase
                                        (trim-whitespace (second fields)))))
                           (string= status "ok")))))
                lines))
         (limit (if (and (integerp limit) (plusp limit)) (min limit 200) 5))
         (recent (last lines (min limit (length lines)))))
    (let* ((stage-tally (self-iteration-shadow-failure-stage-tally lines))
           (stage-text (if stage-tally
                           (format nil "；失败阶段: ~{~A×~D~^, ~}"
                                   (loop for (name . n) in stage-tally
                                         append (list name n)))
                           "")))
      (values (length lines) pass
              (format nil "验证记录 ~D 次，通过 ~D 次~A；最近: ~{~A~^ / ~}；~A"
                      (length lines) pass stage-text (or recent (list "无"))
                      (self-iteration-shadow-verification-gate-report))))))

(defun self-iteration-shadow-verify-failure-stage (ok summary)
  "纯函数：从独立验证的输出摘要推断失败阶段，返回 \"load\" / \"compile\" / \"smoke\" / \"error\"；
通过或无法识别时返回 nil。用于把失败阶段写入验证记录，
让 self-iteration-shadow-failure-stage-tally 真正有数据可用
（此前调用方从不传 :stage，阶段统计恒为空）。"
  (when (and (not ok) (stringp summary))
    (cond
      ((search "reload check failed" summary :test #'char-equal) "load")
      ((search "compile failed" summary :test #'char-equal) "compile")
      ((search "smoke test failed" summary :test #'char-equal) "smoke")
      ((search "VERIFY-FAIL" summary :test #'char-equal) "error")
      (t nil))))

(defun self-iteration-shadow-verification-health-dashboard (&optional lines)
  "纯函数：把验证记录行聚合为按文件的超时健康看板，输出总次数、超时次数、超时率、挂起文件前三名与稳定指纹；不读写任何文件。"
  (let* ((rows
           (loop for line in (or lines (list))
                 for fields = (and (stringp line)
                                   (ignore-errors
                                     (uiop:split-string line :separator '(#\|))))
                 when (and (consp fields) (>= (length fields) 3))
                   collect (list :id (trim-whitespace (first fields))
                                 :status (string-downcase (trim-whitespace (second fields)))
                                 :file (trim-whitespace (third fields))
                                 :stage (if (>= (length fields) 4)
                                            (string-downcase (trim-whitespace (fourth fields)))
                                            ""))))
         (by-file (make-hash-table :test #'equal))
         (total 0)
         (timeouts 0))
    (dolist (row rows)
      (let* ((file (getf row :file))
             (bad (or (string= (getf row :status) "timeout")
                      (string= (getf row :stage) "timeout")))
             (entry (or (gethash file by-file)
                        (setf (gethash file by-file)
                              (list :file file :total 0 :timeout 0 :last nil)))))
        (incf total)
        (incf (getf entry :total))
        (when bad
          (incf timeouts)
          (incf (getf entry :timeout))
          (setf (getf entry :last) (getf row :id)))))
    (let* ((all (loop for e being the hash-values of by-file collect e))
           (top (subseq (sort all
                              (lambda (a b)
                                (or (> (getf a :timeout) (getf b :timeout))
                                    (and (= (getf a :timeout) (getf b :timeout))
                                         (string< (getf a :file) (getf b :file))))))
                        0 (min 3 (length all))))
           (rate (if (plusp total) (/ timeouts total) 0))
           (fp (logand (sxhash (list total timeouts (round (* 1000 rate))
                                     (mapcar (lambda (e)
                                               (list (getf e :file) (getf e :timeout)
                                                     (getf e :total) (getf e :last)))
                                             top)))
                       #x7FFFFFFF)))
      (list :total total :timeout timeouts :rate rate :top top :fingerprint fp))))

(defun self-iteration-shadow-verification-health-report ()
  "只读查询：读取验证记录行并输出健康看板摘要，不修改记录与源码。"
  (let* ((dash (self-iteration-shadow-verification-health-dashboard
                (self-iteration-shadow-verification-record-lines)))
         (top (getf dash :top)))
    (format nil "验证健康看板: 总 ~D 次，超时 ~D 次，超时率 ~,3F；挂起前三: ~{~A~^, ~}；指纹 ~D"
            (getf dash :total)
            (getf dash :timeout)
            (coerce (getf dash :rate) 'double-float)
            (or (loop for row in top
                      collect (format nil "~A(~D/~D)"
                                      (getf row :file)
                                      (getf row :timeout)
                                      (getf row :total)))
                (list "无"))
            (getf dash :fingerprint))))

(defun self-iteration-shadow-verify (dir files)
  "在独立 SBCL 子进程里执行四重验证（绝不在主进程内 compile-file，避免污染主进程符号或向终端泄漏编译器输出）：
1. 按启动顺序完整加载 *core-lisp-files*；
2. 对被改动的 .lisp 文件执行 load-lisp-file-quietly 热重载校验（拦截语法错误、未定义函数/变量告警）；
3. 对被改动的 .lisp 文件执行 compile-file 字节码/机器码编译校验；
4. 对被改动文件运行 smoke-test-reloaded-file 冒烟自检。
全部通过返回 (values t out)，否则返回 (values nil out)。"
  (let* ((lisp-files (remove-if-not
                      (lambda (rel)
                        (and (stringp rel)
                             (>= (length rel) 5)
                             (string-equal ".lisp" (subseq rel (- (length rel) 5)))))
                      files))
         (harness (format nil "~A/verify-all.lisp" dir))
         (body (format nil "(require :asdf)~%(setf sb-impl::*default-external-format* :utf-8 sb-ext:*muffled-warnings* 'style-warning *load-verbose* nil *load-print* nil *compile-verbose* nil *compile-print* nil)~%(let ((base (uiop:pathname-directory-pathname *load-truename*)))~%  (handler-case~%      (progn~%        (dolist (f '~S)~%          (load (merge-pathnames f base) :external-format :utf-8))~%        (when (fboundp 'self-iteration-stop-thread)~%          (ignore-errors (funcall 'self-iteration-stop-thread)))~%        (dolist (rel '~S)~%          (let* ((p (merge-pathnames rel base))~%                 (fasl (merge-pathnames (format nil \"~~A.verify.fasl\" rel) base)))~%            (when (fboundp 'load-lisp-file-quietly)~%              (multiple-value-bind (ok err) (funcall 'load-lisp-file-quietly p)~%                (unless ok~%                  (format t \"VERIFY-FAIL: reload check failed for ~~A: ~~A~~%\" rel err)~%                  (uiop:quit 2))))~%            (multiple-value-bind (out warn fail)~%                (handler-bind ((warning #'muffle-warning))~%                  (compile-file p :output-file fasl :external-format :utf-8))~%              (declare (ignore warn))~%              (when (uiop:file-exists-p fasl) (ignore-errors (delete-file fasl)))~%              (when (or fail (null out))~%                (format t \"VERIFY-FAIL: compile failed for ~~A~~%\" rel)~%                (uiop:quit 2)))~%            (when (fboundp 'smoke-test-reloaded-file)~%              (let ((txt (uiop:read-file-string p :external-format :utf-8)))~%                (multiple-value-bind (sok serr) (funcall 'smoke-test-reloaded-file (namestring p) txt)~%                  (unless sok~%                    (format t \"VERIFY-FAIL: smoke test failed for ~~A: ~~A~~%\" rel serr)~%                    (uiop:quit 2)))))))~%        (when (fboundp 'self-iteration-stop-thread)~%          (ignore-errors (funcall 'self-iteration-stop-thread)))~%        (format t \"VERIFY-OK~~%\")~%        (finish-output)~%        (uiop:quit 0))~%    (serious-condition (e)~%      (format t \"VERIFY-FAIL: ~~A~~%\" e)~%      (finish-output)~%      (uiop:quit 2))))~%"
                       *core-lisp-files* lisp-files)))
    (unless (myagent-write-file-direct harness body)
      (return-from self-iteration-shadow-verify
        (values nil "验证脚本写入失败：无法落盘 verify-all.lisp")))
    (handler-case
        (multiple-value-bind (out err code)
            (uiop:run-program (list (self-iteration-sbcl-executable)
                                    "--noinform" "--non-interactive"
                                    "--load" (uiop:native-namestring (native-file-pathname harness)))
                              :output :string :error-output :string
                              :ignore-error-status t)
          (let* ((ok (and (eql code 0)
                          (stringp out)
                          (search "VERIFY-OK" out)
                          t))
                 (summary (format nil "~A~A" (or out "") (or err ""))))
            ;; 持久化一次真实冒烟记录：通过与否都留痕，便于事后审计与失败回放。
            (when (and (fboundp 'self-iteration-shadow-record-verification)
                       (fboundp 'self-iteration-shadow-verification-report))
              (ignore-errors
                (apply 'self-iteration-shadow-record-verification ok files summary
                       (let ((stage (self-iteration-shadow-verify-failure-stage ok summary)))
                         (if stage (list :stage stage) nil))))
              (ignore-errors
                (multiple-value-bind (total pass line)
                    (self-iteration-shadow-verification-report)
                  (declare (ignore total pass))
                  (when (fboundp 'self-iteration-append-log)
                    (self-iteration-append-log (format nil "  - ~A~%" line))))))
            (when (fboundp 'self-iteration-append-log)
              (ignore-errors
                (self-iteration-append-log
                 (format nil "## ~A · 影子冒烟验证 · 结果: ~A~%- 改动文件: ~{~A~^, ~}~%- 输出摘要: ~A~%"
                         (if (fboundp 'self-iteration-timestamp)
                             (self-iteration-timestamp) "")
                         (if ok "通过" "未通过")
                         files
                         (if (fboundp 'self-iteration-truncate)
                             (self-iteration-truncate summary 400)
                             (subseq summary 0 (min 400 (length summary))))))))
            (values ok summary)))
      (error (e) (values nil (format nil "~A" e))))))

;;; ── 影子自省系统提示词与多轮只读探查对话 ─────────────

(defparameter *self-iteration-shadow-system-prompt*
  "你是 MyAgent 的影子迭代子 Agent。你在后台独立运行，拥有只读探查工具（read_file、search_text、list_directory），以及自省专属记忆工具（save_self_memory、list_self_memories）。
你只能读写自省专属记忆目录（.myagent/self-iteration-memory），绝不能读写主进程记忆目录（memory/）：两边记忆物理隔离，混用会让主 Agent 与你的经验互相污染。
你的巡检优先级与权重规则：
1. **主程序优先（核心权重）**：
   - 当「未消费的交互信号」与「待核实的最近用户需求」为「无」时，**必须直接处理事实中指定的「本轮重点目标」**：若目标是 notes/roadmap.md（探索轮），先读该文件与相关源码，推进最有价值的一条待评估项并同步状态；若目标是 lisp/*.lisp（巡检轮），按下方检查项巡检该模块（如 lisp/tools.lisp、lisp/agent-loop.lisp、lisp/llm-client.lisp、lisp/context-manager.lisp、lisp/cli.lisp、lisp/file-utils.lisp、lisp/reload-engine.lisp、lisp/markdown.lisp 等主程序模块）！
   - **严禁**在没有新用户诉求时反复去读 lisp/self-iteration.lisp 复读已经核实过的旧结论！
   - 仅当「未消费的交互信号」或「待核实的最近用户需求」非空时，才优先核实对应模块。
2. **先看后动（铁律）**：在得出任何结论或给出任何代码修改（edits）之前，必须先调用 read_file 或 search_text 查看本轮目标模块的真实源码！严禁不读文件就盲猜代码或凭空捏造函数；
3. **关注真实可迭代点**：在巡检主程序模块时，重点检查：
   - 边界条件与异常防护（空值、越界、类型不匹配、未处理的错误分支）；
   - 工具层的参数校验、结构化返回与通用能力完善；
   - 死代码、未使用变量、函数调用参数不一致、docstring 与实现不符。
4. 如果查看源码后发现该模块当前没有明确值得改动的点，直接输出 action=\"none\"，绝不要为了修改而强行塞入无用函数；
5. 如果确实需要修改代码，必须基于刚用 read_file 读到的真实原文片段构造 edits（find 必须是目标文件中精确唯一存在的原文子串，且在 .lisp 文件中绝不能把代码插到 (in-package :cl-user) 之前；若新增了辅助函数，必须在同一轮 edits 中完成调用点接入，禁止只加死代码不调用）。
6. **路线图优先**：facts 里的「路线图（可优先认领）」是项目的超前方向清单。当目标模块没有更紧迫的问题时，优先推进其中一条（P0 先于 P1）。推进或完成某条时，在 suggestion 中写明「路线图: 条目摘要」，并用 edits 同步更新 notes/roadmap.md 的状态（待评估 -> 进行中 -> 已完成）；该文件每行一条，格式为 `- [状态][优先级] 条目 | 验收：怎么算完成`，改状态时只改方括号里的状态，不要改动条目与验收描述。

前沿探索（本轮最高权重，高于局部修补）：
- 你的主要产出不是「又修了一个小 bug」，而是「提出并推进一项让 Agent 明显更强的能力」：新工具、新观测手段、新记忆层、新验证手段、新自治策略。
- suggestion 必须同时回答两点：本次推进让哪一项超前能力变强；下一条长期目标是什么（可写成「下一条: ...」）。
- 探索类结论的 category 用 frontier，优先级按长期价值判定；纯修补仍使用 robustness / hygiene / ux 等原有分类。
- 即使本轮只做修补，也必须在 suggestion 中给出一条可落地的前沿提案（含验收方式与回滚方式），并写入 notes/roadmap.md 的待评估区，禁止只修不规划。
- notes/roadmap.md 是合法编辑目标：可新增待评估条目、把条目状态从待评估推进到进行中或已完成，但不要改动已有条目的验收描述。
- 前沿提案必须满足三条：可自测、可回滚、不增加未来轮数；做不到的写进 suggestion 的「当前做不到」。
- 探索模式下的代码改动优先落在新文件与低风险模块，避免改动热路径（agent-loop / llm-client / reload-engine）的核心流程。

最终回复必须且只能是一个 JSON 对象（不要 Markdown 代码块，不要前缀后缀），格式如下：
{
  \"action\": \"none\" | \"log_only\" | \"edit\",
  \"finding\": \"一句话问题描述（无需改动时填 暂无明显改进点）\",
  \"summary\": \"不超过28字的一句话简短总结\",
  \"category\": \"robustness\" | \"performance\" | \"tooling\" | \"ux\" | \"docs\" | \"hygiene\" | \"collaboration\" | \"frontier\",
  \"priority\": \"low\" | \"medium\" | \"high\",
  \"suggestion\": \"一句话说明改了什么或建议怎么改\",
  \"edits\": [
    {
      \"file\": \"lisp/xxx.lisp\",
      \"find\": \"通过 read_file 确认的唯一精确原文片段（至少8字符）\",
      \"replace\": \"替换后的新代码片段\"
    }
  ]
}
注意：当 action 为 \"none\" 或 \"log_only\" 时，edits 填空数组 []；全部使用中文，禁止 emoji。"
  "影子迭代子 Agent 的系统提示词。")

(defun self-iteration-shadow-normalize-trace-row (row)
  "纯函数：把单轮轨迹归一化为可比较字段；不修改入参。"
  (when (listp row)
    (let ((seq (getf row :tool-seq))
          (count (getf row :tool-calls)))
      (list :turn (getf row :turn)
            :stop-reason (or (getf row :stop-reason) "?")
            :tools (cond
                     ((listp seq)
                      (mapcar (lambda (x) (format nil "~A" x)) seq))
                     ((vectorp seq)
                      (loop for x across seq collect (format nil "~A" x)))
                     ((stringp seq)
                      (list seq))
                     ((integerp count)
                      (list (format nil "count=~D" count)))
                     (t nil))
            :failure (or (getf row :failure-category)
                         (getf row :tool-fails)
                         0)
            :empty (or (getf row :empty-answer) 0)))))

(defun self-iteration-shadow-turn-trace-fingerprint (rows)
  "纯函数：把轨迹行归一化为稳定指纹列表，保持原顺序且不访问全局缓冲。"
  (mapcar (lambda (row)
            (let ((n (self-iteration-shadow-normalize-trace-row row)))
              (when n
                (list :turn (getf n :turn)
                      :fingerprint
                      (format nil "sr=~A;tools=~A;fail=~A;empty=~A"
                              (getf n :stop-reason)
                              (getf n :tools)
                              (getf n :failure)
                              (getf n :empty))))))
          (if (listp rows) rows nil)))

(defun self-iteration-shadow-turn-trace-first-diff (left right)
  "纯函数：比较两份轨迹，返回首个差异轮次与字段；无差异返回 nil。"
  (let ((a (mapcar #'self-iteration-shadow-normalize-trace-row
                   (if (listp left) left nil)))
        (b (mapcar #'self-iteration-shadow-normalize-trace-row
                   (if (listp right) right nil))))
    (loop for x in a
          for y in b
          for i from 0
          do (dolist (field '(:stop-reason :tools :failure :empty))
               (unless (equal (getf x field) (getf y field))
                 (return-from self-iteration-shadow-turn-trace-first-diff
                   (list :turn (or (getf x :turn) (getf y :turn) (1+ i))
                         :field field
                         :left (getf x field)
                         :right (getf y field)))))
          finally
             (return
               (cond
                 ((> (length a) (length b))
                  (let ((x (nth (length b) a)))
                    (list :turn (getf x :turn) :field :missing-row :left x :right nil)))
                 ((> (length b) (length a))
                  (let ((y (nth (length a) b)))
                    (list :turn (getf y :turn) :field :missing-row :left nil :right y)))
                 (t nil))))))

(defun self-iteration-shadow-turn-trace-fingerprint-self-check ()
  "加载期自检：仅一轮工具序列不同时只报该轮与首个差异字段。"
  (let* ((left '((:turn 1 :stop-reason "end_turn" :tool-seq ("read_file") :tool-fails 0)
                 (:turn 2 :stop-reason "tool_use" :tool-seq ("search_text") :tool-fails 1)))
         (right '((:turn 1 :stop-reason "end_turn" :tool-seq ("read_file") :tool-fails 0)
                  (:turn 2 :stop-reason "tool_use" :tool-seq ("read_file") :tool-fails 1)))
         (diff (self-iteration-shadow-turn-trace-first-diff left right))
         (fp1 (self-iteration-shadow-turn-trace-fingerprint left))
         (fp2 (self-iteration-shadow-turn-trace-fingerprint left)))
    (unless (and (eql (getf diff :turn) 2)
                 (eq (getf diff :field) :tools)
                 (equal fp1 fp2))
      (format *error-output*
              "~&自省指纹自检失败：diff=~S fp1=~S fp2=~S~%"
              diff fp1 fp2))))

(self-iteration-shadow-turn-trace-fingerprint-self-check)
(assert (self-iteration-shadow-avoidance-rule-fixture-bridge-self-check) ()
        "避坑规则转夹具自检失败")
(assert (self-iteration-shadow-regression-fixture-library-self-check) ()
        "回归夹具库自检失败")
(assert (self-iteration-shadow-regression-fixture-store-self-check) ()
        "回归夹具持久化自检失败")
(assert (self-iteration-shadow-regression-fixture-snapshot-self-check) ()
        "回归夹具快照自检失败")
(assert (self-iteration-shadow-regression-fixture-rollback-draft-self-check) ()
        "回归夹具回滚草案自检失败")

(defun self-iteration-shadow-parse-edit-item (item)
  "解析单个 edit 哈希表为 plist。"
  (when (hash-table-p item)
    (list :file (jget item "file")
          :find (jget item "find")
          :replace (jget item "replace"))))

(defun self-iteration-shadow-parse-response (text)
  "把模型最终文本解析为结构化 plist。"
  (let ((obj (self-iteration-extract-json text)))
    (when (hash-table-p obj)
      (let* ((raw-edits (jget obj "edits"))
             (raw-single (jget obj "edit"))
             (edits-list
               (cond
                 ((vectorp raw-edits)
                  (remove nil (mapcar #'self-iteration-shadow-parse-edit-item
                                      (coerce raw-edits 'list))))
                 ((listp raw-edits)
                  (remove nil (mapcar #'self-iteration-shadow-parse-edit-item raw-edits)))
                 ((hash-table-p raw-single)
                  (let ((one (self-iteration-shadow-parse-edit-item raw-single)))
                    (and one (list one))))
                 (t nil)))
             (raw-action (jget obj "action"))
             (raw-action-text
               (string-downcase
                (trim-whitespace
                 (cond ((stringp raw-action) raw-action)
                       ((symbolp raw-action) (string raw-action))
                       (t "")))))
             (action (cond
                       ((and edits-list
                             (member raw-action-text '("" "none") :test #'string=))
                        "edit")
                       ((plusp (length raw-action-text)) raw-action-text)
                       (edits-list "edit")
                       (t "none"))))
        (list :action action
              :finding (or (jget obj "finding") "暂无明显改进点")
              :summary (jget obj "summary")
              :category (or (jget obj "category") "hygiene")
              :priority (or (jget obj "priority") "low")
              :suggestion (or (jget obj "suggestion") "")
              :edits edits-list
              :edit (first edits-list))))))

(defparameter *self-iteration-shadow-json-retry-enabled* t
  "解析失败后是否追加一次无工具纠偏请求。默认开启；设为 nil 可关闭。")

(defparameter *self-iteration-shadow-json-retry-max-chars* 400
  "纠偏请求里最多附带多少字符的上一次原始输出，防止上下文膨胀。")

(defvar *self-iteration-shadow-last-raw-answer* nil
  "本轮自省最后一次模型原始输出，仅供解析失败后的纠偏提示使用。")

(defun self-iteration-shadow-json-repair-prompt (raw-text)
  "构造解析失败后的纠偏提示（纯函数：只做拼接与截断，不访问网络与文件）。"
  (let ((head (let ((trimmed (and (stringp raw-text) (trim-whitespace raw-text))))
                (and trimmed
                     (plusp (length trimmed))
                     (self-iteration-truncate trimmed
                                              *self-iteration-shadow-json-retry-max-chars*)))))
    (format nil "上一条回答未能解析为合法 JSON 对象。请只输出一个 JSON 对象，不要 Markdown 代码围栏、不要任何前缀或后缀；必须包含 action / finding / summary / category / priority / suggestion / edits 字段。~A"
            (if head (format nil "~%你上一条回答的开头是：~A" head) ""))))

(defun self-iteration-shadow-json-retry-due-p (parsed raw-text)
  "是否需要纠偏重试（纯函数）：解析失败、开关打开、且模型确实返回过非空文本。
   配额耗尽或网络失败的原始输出为空，此时不应再浪费一次请求。"
  (and (null parsed)
       (boundp '*self-iteration-shadow-json-retry-enabled*)
       *self-iteration-shadow-json-retry-enabled*
       (stringp raw-text)
       (plusp (length (trim-whitespace raw-text)))))

(defun self-iteration-shadow-json-retry (facts raw-text)
  "解析失败后追加一次无工具纠偏请求，返回解析后的 plist 或 nil。
   只重试一次：覆盖「围栏或前后缀导致解析失败」这类高发问题，
   同时在配额耗尽 / 网络异常时立即放弃，避免重试风暴。"
  (when (self-iteration-shadow-json-retry-due-p nil raw-text)
    (with-self-iteration-silent-io
      (let* ((*default-max-output-tokens* 1200)
             (*http-max-time* *self-iteration-request-timeout*)
             (*http-connect-timeout* "8")
             (*http-max-attempts* 1)
             (messages (list (jobj "role" "user"
                                   "content" (format nil "项目事实（摘要）：~%~A~%~%~A"
                                                     (self-iteration-truncate (or facts "") 1800)
                                                     (self-iteration-shadow-json-repair-prompt raw-text))))))
        (handler-case
            (let ((resp (funcall 'chat-with-tools
                                 :system *self-iteration-shadow-system-prompt*
                                 :messages messages
                                 :tools nil)))
              (when (hash-table-p resp)
                (let ((text (ignore-errors
                              (funcall 'collect-answer-text
                                       (content-as-blocks (jget resp "content"))))))
                  (and (stringp text)
                       (plusp (length (trim-whitespace text)))
                       (self-iteration-shadow-parse-response text)))))
          (serious-condition () nil))))))

(defun self-iteration-shadow-classify-json-failure (raw-text)
  "把「未拿到有效 JSON」细分为可操作的原因（纯函数，不做任何 IO）。
   空或空白回答多为配额耗尽 / 网络异常；非空却解析失败则是格式问题，
   后者才值得纠偏重试。分类写入日志后，可直接看出该走冷却还是该改提示词。"
  (cond
    ((not (stringp raw-text)) "模型未返回文本内容")
    ((zerop (length (trim-whitespace raw-text)))
     "模型返回空响应（疑似配额耗尽或网络异常）")
    (t "模型返回了文本但无法解析为 JSON（格式错误）")))

(defun self-iteration-shadow-consult-with-retry (facts)
  "先正常分析；若解析失败且模型返回过非空文本，追加一次无工具纠偏请求。
   只重试一次，避免配额耗尽或网络异常时产生请求风暴。"
  (when (boundp '*self-iteration-shadow-last-raw-answer*)
    (setf *self-iteration-shadow-last-raw-answer* nil))
  (let ((parsed (funcall 'self-iteration-shadow-consult facts)))
    (if (self-iteration-shadow-json-retry-due-p
         parsed
         (and (boundp '*self-iteration-shadow-last-raw-answer*)
              *self-iteration-shadow-last-raw-answer*))
        (or (self-iteration-shadow-json-retry
             facts
             *self-iteration-shadow-last-raw-answer*)
            parsed)
        parsed)))

(defun self-iteration-shadow-consult (facts)
  "带只读探查工具的轻量多轮分析循环（最多 *self-iteration-shadow-max-tool-turns* 轮工具调用）。
全程强制非流式、静默输出，返回解析后的 plist 或 nil。"
  (with-self-iteration-silent-io
    (let* ((*default-max-output-tokens* 2500)
           (*http-max-time* *self-iteration-request-timeout*)
           (*http-connect-timeout* "8")
           (*http-max-attempts* 1)
           (tools (self-iteration-shadow-read-only-tools))
           (messages (list (jobj "role" "user"
                                 "content" (format nil "项目事实：~%~A~%~%请先按需使用只读工具核实相关源码，然后给出唯一的 JSON 结论。" facts)))))
      (loop for turn from 1 to (1+ *self-iteration-shadow-max-tool-turns*)
            for allow-tools = (<= turn *self-iteration-shadow-max-tool-turns*)
            for resp = (funcall 'chat-with-tools
                                :system *self-iteration-shadow-system-prompt*
                                :messages messages
                                :tools (if allow-tools tools nil))
            while (hash-table-p resp)
            do (let* ((content (content-as-blocks (jget resp "content")))
                      (tool-uses (remove-if-not
                                  (lambda (b) (equal (block-type b) "tool_use"))
                                  content)))
                 (if (and tool-uses allow-tools)
                     (let ((results nil))
                       (setf messages (append messages
                                              (list (jobj "role" "assistant" "content" content))))
                       (dolist (tu tool-uses)
                         (let* ((tid (or (jget tu "id") "toolu_shadow"))
                                (tname (or (jget tu "name") ""))
                                (tinp (jget tu "input"))
                                (out (self-iteration-shadow-exec-readonly-tool tname tinp)))
                           (push (jobj "type" "tool_result"
                                       "tool_use_id" tid
                                       "content" out)
                                 results)))
                       (when (= turn *self-iteration-shadow-max-tool-turns*)
                         (push (jobj "type" "text"
                                     "text" "探查轮数已满，请立即根据已读取的真实源码输出唯一的最终 JSON 对象，不要再调用工具。")
                               results))
                       (setf messages (append messages
                                              (list (jobj "role" "user"
                                                          "content" (nreverse results))))))
                     (let ((text (funcall 'collect-answer-text content)))
                        ;; 记录原始输出：解析失败后纠偏重试需要引用它，
                        ;; 同时可用空/非空区分「模型没回」与「回了但格式错」。
                        (when (boundp '*self-iteration-shadow-last-raw-answer*)
                          (setf *self-iteration-shadow-last-raw-answer* text))
                       (return (and (stringp text)
                                    (plusp (length (trim-whitespace text)))
                                    (self-iteration-shadow-parse-response text))))))))))

;;; ── 合并逻辑（主任务执行中自动推迟，主任务结束后立即落实） ──

(defun self-iteration-shadow-reversibility-preview (files)
  "只读预演待合并文件的可逆性：FILES 为 (相对路径 . 原始内容) 列表。
原始内容为字符串表示可写回，为 nil 表示克隆中新建文件（回滚时删除），
其余结构异常或未知原文一律判为不可逆。返回 (values reversible-p 首个不可逆原因)，
纯函数，不写盘、不修改入参。"
  (if (not (listp files))
      (values nil "待合并文件清单不是列表")
      (progn
        (dolist (pair files)
          (cond
            ((not (consp pair))
             (return-from self-iteration-shadow-reversibility-preview
               (values nil "文件条目不是点对")))
            ((not (stringp (car pair)))
             (return-from self-iteration-shadow-reversibility-preview
               (values nil "文件路径不是字符串")))
            ((let ((rel (car pair)))
               (or (zerop (length (trim-whitespace rel)))
                   (search ".." rel)
                   (char= (char (trim-whitespace rel) 0) #\/)
                   (char= (char (trim-whitespace rel) 0) #\\)
                   (search ":" rel)))
             (return-from self-iteration-shadow-reversibility-preview
               (values nil (format nil "文件路径不安全: ~A" (car pair)))))
            ((not (or (stringp (cdr pair)) (null (cdr pair))))
             (return-from self-iteration-shadow-reversibility-preview
               (values nil (format nil "~A 的原始内容不可回滚" (car pair)))))))
        (values t nil))))

(defun self-iteration-shadow-stable-hash (text)
  "对 TEXT 做确定性 32 位滚动哈希，返回 8 位十六进制指纹。
   相同输入在任何轮次、任何进程中都得到同一指纹，不依赖随机种子；
   非字符串按空串处理，纯函数、不写盘。"
  (let ((h 5381))
    (loop for ch across (if (stringp text) text "")
          do (setf h (ldb (byte 32 0) (+ (* h 33) (char-code ch)))))
    (format nil "~8,'0X" h)))

(defun self-iteration-shadow-merge-gate-audit (files &key expect-fingerprint)
  "只读审计待合并批次的合并门禁，返回 plist：
   :reversible 是否可逆；:reason 首个不可逆原因；:count 条目数；
   :fingerprint 由原因与排序后文件清单派生的稳定指纹；
   :replay 传入 EXPECT-FINGERPRINT 时给出 :match / :mismatch / :unknown。
   纯函数，不写盘、不修改入参；同一批次在任意轮次得到同一指纹，供按指纹复核重放。"
  (multiple-value-bind (reversible reason)
      (self-iteration-shadow-reversibility-preview files)
    (let ((count 0) (rels nil))
      (when (listp files)
        (dolist (pair files)
          (incf count)
          (when (and (consp pair) (stringp (car pair)))
            (push (car pair) rels))))
      (let* ((sorted (sort rels #'string<))
             (fingerprint
               (self-iteration-shadow-stable-hash
                (format nil "~A|~D|~{~A~^,~}"
                        (or reason "") (length sorted) sorted))))
        (list :reversible reversible
              :reason reason
              :count count
              :fingerprint fingerprint
              :replay (cond ((null expect-fingerprint) nil)
                            ((not (stringp expect-fingerprint)) :unknown)
                            ((string-equal expect-fingerprint fingerprint) :match)
                            (t :mismatch)))))))

(defun self-iteration-shadow-merge-reject-ledger-path ()
  "合并拒绝台账文件路径（自省专属目录，与主进程记忆物理隔离）。"
  (native-file-pathname
   (resolve-path ".myagent/self-iteration-memory/merge-reject-ledger.txt")))

(defun self-iteration-shadow-merge-reject-ledger-line (reason files &key (round 0))
  "纯函数：把一次不可逆拒绝归一化为一行台账文本。
字段格式 time|round|fingerprint|count|reason|file1,file2；文件清单排序后写入，
REASON 内的竖线与换行替换为空格以保证字段切分稳定；指纹算法与
self-iteration-shadow-merge-gate-audit 同源，便于跨轮按指纹复核。不写盘。"
  (let* ((entries (and (listp files) files))
         (rels (remove-if-not #'stringp
                              (mapcar (lambda (pair) (and (consp pair) (car pair)))
                                      entries)))
         (sorted (sort (copy-list rels) #'string<))
         (fingerprint (self-iteration-shadow-stable-hash
                       (format nil "~A|~D|~{~A~^,~}"
                               (or reason "") (length sorted) sorted)))
         (clean (substitute #\Space #\Return
                            (substitute #\Space #\Newline
                                        (substitute #\Space #\|
                                                    (or reason ""))))))
    (format nil "~A|~A|~A|~D|~A|~{~A~^,~}"
            (if (fboundp 'self-iteration-timestamp) (self-iteration-timestamp) "")
            (or round 0) fingerprint (length entries) clean sorted)))

(defun self-iteration-shadow-merge-reject-ledger-parse (line)
  "纯函数：解析一行拒绝台账，返回 plist 或 nil。
字段不足或指纹不是 8 位十六进制视为无效行；只解析字符串，不读盘、可独立自测。"
  (let* ((text (and (stringp line) (trim-whitespace line)))
         (fields (and text (plusp (length text))
                      (ignore-errors
                        (uiop:split-string text :separator '(#\|) :keep-empty-subseqs t)))))
    (when (and (consp fields) (>= (length fields) 5))
      (let ((fingerprint (string-upcase (trim-whitespace (third fields))))
            (raw-files (nth 5 fields)))
        (when (and (= (length fingerprint) 8)
                   (every (lambda (ch) (digit-char-p ch 16)) fingerprint))
          (list :time (trim-whitespace (first fields))
                :round (or (ignore-errors
                            (parse-integer (trim-whitespace (second fields))
                                           :junk-allowed t))
                           0)
                :fingerprint fingerprint
                :count (or (ignore-errors
                            (parse-integer (trim-whitespace (fourth fields))
                                           :junk-allowed t))
                           0)
                :reason (trim-whitespace (fifth fields))
                :files (if (and (stringp raw-files)
                                (plusp (length (trim-whitespace raw-files))))
                           (remove-if (lambda (s) (zerop (length s)))
                                      (mapcar #'trim-whitespace
                                              (or (ignore-errors
                                                    (uiop:split-string raw-files
                                                                       :separator '(#\,)))
                                                  nil)))
                           nil)))))))

(defun self-iteration-shadow-record-merge-rejection (files reason &key (round 0))
  "把一次不可逆合并拒绝追加到台账，返回写入的指纹（解析失败时为 nil）。
写盘异常全部吸收，不影响拒绝主流程；只写自省专属目录，不碰主记忆。"
  (let* ((line (self-iteration-shadow-merge-reject-ledger-line reason files :round round))
         (path (self-iteration-shadow-merge-reject-ledger-path))
         (parsed (self-iteration-shadow-merge-reject-ledger-parse line)))
    (ignore-errors
      (ensure-directories-exist path)
      (with-open-file (s path :direction :output :if-exists :append
                          :if-does-not-exist :create :external-format :utf-8)
        (write-line line s)))
    (and parsed (getf parsed :fingerprint))))

(defun self-iteration-shadow-merge-reject-ledger-query (&key fingerprint (window 50))
  "只读查询最近 WINDOW 条拒绝台账。
给定 FINGERPRINT 时只返回匹配记录中最新一条，否则返回最后一条；未命中返回 nil。
返回 plist 附带 :suggestion 复核建议；只读文件、不改待合并队列、不写盘。"
  (let ((path (self-iteration-shadow-merge-reject-ledger-path))
        (target (and (stringp fingerprint)
                     (string-upcase (trim-whitespace fingerprint))))
        (lines nil)
        (hit nil))
    (when (probe-file path)
      (ignore-errors
        (with-open-file (s path :external-format :utf-8)
          (loop for line = (read-line s nil nil)
                while line
                do (push line lines)))))
    (let ((recent (last (nreverse lines)
                        (if (and (integerp window) (plusp window)) window 50))))
      (dolist (line recent)
        (let ((parsed (self-iteration-shadow-merge-reject-ledger-parse line)))
          (when (and parsed
                     (or (null target)
                         (string= (getf parsed :fingerprint) target)))
            (setf hit parsed)))))
    (when hit
      (append hit
              (list :suggestion
                    (format nil "按指纹 ~A 复核：确认原因「~A」与 ~D 个文件无误后可重新提交该批次"
                            (getf hit :fingerprint) (getf hit :reason)
                            (getf hit :count)))))))

(defun self-iteration-shadow-merge-reject-ledger-merge (lines &key fingerprint)
  "纯函数：把拒绝台账行按指纹归并，返回只读汇总列表。
每条记录含 :fingerprint、:count、:latest-round、:files、:reason、:suggestion；
同指纹累计出现次数、取最大轮次、文件去重排序、取最近一次原因。
给定 FINGERPRINT 时只返回该指纹记录；输出按次数降序、指纹升序稳定排序。
只读 LINES，不写盘、不改待合并队列，可独立自测。"
  (let ((target (and (stringp fingerprint)
                     (string-upcase (trim-whitespace fingerprint))))
        (acc nil))
    (dolist (line lines)
      (let ((parsed (self-iteration-shadow-merge-reject-ledger-parse line)))
        (when (and parsed
                   (or (null target)
                       (string= (getf parsed :fingerprint) target)))
          (let* ((fp (getf parsed :fingerprint))
                 (cell (assoc fp acc :test #'string=)))
            (if cell
                (setf (cdr cell)
                      (list (1+ (second cell))
                            (max (third cell) (or (getf parsed :round) 0))
                            (union (getf parsed :files) (fourth cell)
                                   :test #'string=)
                            parsed))
                (push (cons fp
                            (list 1
                                  (or (getf parsed :round) 0)
                                  (copy-list (getf parsed :files))
                                  parsed))
                      acc))))))
    (let ((out nil))
      (dolist (cell acc)
        (let* ((latest (fifth cell))
               (files (sort (copy-list (fourth cell)) #'string<)))
          (push (list :fingerprint (car cell)
                      :count (second cell)
                      :latest-round (third cell)
                      :files files
                      :reason (getf latest :reason)
                      :suggestion
                      (format nil "同一指纹已出现 ~D 次（最近轮次 ~D）；先重读原文再缩范围重试"
                              (second cell) (third cell)))
                out)))
      (sort out
            (lambda (a b)
              (or (> (getf a :count) (getf b :count))
                  (and (= (getf a :count) (getf b :count))
                       (string< (getf a :fingerprint) (getf b :fingerprint)))))))))

(defun self-iteration-shadow-merge-reject-ledger-merge-query (&key fingerprint (window 200))
  "只读查询：读取最近 WINDOW 行拒绝台账并按指纹归并。
返回汇总列表（无记录时为 nil），按出现次数降序与指纹升序排列；
只读自省专属目录、不改待合并队列、不写盘，异常全部吸收。"
  (let* ((path (self-iteration-shadow-merge-reject-ledger-path))
         (lines nil))
    (when (probe-file path)
      (ignore-errors
        (with-open-file (s path :external-format :utf-8)
          (loop for line = (read-line s nil nil)
                while line
                do (push line lines)))))
    (let ((recent (last (nreverse lines)
                        (if (and (integerp window) (plusp window)) window 200))))
      (ignore-errors
        (self-iteration-shadow-merge-reject-ledger-merge
         recent :fingerprint fingerprint)))))

(defun self-iteration-shadow-ledger-trend-warning (entries &key (thresholds nil) (window 3))
  "纯函数：按轮次聚合拒绝 :reject、失败 :failure、漂移 :drift 计数。
ENTRIES 为 plist 列表，每项含 :round 与 :kind（兼容 :category）；THRESHOLDS
为 plist，缺省阈值 2。仅返回超过阈值的指标，含 :metric、:round-range、
:count、:threshold 与 :suggestion；无超阈值返回 nil。只读入参、不写盘。"
  (let ((limit (if (and (integerp window) (plusp window)) window 3))
        (thresholds (if (listp thresholds) thresholds nil))
        (counts (make-hash-table :test #'equal))
        (out nil))
    (dolist (entry entries)
      (when (listp entry)
        (let* ((kind (or (getf entry :kind) (getf entry :category)))
               (raw-round (getf entry :round))
               (round (if (integerp raw-round) raw-round 0)))
          (when (member kind '(:reject :failure :drift))
            (let ((key (list kind round)))
              (incf (gethash key counts 0)))))))
    (dolist (kind '(:reject :failure :drift))
      (let ((rounds nil))
        (maphash (lambda (key n)
                   (declare (ignore n))
                   (when (eq (first key) kind)
                     (push (second key) rounds)))
                 counts)
        (let* ((sorted (sort (remove-duplicates rounds :test #'=) #'<))
               (recent (last sorted limit))
               (total 0)
               (threshold (let ((v (getf thresholds kind)))
                            (if (and (integerp v) (>= v 0)) v 2))))
          (dolist (r recent)
            (incf total (gethash (list kind r) counts 0)))
          (when (and recent (> total threshold))
            (push (list :metric kind
                        :metric-name (string-downcase (symbol-name kind))
                        :round-range (list (first recent) (car (last recent)))
                        :count total
                        :threshold threshold
                        :suggestion
                        (format nil "指标 ~A 在轮次 ~D-~D 内累计 ~D 次，超过阈值 ~D；建议复核台账后缩范围重试"
                                kind (first recent) (car (last recent))
                                total threshold))
                  out)))))
    (nreverse out)))

(defun self-iteration-shadow-ledger-trend-query (&key (thresholds nil) (window 3) (records nil))
  "只读查询：从拒绝台账读取记录（:kind :reject），并合并可选 RECORDS
（用于注入失败/漂移样本），交给趋势预警聚合。返回预警列表；
不写盘、不改待合并队列，异常全部吸收。"
  (let* ((path (self-iteration-shadow-merge-reject-ledger-path))
         (lines nil)
         (entries nil))
    (when (probe-file path)
      (ignore-errors
        (with-open-file (s path :external-format :utf-8)
          (loop for line = (read-line s nil nil)
                while line
                do (push line lines)))))
    (dolist (line (nreverse lines))
      (let ((parsed (self-iteration-shadow-merge-reject-ledger-parse line)))
        (when parsed
          (push (list :round (getf parsed :round) :kind :reject) entries))))
    (dolist (entry (if (listp records) records nil))
      (when (listp entry)
        (push entry entries)))
    (self-iteration-shadow-ledger-trend-warning
     (nreverse entries) :thresholds thresholds :window window)))

(defun self-iteration-shadow-can-merge-p (&key force-now)
  "判断当前是否可以将待合并改动写入主工作区：
1. 主任务绝对不能正在运行（*self-iteration-main-busy* 必须为 nil）；
2. 用户不能正在输入框内打字（*cli-user-typing-p* 必须为 nil）；
3. 无待处理的热重载错误；
4. FORCE-NOW 为真（如主任务刚结束的 self-iteration-end-task 回调）时无需等待额外空闲秒数。"
  (and (not (and (boundp '*self-iteration-main-busy*) *self-iteration-main-busy*))
       (not (and (boundp '*cli-user-typing-p*) *cli-user-typing-p*))
       (not (and (boundp '*pending-lisp-reload-errors*) *pending-lisp-reload-errors*))
       (or force-now
           (>= (self-iteration-idle-seconds-now)
               *self-iteration-shadow-merge-idle-seconds*))))

(defun self-iteration-shadow-merge (pending &key force-now)
  "把验证通过的克隆改动合并回主版本；失败立即用原始内容回滚。
返回 t（已合并）/ :deferred（主任务进行中或用户正在输入，推迟合并）/ :rejected（热重载失败已回滚）/ :conflict（主文件在验证期间被改动，未写入任何文件）。"
  (if (not (self-iteration-shadow-can-merge-p :force-now force-now))
      (progn
        (setf *self-iteration-shadow-state* :pending-merge)
        :deferred)
      (with-self-iteration-silent-io
        (setf *self-iteration-shadow-state* :merging)
        (let* ((dir (self-iteration-safe-plist-get pending :dir))
               ;; 挂起项可能被外部路径写成奇数长度 plist 或混入非 cons 条目：
               ;; 先统一处理形状，畸形容器一律整批拒绝，避免半合并或空合并被记成功。
               (raw-files (self-iteration-safe-plist-get pending :files))
               (files (and (listp raw-files)
                           (ignore-errors
                             (remove-if-not
                              (lambda (pair)
                                (and (consp pair)
                                     (stringp (car pair))
                                     (or (null (cdr pair))
                                         (stringp (cdr pair)))))
                              raw-files))))
               (malformed (or (not (listp raw-files))
                              (null files)
                              (not (ignore-errors
                                     (= (length files) (length raw-files))))))
               (ok t)
               (conflict nil))
          (when malformed
            (ignore-errors
              (uiop:delete-directory-tree
               (uiop:ensure-directory-pathname dir) :validate t))
            (setf *self-iteration-pending-merge* nil
                  *self-iteration-shadow-state* :rejected)
            (self-iteration-append-log
             (format nil "## ~A · 合并拒绝（挂起批次形状非法）~%- 真实仓库零写入~%"
                     (self-iteration-timestamp)))
            (return-from self-iteration-shadow-merge :rejected))
          ;; 合并门禁：先做只读可逆性预演，不可逆则整批拒绝，保证真实仓库零写入。
          (let ((audit (self-iteration-shadow-merge-gate-audit files)))
            (unless (getf audit :reversible)
              (ignore-errors (uiop:delete-directory-tree
                              (uiop:ensure-directory-pathname dir) :validate t))
              (setf *self-iteration-pending-merge* nil
                    *self-iteration-shadow-state* :rejected)
              (self-iteration-append-log
               (format nil "## ~A · 合并拒绝（不可逆）~%- 首个不可逆原因: ~A~%- 待合并文件数: ~D~%- 拒绝指纹: ~A~%- 真实仓库零写入~%"
                       (self-iteration-timestamp) (getf audit :reason)
                       (getf audit :count) (getf audit :fingerprint)))
              (self-iteration-shadow-record-merge-rejection
               files (getf audit :reason)
               :round (if (boundp '*self-iteration-cycles*)
                          *self-iteration-cycles*
                          0))
              (return-from self-iteration-shadow-merge :rejected)))
          ;; 合并前冲突检测：克隆建立后主文件若被其它路径改动，直接覆盖会静默丢失改动。
          (dolist (pair files)
            (let* ((rel (car pair))
                   (cur (ignore-errors
                          (uiop:read-file-string
                           (native-file-pathname (resolve-path rel))
                           :external-format :utf-8))))
              ;; 原始内容为 nil 表示克隆中新建的文件：若主工作区此刻已存在同名文件，
              ;; 覆盖会在回滚时误删真实文件，同样按冲突处理并整批放弃。
              (when (if (stringp (cdr pair))
                        (not (equal cur (cdr pair)))
                        (and (stringp rel)
                             (ignore-errors
                               (uiop:file-exists-p
                                (native-file-pathname (resolve-path rel))))))
                (setf conflict (or conflict rel)))))
          (when conflict
            (ignore-errors (uiop:delete-directory-tree
                            (uiop:ensure-directory-pathname dir) :validate t))
            (setf *self-iteration-pending-merge* nil
                  *self-iteration-shadow-state* :rejected)
            (self-iteration-append-log
             (format nil "## ~A · 合并冲突（~A）~%- 主文件在验证期间被改动: ~A~%- 已放弃本次合并，未写入任何文件~%"
                     (self-iteration-timestamp) (or (getf pending :reason) "空闲") conflict))
            (return-from self-iteration-shadow-merge :conflict))
          (dolist (pair files)
            (let* ((rel (car pair))
                   (src (format nil "~A/~A" dir rel))
                   (text (ignore-errors
                           (uiop:read-file-string (native-file-pathname src)
                                                  :external-format :utf-8))))
              (unless (and text (myagent-atomic-write (resolve-path rel) text))
                (setf ok nil))))
          ;; 写盘阶段也可能只成功一部分：不能留下「A 文件已改、B 文件未改」的半合并状态。
          ;; 用克隆建立前记录的原始内容回滚本次涉及的所有文件，保证要么全合并、要么全不变。
          (unless ok
            (dolist (pair files)
              (let ((orig (cdr pair)))
                (cond
                  ((and (stringp orig) (stringp (car pair)))
                   (ignore-errors
                     (myagent-atomic-write (resolve-path (car pair)) orig)))
                  ((and (null orig) (stringp (car pair)))
                   ;; 原始内容为 nil 表示克隆中新建的文件，回滚需删除，避免半合并残留。
                   (ignore-errors
                     (delete-file (resolve-path (car pair)))))))))
          (when ok
            (dolist (pair files)
              (let ((rel (car pair)))
                (multiple-value-bind (rok rmsg rolled)
                    (if (and (>= (length rel) 5)
                             (string-equal ".lisp" (subseq rel (- (length rel) 5))))
                        (hot-reload-lisp-file (resolve-path rel))
                        (values t "非 Lisp 文件，跳过热重载" nil))
                  (declare (ignore rmsg rolled))
                  (unless rok
                    (setf ok nil))))))
          (if ok
              (when (fboundp 'commit-verified-lisp-backups)
                (ignore-errors (funcall 'commit-verified-lisp-backups)))
              (dolist (pair files)
                (let ((rel (car pair))
                      (orig (cdr pair)))
                  ;; 与写盘失败回滚保持一致：nil 基线表示克隆里新建的文件，
                  ;; 热重载失败回滚时必须删除，否则真实仓库会残留半合并文件。
                  (cond
                    ((and (stringp orig) (stringp rel))
                     (ignore-errors (myagent-atomic-write (resolve-path rel) orig)))
                    ((and (null orig) (stringp rel))
                     (ignore-errors (delete-file (resolve-path rel)))))
                  (when (and (stringp rel)
                             (>= (length rel) 5)
                             (string-equal ".lisp" (subseq rel (- (length rel) 5))))
                    (multiple-value-bind (reload-ok reload-msg)
                        (ignore-errors (hot-reload-lisp-file (resolve-path rel)))
                      (unless reload-ok
                        (ignore-errors
                          (self-iteration-append-log
                           (format nil "## ~A · 回滚后热重载失败~%- 文件: ~A~%- 原因: ~A~%"
                                   (self-iteration-timestamp) rel
                                   (or reload-msg "未知"))))))))))
          (ignore-errors (uiop:delete-directory-tree
                          (uiop:ensure-directory-pathname dir) :validate t))
          (setf *self-iteration-pending-merge* nil
                *self-iteration-shadow-state* (if ok :idle :rejected))
          (if ok t :rejected)))))

(defun self-iteration-shadow-record-merged! (pending)
  "合并成功后统一写入日志、更新最近改动摘要，并向主线程推送顶格提示（含发现了什么、更新了什么）。"
  (let* ((parsed (getf pending :parsed))
         (changed (getf pending :changed))
         (reason (or (getf pending :reason) "空闲"))
         (finding (getf parsed :finding))
         (suggestion (getf parsed :suggestion))
         (update-desc (format nil "已合并 ~{~A~^, ~}~@[（~A）~]"
                              changed
                              (and (stringp suggestion)
                                   (plusp (length (trim-whitespace suggestion)))
                                   (self-iteration-truncate (trim-whitespace suggestion) 42)))))
    ;; 状态栏的「最近更新」与 CLI 提示同一口径：只显示做了什么，
    ;; 不显示「已合并 + 文件清单」；完整文件列表仍保留在日志与 recent-edits 里。
    (setf *self-iteration-last-finding* finding
          *self-iteration-last-update*
          (let ((clean (and (fboundp 'self-iteration-notice-action-text)
                            (ignore-errors
                              (self-iteration-notice-action-text update-desc)))))
            (if (and (stringp clean) (plusp (length (trim-whitespace clean))))
                (trim-whitespace clean)
                update-desc)))
    (push (format nil "~{~A~^,~}: ~A" changed (self-iteration-cli-summary parsed))
          *self-iteration-recent-edits*)
    (when (> (length *self-iteration-recent-edits*) 6)
      (setf *self-iteration-recent-edits* (subseq *self-iteration-recent-edits* 0 6)))
    (self-iteration-append-log
     (self-iteration-format-entry finding
                                  (getf parsed :category)
                                  (getf parsed :priority)
                                  (format nil "~A（~A）" (or suggestion "") update-desc)
                                  (format nil "~A·已合并" reason)))
    (self-iteration-enqueue-notice
     (self-iteration-format-notice parsed update-desc))
    t))

(defun self-iteration-shadow-flush-pending-merge (&key force-now)
  "尝试合并当前挂起的 *self-iteration-pending-merge*（供主任务结束钩子与后台心跳调用）。"
  (let ((pending *self-iteration-pending-merge*))
    (when pending
      (let ((res (self-iteration-shadow-merge pending :force-now force-now)))
        (cond
          ((eq res t)
           (self-iteration-shadow-record-merged! pending)
           t)
          ((eq res :rejected)
             (self-iteration-enqueue-notice
              (format nil "~A；这次改动没通过热重载校验，已安全回滚"
                      (self-iteration-cli-summary (getf pending :parsed))))
             ;; 失败即丢弃挂起项：同一批 edits 已确定无法合并，保留只会让心跳反复重试并重复提示。
             ;; 仅在仍指向本次 pending 时清空，避免误删合并期间新写入的挂起项。
             (when (eq *self-iteration-pending-merge* pending)
               (setf *self-iteration-pending-merge* nil))
           :rejected)
          ((eq res :conflict)
           (self-iteration-enqueue-notice
            (format nil "~A；验证期间主文件被改动，已放弃本次合并以免覆盖"
                    (self-iteration-cli-summary (getf pending :parsed))))
           (when (eq *self-iteration-pending-merge* pending)
             (setf *self-iteration-pending-merge* nil))
           :rejected)
          (t :deferred))))))

;;; ── 单轮影子迭代主流程 ───────────────────────────────

(defun run-self-iteration-shadow-cycle (&key (reason "空闲") (force nil))
  "影子迭代一轮：只读工具探查源码 -> 分析决策 -> 克隆并应用改动 -> 独立 SBCL 编译与全量加载验证 -> 主任务结束后合并。"
  (when (and *self-iteration-busy* (not force))
    (return-from run-self-iteration-shadow-cycle
      (list :ok nil :message "已有一次自省正在后台进行中")))
  ;; 每轮真正开始时才翻转探索轮 / 巡检轮：仅查看状态或渲染 facts 不会改变节奏。
  (ignore-errors (funcall 'self-iteration-begin-cycle!))
  (setf *self-iteration-busy* t
        *self-iteration-shadow-state* :inspecting)
  (unwind-protect
       (handler-case
           (with-self-iteration-silent-io
             (ignore-errors (self-iteration-shadow-cleanup))
             (let* ((facts (self-iteration-facts-string))
                    (parsed (self-iteration-shadow-consult-with-retry facts))
                    (edits (and parsed (self-iteration-shadow-normalize-edits parsed)))
                    (action (and parsed (string-downcase (or (getf parsed :action) "")))))
               (cond
                 ;; 1. 模型未返回有效 JSON：计入连续失败，达到阈值后进入冷却
                 ((null parsed)
                  (let* ((raw (and (boundp '*self-iteration-shadow-last-raw-answer*)
                           *self-iteration-shadow-last-raw-answer*))
                 (blank (or (not (stringp raw))
                            (zerop (length (trim-whitespace raw)))))
                 (reason-text (if (fboundp 'self-iteration-shadow-classify-json-failure)
                                  (self-iteration-shadow-classify-json-failure raw)
                                  "模型未返回有效 JSON"))
                 (kind (if blank :network :json))
                 (fails (self-iteration-record-failure! reason-text :kind kind)))
                    (setf *self-iteration-shadow-state* :rejected)
                    (self-iteration-append-log
                     (format nil "## ~A · 自省失败（~A）~%- 原因: ~A~%- 连续失败: ~D 次~%"
                             (self-iteration-timestamp) reason
                             (or (first *self-iteration-error-log*)
                                 (self-iteration-shadow-classify-json-failure *self-iteration-shadow-last-raw-answer*))
                             fails))
                    (list :ok nil :message "自省未获得有效 JSON 结论")))

                 ;; 2. 无需改动（action=none 或无明显改进点且无 edits）：消费信号，仅当有实际发现时才写日志/推提示，避免无改动巡检刷屏
                 ((or (string= action "none")
                      (and (null edits)
                           (or (search "暂无明显改进点" (or (getf parsed :finding) ""))
                               (string= action "log_only"))))
                  (incf *self-iteration-cycles*)
                  (self-iteration-record-cycle!)
                  (self-iteration-record-success!)
                  (self-iteration-consume-signals!)
                  (setf *self-iteration-shadow-state* :idle
                        *self-iteration-last-finding* (getf parsed :finding)
                        *self-iteration-last-update* "巡检正常，无需改动代码")
                  (when (and (string= action "log_only")
                             (not (search "暂无明显改进点" (or (getf parsed :finding) ""))))
                    (self-iteration-append-log
                     (self-iteration-format-entry (getf parsed :finding)
                                                  (getf parsed :category)
                                                  (getf parsed :priority)
                                                  (or (and (plusp (length (trim-whitespace (or (getf parsed :suggestion) ""))))
                                                           (getf parsed :suggestion))
                                                      "仅记录发现，未改代码")
                                                  (format nil "~A·仅记录" reason)))
                    (when (member (string-downcase (format nil "~A" (getf parsed :priority)))
                                  '("medium" "high") :test #'string=)
                      (self-iteration-append-backlog (getf parsed :finding)
                                                     (getf parsed :suggestion)))
                    (self-iteration-enqueue-notice
                     (self-iteration-format-notice parsed "仅记录发现，未改代码")))
                  (list :ok t
                        :finding (getf parsed :finding)
                        :update "巡检正常，无需改动代码"
                        :suggestion (getf parsed :suggestion)
                        :category (getf parsed :category)
                        :priority (getf parsed :priority)
                        :message "自省完成（当前代码状态良好，无需改动）"))

                 ;; 3. 给出了代码改动 edits：创建影子克隆 -> 应用改动 -> 独立 SBCL 编译+全量加载验证
                 ((and edits
                       (<= (length (remove-duplicates
                                    (remove nil
                                            (mapcar (lambda (e)
                                                      (self-iteration-safe-plist-get e :file))
                                                    edits))
                                    :test #'string=))
                           *self-iteration-shadow-max-files*))
                  (setf *self-iteration-shadow-state* :building)
                  (let* ((precheck (self-iteration-shadow-precheck-edits edits))
                         (base-contents
                           (unless precheck
                             (self-iteration-shadow-snapshot-originals edits)))
                         (dir (self-iteration-shadow-create))
                         (changed (and (not precheck)
                                       base-contents
                                       (self-iteration-shadow-apply-edits dir edits))))
                    (cond
                      ((null changed)
                       (ignore-errors (uiop:delete-directory-tree
                                       (uiop:ensure-directory-pathname dir) :validate t))
                       (self-iteration-record-failure!
                        (cond
                          (precheck (format nil "edits 预检未通过: ~A" precheck))
                          ((null base-contents)
                           "无法读取目标文件原始内容（基线缺失），已整批放弃")
                          (t "edits 无法精确匹配原文或违反文件安全边界")))
                       (setf *self-iteration-shadow-state* :rejected)
                       (list :ok nil
                             :finding (getf parsed :finding)
                             :message "建议改动未能精确匹配源码或违反包头结构，已丢弃克隆"))
                      (t
                       (setf *self-iteration-shadow-state* :verifying)
                       (if (not (self-iteration-shadow-verify dir changed))
                           (progn
                             (ignore-errors (uiop:delete-directory-tree
                                             (uiop:ensure-directory-pathname dir) :validate t))
                             (self-iteration-record-failure! "独立 SBCL 编译或全量加载验证未通过")
                             (setf *self-iteration-shadow-state* :rejected)
                             (list :ok nil
                                   :finding (getf parsed :finding)
                                   :message "克隆在独立 SBCL 中验证未通过，已安全丢弃"))
                           (let ((orig-files
                                   (mapcar (lambda (rel)
                                             (cons rel
                                                   (cdr (assoc rel base-contents :test #'string=))))
                                           changed)))
                             (incf *self-iteration-cycles*)
                             (self-iteration-record-cycle!)
                             (self-iteration-record-success!)
                             (self-iteration-consume-signals!)
                             (setf *self-iteration-pending-merge*
                                   (list :dir dir
                                         :files orig-files
                                         :changed changed
                                         :parsed parsed
                                         :reason reason))
                             (let ((merged (self-iteration-shadow-flush-pending-merge :force-now force)))
                               (cond
                                 ((eq merged t)
                                  (list :ok t
                                        :finding (getf parsed :finding)
                                        :update *self-iteration-last-update*
                                        :suggestion (getf parsed :suggestion)
                                        :category (getf parsed :category)
                                        :priority (getf parsed :priority)
                                        :message (format nil "自省完成并已合并: ~{~A~^, ~}" changed)))
                                 ((eq merged :deferred)
                                  (setf *self-iteration-last-finding* (getf parsed :finding)
                                        *self-iteration-last-update*
                                        (format nil "已验证 ~{~A~^, ~}（等待主任务结束后合并）" changed))
                                  (list :ok t
                                        :finding (getf parsed :finding)
                                        :update *self-iteration-last-update*
                                        :suggestion (getf parsed :suggestion)
                                        :category (getf parsed :category)
                                        :priority (getf parsed :priority)
                                        :message "克隆已通过独立 SBCL 验证，将在主任务结束后自动合并"))
                                 (t
                                  (list :ok nil
                                        :finding (getf parsed :finding)
                                        :message "合并热重载未通过，已安全回滚"))))))))))

                 (t
                  (self-iteration-record-failure! "edits 数量超出限制或格式无效")
                  (setf *self-iteration-shadow-state* :rejected)
                  (list :ok nil :message "建议改动文件数超限或格式无效")))))
         (serious-condition (e)
           (self-iteration-record-failure! (format nil "~A" e) :kind :code)
           (setf *self-iteration-shadow-state* :rejected)
           (list :ok nil :message (format nil "影子迭代异常: ~A" e))))
    (setf *self-iteration-busy* nil)))

;;; ── 后台调度条件与心跳 ───────────────────────────────

(defun self-iteration-shadow-due-p ()
  "判断当前是否应当发起新一轮后台影子自省：
只要用户没有在执行前台主任务（*self-iteration-main-busy* 为 nil）、没有正在输入框打字、
无待合并项、且满足冷却/配额/空闲/最小间隔条件，即触发。"
  (and *self-iteration-enabled*
       *self-iteration-shadow-enabled*
       (not *self-iteration-busy*)
       (not *self-iteration-main-busy*)
       (not *cli-user-typing-p*)
       (null *self-iteration-pending-merge*)
       (self-iteration-cooldown-ok-p)
       (self-iteration-quota-ok-p)
       (>= (self-iteration-idle-seconds-now) *self-iteration-idle-seconds*)
       (or (null *self-iteration-last-cycle*)
           (>= (- (get-universal-time) *self-iteration-last-cycle*)
               *self-iteration-interval-seconds*))
       (self-iteration-api-key-available-p)))

(defun self-iteration-shadow-tick ()
  "后台心跳：
1. 若存在已验证完成的待合并改动（*self-iteration-pending-merge*），且当前主任务已结束，立即执行合并；
2. 否则若用户未在执行任务且满足触发条件，发起新一轮影子自省。"
  (cond
    (*self-iteration-pending-merge*
     (when (self-iteration-shadow-can-merge-p)
       (self-iteration-shadow-flush-pending-merge)))
    ((self-iteration-shadow-due-p)
     (run-self-iteration-shadow-cycle :reason "空闲"))
    (t nil)))

