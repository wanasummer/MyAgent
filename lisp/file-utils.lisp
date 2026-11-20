;;;; lisp/file-utils.lisp
;;;; 核心文件与目录读写工具（纯 Common Lisp + UIOP 实现）

(in-package :cl-user)

(defparameter *skip-dirs*
  '("node_modules" "bower_components" "jspm_packages" "vendor" ".pnpm" ".yarn"
    ".git" ".svn" ".hg"
    "dist" "build" "out" "target" ".next" ".nuxt" ".output"
    "__pycache__" ".cache" ".claude" ".myagent" ".turbo" ".eslintcache"
    "coverage" ".nyc_output")
  "递归遍历时自动跳过的巨型目录名。")

(defparameter *max-dir-entries* 800
  "单次目录遍历最大返回条目数。")

(defparameter *max-search-hits* 200
  "单次文件内文本搜索最大返回命中行数，防止常见词把上下文撑爆。")

(defparameter *max-search-line-chars* 400
  "单条命中行的最大保留字符数，避免压缩后的单行文件把上下文撑爆。")

(defun search-truncation-window-start (line start limit)
  "纯函数：计算命中行截断窗口的 0 基起点；行未超过 LIMIT 时返回 NIL。
truncate-search-line 与 search-line-truncation-offset 共用此实现，
避免两处公式各自演化导致诊断偏移与真实截断不一致。"
  (let* ((s (or line ""))
         (n (length s))
         (limit (max 1 limit)))
    (when (> n limit)
      (let ((match (and (integerp start) (<= 0 start) (< start n) start)))
        (if match
            (max 0 (min (- match (floor limit 3)) (- n limit)))
            0)))))

(defun truncate-search-line (line &key (start nil))
  "将匹配行截断到 *max-search-line-chars* 字符，并标注原始长度。
START 为匹配在 LINE 中的 0 基位置：长行命中落在前缀之外时改为以命中为中心
截取窗口，避免调用方看到命中却看不到关键字；START 为空时保持原前缀截断。"
  (let* ((s (or line ""))
         (n (length s))
         (limit (max 1 *max-search-line-chars*)))
    (if (<= n limit)
        s
        (let* ((window-start (search-truncation-window-start s start limit))
               (window (subseq s window-start (+ window-start limit)))
               (prefix (if (> window-start 0) "… " ""))
               (suffix (if (< (+ window-start limit) n) " …" "")))
          (format nil "~A~A~A（已截断，原行 ~D 字符）"
                  prefix window suffix n)))))

(defun search-line-truncation-offset (line &key (start nil))
  "返回命中行会被 truncate-search-line 截断时窗口起点的 0 基偏移；未截断返回 nil。
纯函数，只读参数，不改变搜索返回数组。"
  (let* ((s (or line ""))
         (n (length s))
         (limit (max 1 *max-search-line-chars*)))
    (search-truncation-window-start s start limit)))

(defun skip-dir-p (dirname)
  (member dirname *skip-dirs* :test #'string=))

(defun normalize-slashes (path-str)
  "将路径中的反斜杠统一为正斜杠（只做统一，不转换为系统原生分隔符）。"
  (substitute #\/ #\\ path-str))

(defun resolve-path (path-str)
  "展开 ~ 波浪号并将路径解析为绝对路径字符串。"
  ;; 入参可能来自 JSON 层（nil / :null / 数字），先确认是字符串再取长度，否则统一回退为当前目录；
  ;; pathname 入参先转 namestring，避免被当成非法值回退到 cwd，与 read-file-text 的 pathname 支持保持一致。
  (let* ((path-str (if (pathnamep path-str)
                       (or (ignore-errors (uiop:native-namestring path-str))
                           path-str)
                       path-str))
         (raw (if (and (stringp path-str)
                       (> (length (trim-whitespace path-str)) 0))
                  (trim-whitespace path-str)
                  "."))
         (expanded
           (cond
             ((string= raw "~")
              (get-user-home-dir))
             ((and (>= (length raw) 2)
                   (char= (char raw 0) #\~)
                   (member (char raw 1) '(#\/ #\\)))
              (format nil "~A/~A" (get-user-home-dir) (subseq raw 2)))
             (t raw)))
         (norm (normalize-slashes expanded)))
    ;; 判断是否已经是绝对路径（Windows 盘符 C:/ 或 / 开头）
    (if (or (and (>= (length norm) 2)
                 (alpha-char-p (char norm 0))
                 (char= (char norm 1) #\:))
            (and (>= (length norm) 1)
                 (char= (char norm 0) #\/)))
        (let ((trimmed (string-right-trim "/" norm)))
          (cond
            ;; 根目录（"/" 或 "///"）修剪后为空串，必须还原为 "/"，否则会被后续 resolve-path 当成相对路径落到 cwd
            ((zerop (length trimmed)) "/")
            ((and (= (length trimmed) 2) (char= (char trimmed 1) #\:))
             (format nil "~A/" trimmed))
            (t trimmed)))
        ;; 相对路径：相对于当前工作目录
        (let ((cwd (string-right-trim "/\\" (normalize-slashes (namestring (uiop:getcwd))))))
          (if (string= norm ".")
              cwd
              (format nil "~A/~A" cwd (let ((rel norm))
                                        (loop while (and (>= (length rel) 2)
                                                         (char= (char rel 0) #\.)
                                                         (char= (char rel 1) #\/))
                                              do (setf rel (subseq rel 2)))
                                        rel)))))))

(defun native-dir-pathname (dir-str)
  "将目录路径字符串转为以分隔符结尾的 native pathname。"
  (let ((clean (string-right-trim "/\\" (resolve-path dir-str))))
    (uiop:ensure-directory-pathname
     (uiop:parse-native-namestring
      (cond ((zerop (length clean)) "/")
            ((and (= (length clean) 2)
                  (char= (char clean 1) #\:))
             (format nil "~A/" clean))
            (t clean))))))

(defun native-file-pathname (file-str)
  "将文件路径字符串转为 native pathname。"
  (uiop:parse-native-namestring (resolve-path file-str)))

(defun format-universal-time (utime)
  "将 universal-time 格式化为本地时区的 ISO-8601 风格字符串；非数值、非正值或无法解码的值统一返回 unknown，避免格式化路径抛出类型错误。"
  (if (and (realp utime) (> utime 0))
      (handler-case
          (multiple-value-bind (sec min hour day month year)
              (decode-universal-time (if (integerp utime) utime (floor utime)))
            (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D"
                    year month day hour min sec))
        (error () "unknown"))
      "unknown"))

(defun format-file-size (bytes)
  "格式化字节数为可读大小。"
  (let ((units '("B" "KB" "MB" "GB" "TB"))
        (size (coerce (if (realp bytes) bytes 0) 'double-float))
        (idx 0))
    (loop while (and (>= size 1024.0d0) (< idx (1- (length units))))
          do (setf size (/ size 1024.0d0))
             (incf idx))
    (if (zerop idx)
        (format nil "~D B" (round size))
        (format nil "~,2F ~A" size (nth idx units)))))

(defun safe-file-size (pathname)
  "安全获取文件字节大小。"
  (ignore-errors
    (with-open-file (in pathname :direction :input :element-type '(unsigned-byte 8))
      (file-length in))))

(defun pathname-basename (p)
  "获取文件或目录的基本名称。"
  (let* ((ns (string-right-trim "/\\" (normalize-slashes (uiop:native-namestring p))))
         (pos (position #\/ ns :from-end t)))
    (if pos
        (subseq ns (1+ pos))
        ns)))

(defun pathname-extension (filename)
  "获取文件扩展名（包含点号，如 .lisp）。
FILENAME 非字符串时统一返回 :null：目录列举里 pathname-basename 遇到异常路径名可能返回 NIL，
若不拦截，POSITION 会抛类型错误并中断整轮 list_directory。"
  (if (stringp filename)
      (let ((pos (position #\. filename :from-end t)))
        (if (and pos (> pos 0))
            (subseq filename pos)
            :null))
      :null))

;;; ── 1. 列出目录 (list_directory) ─────────────────────

(defun normalize-list-depth-limit (max-depth)
  "纯函数：把 max-depth 入参归一为非负整数或 NIL。
JSON 层可能给出字符串 \"2\"、负数或非数值；直接参与 (> depth 0) 与
(1- depth) 会抛类型错误，这里统一吸收为安全深度上限。"
  (cond
    ((null max-depth) nil)
    ((integerp max-depth) (max 0 max-depth))
    ((realp max-depth) (max 0 (floor max-depth)))
    ((stringp max-depth)
     (let ((s (trim-whitespace max-depth)))
       (when (> (length s) 0)
         (handler-case
             (max 0 (parse-integer s))
           (error () nil)))))
    (t nil)))

(defun list-directory-entries (dir-path &key (recursive nil) (max-depth nil))
  "列出目录内容，支持递归、深度限制与跳过巨型目录。
目录入参非字符串或空白时直接报错：resolve-path 会把 nil / 空串回退到当前
工作目录，不拦截就会把整个 cwd 当成用户请求的目录返回假成功。"
  (unless (and (stringp dir-path)
               (> (length (trim-whitespace dir-path)) 0))
    (error "目录参数为空或类型不支持: ~S" dir-path))
  ;; maxDepth 来自 JSON，先归一类型，避免后续深度比较与递减抛类型错误
  (setf max-depth (normalize-list-depth-limit max-depth))
  (let ((results nil)
        (count 0))
    (labels ((walk (current-dir depth)
               (when (fboundp 'note-worker-progress)
                 (funcall 'note-worker-progress))
               (when (>= count *max-dir-entries*)
                 (return-from walk))
               (let ((dir-pn (ignore-errors (native-dir-pathname current-dir))))
                 (when (and dir-pn (uiop:directory-exists-p dir-pn))
                   ;; 子目录
                   (let ((subdirs (handler-case (uiop:subdirectories dir-pn)
                                    (error (e)
                                      (format *error-output*
                                              "  [目录告警] 子目录列举失败: ~A (~A)~%"
                                              (ignore-errors (uiop:native-namestring dir-pn)) e)
                                      nil))))
                     (dolist (sd subdirs)
                       (when (>= count *max-dir-entries*) (return))
                       (let* ((name (pathname-basename sd))
                              (full-path (string-right-trim "/\\" (uiop:native-namestring sd)))
                              (mtime (ignore-errors (file-write-date sd))))
                         (push (jobj "name" name
                                     "path" full-path
                                     "size" 0
                                     "isDirectory" t
                                     "modifiedTime" (format-universal-time mtime))
                               results)
                         (incf count)
                         (when (and recursive
                                    (not (skip-dir-p name))
                                    (or (null max-depth) (> depth 0)))
                           (walk full-path (if max-depth (1- depth) nil))))))
                   ;; 文件
                   (let ((files (handler-case (uiop:directory-files dir-pn)
                                  (error (e)
                                    (format *error-output*
                                            "  [目录告警] 文件列举失败: ~A (~A)~%"
                                            (ignore-errors (uiop:native-namestring dir-pn)) e)
                                    nil))))
                     (dolist (f files)
                       (when (>= count *max-dir-entries*) (return))
                       (let* ((name (pathname-basename f))
                              (full-path (uiop:native-namestring f))
                              (size (or (safe-file-size f) 0))
                              (mtime (ignore-errors (file-write-date f))))
                         (push (jobj "name" name
                                     "path" full-path
                                     "size" size
                                     "isDirectory" :false
                                     "extension" (pathname-extension name)
                                     "modifiedTime" (format-universal-time mtime))
                               results)
                         (incf count))))))))
      (let ((root-pn (native-dir-pathname dir-path)))
        (unless (uiop:directory-exists-p root-pn)
          (error "目录不存在: ~A" (resolve-path dir-path)))
        (walk (resolve-path dir-path) max-depth)))
    (when (>= count *max-dir-entries*)
      (format *error-output* "  [目录告警] 条目数达到上限 ~D，结果已截断: ~A~%"
              *max-dir-entries* (resolve-path dir-path)))
    (nreverse results)))

;;; ── 2. 读取文件 (read_file) ──────────────────────────

(defun utf8-invalid-byte-offset-in-vector (vec &key (start 0) (end (length vec)))
  "纯函数：扫描字节向量，返回首个非法 UTF-8 序列的起始偏移；全合法返回 NIL。
校验续字节范围、截断、超长编码（overlong）、代理区与超出 U+10FFFF 的起始字节，
与常见运行时的严格解码判定保持一致，让 byteOffset 钉在真实坏字节上。"
  (let ((i start))
    (loop while (< i end) do
      (let ((b (aref vec i)))
        (cond
          ((< b #x80) (incf i))
          ((<= #xC2 b #xDF)
           (if (and (< (1+ i) end)
                    (<= #x80 (aref vec (1+ i)) #xBF))
               (incf i 2)
               (return-from utf8-invalid-byte-offset-in-vector i)))
          ((<= #xE0 b #xEF)
           (if (and (< (+ i 2) end)
                    (let ((b1 (aref vec (1+ i))))
                      (cond ((= b #xE0) (<= #xA0 b1 #xBF))
                            ((= b #xED) (<= #x80 b1 #x9F))
                            (t (<= #x80 b1 #xBF))))
                    (<= #x80 (aref vec (+ i 2)) #xBF))
               (incf i 3)
               (return-from utf8-invalid-byte-offset-in-vector i)))
          ((<= #xF0 b #xF4)
           (if (and (< (+ i 3) end)
                    (let ((b1 (aref vec (1+ i))))
                      (cond ((= b #xF0) (<= #x90 b1 #xBF))
                            ((= b #xF4) (<= #x80 b1 #x8F))
                            (t (<= #x80 b1 #xBF))))
                    (<= #x80 (aref vec (+ i 2)) #xBF)
                    (<= #x80 (aref vec (+ i 3)) #xBF))
               (incf i 4)
               (return-from utf8-invalid-byte-offset-in-vector i)))
          (t (return-from utf8-invalid-byte-offset-in-vector i)))))
    nil))

;;; ── UTF-8 坏字节归类与上下文取证（纯函数，只读）──────────

(defun utf8-hex-context (vec offset &key (start 0) (end (length vec)) (radius 8))
  "纯函数：返回坏字节前后各 radius 字节的十六进制片段，坏字节用方括号标注。"
  (let* ((lo (max start (- offset radius)))
         (hi (min end (+ offset radius 1)))
         (parts '()))
    (loop for i from lo below hi do
      (push (if (= i offset)
                (format nil "[~2,'0X]" (aref vec i))
                (format nil "~2,'0X" (aref vec i)))
            parts))
    (format nil "~{~A~^ ~}" (nreverse parts))))

(defun utf8-invalid-byte-kind-in-vector (vec &key (start 0) (end (length vec)))
  "纯函数：返回首个坏字节的偏移、归类与十六进制上下文；全合法返回 NIL。"
  (let ((off (utf8-invalid-byte-offset-in-vector vec :start start :end end)))
    (when off
      (let* ((b (aref vec off))
             (b1 (and (< (1+ off) end) (aref vec (1+ off))))
             (b2 (and (< (+ off 2) end) (aref vec (+ off 2))))
             (b3 (and (< (+ off 3) end) (aref vec (+ off 3))))
             (kind
              (cond
                ((<= #xC2 b #xDF)
                 (if (null b1) :truncated :invalid-continuation))
                ((<= #xE0 b #xEF)
                 (cond ((null b1) :truncated)
                       ((and (= b #xE0) (< b1 #xA0)) :overlong)
                       ((and (= b #xED) (> b1 #x9F)) :surrogate)
                       ((not (<= #x80 b1 #xBF)) :invalid-continuation)
                       ((null b2) :truncated)
                       ((not (<= #x80 b2 #xBF)) :invalid-continuation)
                       (t :invalid-continuation)))
                ((<= #xF0 b #xF4)
                 (cond ((null b1) :truncated)
                       ((and (= b #xF0) (< b1 #x90)) :overlong)
                       ((and (= b #xF4) (> b1 #x8F)) :out-of-range)
                       ((not (<= #x80 b1 #xBF)) :invalid-continuation)
                       ((null b2) :truncated)
                       ((not (<= #x80 b2 #xBF)) :invalid-continuation)
                       ((null b3) :truncated)
                       ((not (<= #x80 b3 #xBF)) :invalid-continuation)
                       (t :invalid-continuation)))
                (t :invalid-start))))
        (values off kind (utf8-hex-context vec off :start start :end end))))))

(defun utf8-repair-suggestions (vec &key (start 0) (end (length vec)))
  "纯函数：基于坏字节归类生成最小修复候选；全合法或入参非向量返回 NIL。
每条候选为 plist：:action（:pad-missing / :drop-sequence / :replace-sequence）、
:kind、:offset 与 :bytes（候选补出或消耗的字节数），只读不写盘。"
  (when (and (vectorp vec) (<= 0 start end (length vec)))
    (multiple-value-bind (off kind)
        (utf8-invalid-byte-kind-in-vector vec :start start :end end)
      (when off
        (let* ((b (aref vec off))
               (seq-len (cond ((<= #xC2 b #xDF) 2)
                              ((<= #xE0 b #xEF) 3)
                              ((<= #xF0 b #xF4) 4)
                              (t 1)))
               (remaining (- end off))
               (out '()))
          (when (and (eq kind :truncated) (plusp (- seq-len remaining)))
            (push (list :action :pad-missing :kind kind :offset off
                        :bytes (- seq-len remaining))
                  out))
          (push (list :action :drop-sequence :kind kind :offset off :bytes seq-len) out)
          (push (list :action :replace-sequence :kind kind :offset off :bytes 3) out)
          (nreverse out))))))

(defun utf8-repair-hints (pn &key (limit 65536))
  "只读探针：返回首个坏字节的修复候选列表；全合法或读取失败返回 NIL，不写盘。"
  (handler-case
      (with-open-file (in pn :direction :input :element-type '(unsigned-byte 8))
        (let ((buf (make-array limit :element-type '(unsigned-byte 8))))
          (utf8-repair-suggestions buf :end (read-sequence buf in))))
    (error () nil)))

(defun utf8-repair-suggestion-self-check ()
  "加载期只读自检：三类坏字节各给出候选与偏移，合法边界返回 NIL；仅打印失败项。"
  (let ((cases (list (list "overlong" (vector #xE0 #x80 #x80) :overlong)
                     (list "surrogate" (vector #xED #xA0 #x80) :surrogate)
                     (list "truncated" (vector #xE4 #xBD) :truncated)
                     (list "legal" (vector #xC3 #xA9) nil))))
    (dolist (c cases)
      (let ((got (utf8-repair-suggestions (second c))))
        (cond
          ((null (third c))
           (when got
             (format *error-output* "  [utf8修复建议探针失败] ~A 期望 NIL 实际 ~S~%" (first c) got)))
          ((not (and got
                     (eq (getf (first got) :kind) (third c))
                     (= 0 (getf (first got) :offset))
                     (find :drop-sequence got :key (lambda (x) (getf x :action)))
                     (find :replace-sequence got :key (lambda (x) (getf x :action)))
                     (or (not (eq (third c) :truncated))
                         (find :pad-missing got :key (lambda (x) (getf x :action))))))
           (format *error-output* "  [utf8修复建议探针失败] ~A 期望 ~S 实际 ~S~%" (first c) (third c) got))))))
  t)

(utf8-repair-suggestion-self-check)

(defun utf8-bytes-fnv1a (vec &key (start 0) (end (length vec)))
  "纯函数：FNV-1a 32 位哈希，仅用于预览前后比对。"
  (let ((h #x811C9DC5))
    (loop for i from start below end
          do (setf h (logand #xFFFFFFFF
                             (* (logxor h (aref vec i)) #x01000193))))
    h))

(defun utf8-apply-repair-candidate (vec candidate)
  "纯函数：按候选返回修复后的新字节向量，不修改原向量。"
  (let* ((off (getf candidate :offset))
         (n (getf candidate :bytes))
         (len (length vec))
         (action (getf candidate :action)))
    (cond
      ((eq action :drop-sequence)
       (concatenate '(vector (unsigned-byte 8))
                    (subseq vec 0 off)
                    (subseq vec (min len (+ off n)) len)))
      ((eq action :replace-sequence)
       (concatenate '(vector (unsigned-byte 8))
                    (subseq vec 0 off)
                    (vector #xEF #xBF #xBD)
                    (subseq vec (min len (+ off n)) len)))
      ((eq action :pad-missing)
       (concatenate '(vector (unsigned-byte 8))
                    vec
                    (make-array n :element-type '(unsigned-byte 8)
                                  :initial-element #x80)))
      (t nil))))

(defun utf8-first-diff-offset (a b)
  "纯函数：返回两字节向量的首个差异偏移；完全相同返回 NIL。"
  (let ((n (min (length a) (length b))))
    (loop for i from 0 below n
          when (/= (aref a i) (aref b i)) return i
          finally (return (if (= (length a) (length b)) nil n)))))

(defun utf8-repair-preview (vec &key (action :drop-sequence) (start 0) (end (length vec)))
  "纯函数：在内存中应用一个修复候选，返回前后哈希与首差异偏移；合法或无候选返回 NIL。"
  (when (and (vectorp vec) (<= 0 start end (length vec)))
    (let* ((cands (utf8-repair-suggestions vec :start start :end end))
           (cand (find action cands :key (lambda (c) (getf c :action)))))
      (when cand
        (let ((fixed (utf8-apply-repair-candidate vec cand)))
          (when fixed
            (list :action action
                  :offset (getf cand :offset)
                  :before-length (length vec)
                  :after-length (length fixed)
                  :before-hash (utf8-bytes-fnv1a vec)
                  :after-hash (utf8-bytes-fnv1a fixed)
                  :first-diff-offset (utf8-first-diff-offset vec fixed)
                  :changed (not (equalp vec fixed)))))))))

(defun utf8-repair-preview-self-check ()
  "加载期只读自检：overlong 删序列后哈希变化且首差异为 0，合法输入返回 NIL。"
  (let* ((bad (vector #xE0 #x80 #x80))
         (p (utf8-repair-preview bad :action :drop-sequence))
         (legal (vector #xC3 #xA9)))
    (cond
      ((null p)
       (format *error-output* "  [utf8补丁预览探针失败] overlong 期望预览 实际 NIL~%"))
      ((not (and (/= (getf p :before-hash) (getf p :after-hash))
                 (= 0 (getf p :first-diff-offset))
                 (getf p :changed)))
       (format *error-output* "  [utf8补丁预览探针失败] overlong 实际 ~S~%" p)))
    (when (utf8-repair-preview legal :action :drop-sequence)
      (format *error-output* "  [utf8补丁预览探针失败] 合法输入期望 NIL~%"))
    t))

(utf8-repair-preview-self-check)

(defun utf8-repair-proof-to-temp (pn &key (action :drop-sequence) (limit 65536) (confirm nil))
  "受控落盘验证：只写系统临时目录，绝不覆盖目标文件。confirm 为 NIL 时仅返回预览；
confirm 非 NIL 时写入临时文件并复核 after-hash 与首差异偏移，失败即删除临时文件。
返回 (values 预览plist 状态)，状态为 :preview / :written / :no-candidate / :size-limit / :verify-failed / :error。"
  (handler-case
      (let ((size (safe-file-size pn)))
        (unless (and (integerp size) (<= 0 size limit))
          (return-from utf8-repair-proof-to-temp (values nil :size-limit)))
        (let* ((raw (make-array size :element-type '(unsigned-byte 8)))
               (n (with-open-file (in pn :direction :input :element-type '(unsigned-byte 8))
                    (read-sequence raw in)))
               (vec (if (< n size) (subseq raw 0 n) raw))
               (preview (utf8-repair-preview vec :action action)))
          (unless preview
            (return-from utf8-repair-proof-to-temp (values nil :no-candidate)))
          (unless confirm
            (return-from utf8-repair-proof-to-temp (values preview :preview)))
          (let* ((cand (find action (utf8-repair-suggestions vec)
                             :key (lambda (c) (getf c :action))))
                 (fixed (and cand (utf8-apply-repair-candidate vec cand))))
            (unless fixed
              (return-from utf8-repair-proof-to-temp (values nil :no-candidate)))
            (let ((tmp (format nil "~Amyagent-utf8-repair-~D-~D.bin"
                               (uiop:native-namestring (uiop:temporary-directory))
                               (get-universal-time) (random 1000000))))
              (with-open-file (out tmp :direction :output
                                       :element-type '(unsigned-byte 8)
                                       :if-exists :supersede
                                       :if-does-not-exist :create)
                (write-sequence fixed out))
              (let ((back (make-array (length fixed) :element-type '(unsigned-byte 8))))
                (with-open-file (in tmp :direction :input :element-type '(unsigned-byte 8))
                  (read-sequence back in))
                (if (and (= (utf8-bytes-fnv1a back) (getf preview :after-hash))
                         (equal (utf8-first-diff-offset vec back)
                                (getf preview :first-diff-offset)))
                    (values (append preview (list :tmp-path tmp)) :written)
                    (progn
                      (ignore-errors (delete-file tmp))
                      (values nil :verify-failed))))))))
    (error () (values nil :error))))

(defun utf8-repair-proof-self-check ()
  "加载期受控自检：在系统临时目录写入 overlong 样例，确认临时落盘状态、哈希与首差异偏移，
所有临时文件均清理；失败只打印，不向外抛错。"
  (let* ((dir (uiop:native-namestring (uiop:temporary-directory)))
         (src (format nil "~Amyagent-utf8-src-~D.bin" dir (random 1000000)))
         (tmp nil))
    (unwind-protect
         (handler-case
             (progn
               (with-open-file (out src :direction :output
                                        :element-type '(unsigned-byte 8)
                                        :if-exists :supersede
                                        :if-does-not-exist :create)
                 (write-sequence (vector #xE0 #x80 #x80) out))
               (multiple-value-bind (p status)
                   (utf8-repair-proof-to-temp src :action :drop-sequence :confirm t)
                 (setf tmp (and p (getf p :tmp-path)))
                 (unless (and (eq status :written)
                              tmp
                              (probe-file tmp)
                              (zerop (getf p :after-length))
                              (= 0 (getf p :first-diff-offset))
                              (= (utf8-bytes-fnv1a (make-array 0 :element-type '(unsigned-byte 8)))
                                 (getf p :after-hash)))
                   (format *error-output* "  [utf8受控落盘探针失败] 状态 ~S 预览 ~S~%" status p))))
           (error () nil))
      (when tmp (ignore-errors (delete-file tmp)))
      (ignore-errors (delete-file src)))
    t))

(utf8-repair-proof-self-check)

(defun evidence-card-build (results &key (label "") (audit-count 0))
  "纯函数：把受控覆盖演练各路径结果 (路径名 期望 实际) 汇总为证据卡 plist。
返回 :label :total :passed :failed :first-failure :audit-count :entries；输入异常返回空卡，永不抛错、不写盘。"
  (handler-case
      (let ((entries
              (mapcar (lambda (r)
                        (let ((name (first r)) (expected (second r)) (actual (third r)))
                          (list :path name :expected expected :actual actual
                                :ok (equal expected actual))))
                      (or results nil))))
        (let ((bad (find-if-not (lambda (e) (getf e :ok)) entries)))
          (list :label (or label "") :total (length entries)
                :passed (count-if (lambda (e) (getf e :ok)) entries)
                :failed (count-if-not (lambda (e) (getf e :ok)) entries)
                :first-failure (and bad (getf bad :path))
                :audit-count (or audit-count 0)
                :entries entries)))
    (error () (list :label (or label "") :total 0 :passed 0 :failed 0
                    :first-failure nil :audit-count 0 :entries nil))))

(defun evidence-card-diff (before after)
  "纯函数：两份证据卡字段级 diff，输出状态翻转路径、失败数与审计条数变化；永不抛错、只读。"
  (handler-case
      (let ((before-entries (getf before :entries))
            (after-entries (getf after :entries))
            (flipped nil))
        (dolist (b (or before-entries nil))
          (let* ((name (getf b :path))
                 (a (find name (or after-entries nil)
                          :key (lambda (e) (getf e :path)) :test #'equal)))
            (when (and a (not (equal (getf b :ok) (getf a :ok))))
              (push (list :path name :before (getf b :ok) :after (getf a :ok))
                    flipped))))
        (list :flipped (nreverse flipped)
              :failed-delta (- (or (getf after :failed) 0)
                               (or (getf before :failed) 0))
              :audit-delta (- (or (getf after :audit-count) 0)
                              (or (getf before :audit-count) 0))))
    (error () (list :flipped nil :failed-delta 0 :audit-delta 0))))

(defun evidence-card-diff-self-check ()
  "加载期纯函数自检：构造两份仅一条路径状态不同的证据卡，断言 diff 只报一条翻转。"
  (handler-case
      (let* ((base (list (list "backup-verify" :ok :ok)
                         (list "atomic-replace" :ok :ok)
                         (list "rollback-on-fail" :ok :ok)
                         (list "reject-legal" :ok :ok)))
             (before (evidence-card-build base :label "run-1" :audit-count 4))
             (after (evidence-card-build
                     (let ((copy (mapcar #'copy-list base)))
                       (setf (third (second copy)) :verify-failed)
                       copy)
                     :label "run-2" :audit-count 5))
             (diff (evidence-card-diff before after)))
        (unless (and (= 1 (length (getf diff :flipped)))
                     (equal "atomic-replace"
                            (getf (first (getf diff :flipped)) :path))
                     (= 1 (getf diff :failed-delta))
                     (= 1 (getf diff :audit-delta)))
          (format *error-output* "  [证据卡自检失败] diff ~S~%" diff)))
    (error (e) (format *error-output* "  [证据卡自检异常] ~A~%" e)))
  t)

(evidence-card-diff-self-check)

(defun evidence-card-file-path ()
  "证据卡落盘路径：自省专属目录单文件，保留最近两份；目录不可用时返回 NIL。"
  (handler-case
      (let ((dir (and (fboundp 'myagent-self-iteration-memory-dir)
                      (myagent-self-iteration-memory-dir))))
        (and dir (merge-pathnames "evidence-cards.sexp"
                                  (uiop:ensure-directory-pathname dir))))
    (error () nil)))

(defun evidence-card-read-cards ()
  "只读：逐行读回已落盘证据卡 plist，坏行跳过；无文件返回 NIL。"
  (let ((path (evidence-card-file-path)))
    (when (and path (probe-file path))
      (handler-case
          (let* ((text (uiop:read-file-string path :external-format :utf-8))
                 (*read-eval* nil)
                 (cards nil))
            (dolist (line (uiop:split-string text :separator '(#\Newline)))
              (let ((trimmed (and line (string-trim '(#\Space #\Tab #\Return) line))))
                (when (and trimmed (plusp (length trimmed)))
                  (let ((card (handler-case (read-from-string trimmed) (error () nil))))
                    (when (and (listp card) (getf card :entries))
                      (push card cards))))))
            (nreverse cards))
        (error () nil)))))

(defun evidence-card-load ()
  "只读：返回最近两份证据卡，值为 (旧卡 新卡)；不足两份对应值为 NIL。"
  (let* ((cards (evidence-card-read-cards)) (n (length cards)))
    (values (and (>= n 2) (nth (- n 2) cards))
            (and (plusp n) (nth (1- n) cards)))))

(defun evidence-card-auto-diff ()
  "只读：加载最近两份证据卡并打印翻转项；不足两份返回 NIL，永不抛错。"
  (multiple-value-bind (before after) (evidence-card-load)
    (when (and before after)
      (let ((diff (evidence-card-diff before after)))
        (format t "~&[证据卡对照] 翻转 ~D 项 失败差 ~D 审计差 ~D~%"
                (length (getf diff :flipped))
                (getf diff :failed-delta) (getf diff :audit-delta))
        (dolist (f (getf diff :flipped))
          (format t "  ~A: ~A -> ~A~%"
                  (getf f :path) (getf f :before) (getf f :after)))
        diff))))

(defun evidence-card-save (card)
  "把一张证据卡写入自省专属目录单文件，仅保留最近两份；第二张写入后自动对照。
写盘失败返回 NIL，永不抛错，绝不触碰业务文件。"
  (handler-case
      (let ((path (evidence-card-file-path)))
        (when path
          (ensure-directories-exist path)
          (multiple-value-bind (prev latest) (evidence-card-load)
            (declare (ignore prev))
            (let ((keep (if latest (list latest card) (list card))))
              (with-open-file (s path :direction :output :if-exists :supersede
                                      :if-does-not-exist :create
                                      :external-format :utf-8)
                (let ((*print-pretty* nil) (*print-length* nil) (*print-level* nil))
                  (dolist (c keep) (write-line (prin1-to-string c) s))))
              (when latest (ignore-errors (evidence-card-auto-diff)))
              card))))
    (error () nil)))

(ignore-errors (evidence-card-auto-diff))

(defun utf8-byte-evidence (pn &key (limit 65536))
  "只读探测：返回 (values 坏字节偏移 归类 上下文)；全合法或读取失败返回 NIL，不抛错、不写盘。"
  (handler-case
      (with-open-file (in pn :direction :input :element-type '(unsigned-byte 8))
        (let ((buf (make-array limit :element-type '(unsigned-byte 8))))
          (multiple-value-bind (off kind hex)
              (utf8-invalid-byte-kind-in-vector buf :end (read-sequence buf in))
            (when off (values off kind hex)))))
    (error () (values nil nil nil))))

(defun utf8-byte-kind-probe-self-check ()
  "加载期只读自检：五类坏字节归类与两组合法边界，仅打印失败项。"
  (let ((cases (list (list "overlong" (vector #xE0 #x80 #x80) :overlong)
                     (list "surrogate" (vector #xED #xA0 #x80) :surrogate)
                     (list "2-byte-bad-continuation" (vector #xC2 #x41) :invalid-continuation)
                     (list "out-of-range" (vector #xF4 #x90 #x80 #x80) :out-of-range)
                     (list "truncated" (vector #xE4 #xBD) :truncated)
                     (list "max-legal" (vector #xF4 #x8F #xBF #xBF) nil)
                     (list "before-surrogate" (vector #xED #x9F #xBF) nil))))
    (dolist (c cases)
      (multiple-value-bind (off kind hex)
          (utf8-invalid-byte-kind-in-vector (second c))
        (if (and (equal kind (third c))
                 (or (null kind) (and (stringp hex) (plusp (length hex)))))
            t
            (format *error-output* "  [utf8归类探针失败] ~A 期望 ~S 实际 ~S 偏移 ~S 上下文 ~S~%"
                    (first c) (third c) kind off hex)))))
  t)

(utf8-byte-kind-probe-self-check)

(defun utf8-first-invalid-byte-offset (pn &key (limit 65536))
  "只读探测：读取文件前 LIMIT 字节，返回首个非法 UTF-8 字节偏移；
全合法或读取失败返回 NIL，不抛错、不写盘。"
  (handler-case
      (with-open-file (in pn :direction :input :element-type '(unsigned-byte 8))
        (let ((buf (make-array limit :element-type '(unsigned-byte 8))))
          (utf8-invalid-byte-offset-in-vector buf :end (read-sequence buf in))))
    (error () nil)))

(defun file-utils-utf8-probe-self-check ()
  "加载期只读自检：用内存字节向量断言合法、截断与非法起始三类样例；
仅打印失败项并返回通过用例数，不读写磁盘。"
  (let ((cases (list (list "ascii" (vector 65 66 67) nil)
                     (list "truncated" (vector 228 189) 0)
                     (list "bad-start" (vector 255 65) 0)
                     (list "three-byte" (vector 228 189 160) nil)
                     ;; 超长编码：E0 80 80 不是合法 UTF-8，必须定位到 0
                     (list "overlong-3" (vector #xE0 #x80 #x80) 0)
                     ;; 代理区：ED A0 80（U+D800）禁止出现
                     (list "surrogate" (vector #xED #xA0 #x80) 0)
                     ;; 超出 U+10FFFF：F4 90 80 80 非法
                     (list "beyond-max" (vector #xF4 #x90 #x80 #x80) 0)
                     ;; 边界合法值：U+10FFFF 与 U+D7FF 必须放行
                     (list "max-legal" (vector #xF4 #x8F #xBF #xBF) nil)
                     (list "before-surrogate" (vector #xED #x9F #xBF) nil)))
        (pass 0))
    (dolist (c cases)
      (let ((got (utf8-invalid-byte-offset-in-vector (second c)))
            (want (third c)))
        (if (equal got want)
            (incf pass)
            (format *error-output* "  [utf8探针失败] ~A 期望 ~S 实际 ~S~%"
                    (first c) want got))))
    pass))

(file-utils-utf8-probe-self-check)

(defun file-binary-probe (pn &key (limit 8192))
  "只读探测：读取文件前 LIMIT 字节，返回 (values 是否含NUL 文件字节数)。
仅供 read-file-text 判断是否按二进制处理；读取失败返回 (values nil nil) 且不抛错。"
  (handler-case
      (with-open-file (in pn :direction :input :element-type '(unsigned-byte 8))
        (let* ((buf (make-array limit :element-type '(unsigned-byte 8)))
               (n (read-sequence buf in))
               (size (ignore-errors (file-length in))))
          (values (loop for i below n thereis (zerop (aref buf i))) size)))
    (error () (values nil nil))))

(defun read-file-text (file-path)
  "读取指定文件的全部 UTF-8 文本内容。
路径构造与回读整体放在 handler-case 内：JSON 层传来的 :null / 数字
或含非法字符的路径不会冒泡异常，统一返回结构化错误对象。"
  (handler-case
      (progn
        (unless (or (stringp file-path) (pathnamep file-path))
          (return-from read-file-text
            (jobj "error" (format nil "读取文件失败：路径参数类型不支持 (~S)" file-path))))
        (let ((pn (native-file-pathname file-path)))
          ;; 目录同样会通过存在性检查，若不前置拦截就会进入二进制探测与 UTF-8 解码，
          ;; 最终把“传了目录”误报成“不是合法 UTF-8 文本”，这里直接返回准确原因。
          (when (uiop:directory-exists-p pn)
            (return-from read-file-text
              (jobj "error" (format nil "路径是目录而非文件: ~A"
                                    (resolve-path file-path)))))
          (unless (uiop:file-exists-p pn)
            (return-from read-file-text
              (jobj "error" (format nil "文件不存在: ~A" (resolve-path file-path)))))
          (multiple-value-bind (binary-p size) (file-binary-probe pn)
            (when binary-p
              (return-from read-file-text
                (jobj "binary" :true
                      "encoding" "binary"
                      "size" (or size 0)
                      "error" (format nil "文件疑似二进制（前 8KB 含 NUL 字节），未按文本读取: ~A"
                                      (resolve-path file-path)))))
            (handler-case
                (uiop:read-file-string pn :external-format :utf-8)
              (error (e)
                (multiple-value-bind (bad kind hex) (utf8-byte-evidence pn)
                  (return-from read-file-text
                    (jobj "binary" :false
                          "encoding" "unknown-utf8"
                          "byteOffset" (or bad -1)
                          "byteKind" (or kind :unknown)
                          "hexContext" (or hex "")
                          "error" (format nil "文件不是合法 UTF-8 文本 (~A): ~A"
                                          (ignore-errors (resolve-path file-path)) e)))))))))
    (error (e)
      (jobj "error" (format nil "读取文件失败 (~A): ~A"
                            (ignore-errors (resolve-path file-path)) e)))))

;;; ── 3. 写入文件 (write_file) ─────────────────────────

;;; ── 安全写入：语法校验 / 备份 / 原子替换 / 崩溃恢复日志 ──────

(defun myagent-lisp-path-p (path)
  "判断路径是否以 .lisp 结尾（file-utils 先于 tools.lisp 加载，故自带一份）。"
  (let ((norm (normalize-slashes (or path ""))))
    (and (>= (length norm) 5)
         (string-equal ".lisp" (subseq norm (- (length norm) 5))))))

(defun myagent-lisp-source-balanced-p (text)
  "粗略校验 Lisp 源码括号是否配平：忽略字符串、行注释、块注释与字符字面量。
只用于拦截「写到一半被中断」造成的截断文件，不替代编译器。"
  (let ((depth 0) (block 0) (i 0) (n (length (or text "")))
        (in-string nil) (escape nil) (ok t))
    (loop while (and ok (< i n)) do
      (let ((ch (char text i)))
        (cond
          (in-string
           (cond (escape (setf escape nil))
                 ((char= ch #\\) (setf escape t))
                 ((char= ch #\") (setf in-string nil))))
          ((plusp block)
           (cond ((and (char= ch #\|) (< (1+ i) n) (char= (char text (1+ i)) #\#))
                  (decf block) (incf i))
                 ((and (char= ch #\#) (< (1+ i) n) (char= (char text (1+ i)) #\|))
                  (incf block) (incf i))))
          ((char= ch #\") (setf in-string t))
          ((char= ch #\;) (setf i (or (position #\Newline text :start i) n)))
          ((and (char= ch #\#) (< (1+ i) n) (char= (char text (1+ i)) #\|))
           (setf block 1) (incf i))
          ((and (char= ch #\#) (< (1+ i) n) (char= (char text (1+ i)) #\\))
           ;; 字符字面量里的括号与分号不是语法符号，需连同反斜杠一起跳过；
           ;; 只跳反斜杠会让深度或注释状态被字面量字符污染，造成误报或漏判截断。
           (incf i 2))
          ((char= ch #\() (incf depth))
          ((char= ch #\))
           (decf depth)
           (when (minusp depth) (setf ok nil)))))
      (incf i))
    (and ok (zerop depth) (zerop block) (not in-string))))

(defun myagent-backup-dir ()
  "备份与恢复日志目录（项目根下的 .myagent/backups）。
注意：resolve-path 会丢掉路径段开头的点，所以这里直接拼绝对路径。"
  (resolve-path (format nil "~A/.myagent/backups" (resolve-path "."))))

(defun myagent-journal-path ()
  "崩溃恢复日志路径：记录「正在替换的目标文件 + 备份文件」。"
  (format nil "~A/pending-edit.sexp" (myagent-backup-dir)))

(defun myagent-backup-current-file (resolved)
  "把目标文件当前内容复制一份到备份目录；文件不存在返回 nil。"
  (let ((pn (native-file-pathname resolved)))
    (when (uiop:file-exists-p pn)
      (let* ((dir (myagent-backup-dir))
             (name (file-namestring pn))
             (dst (format nil "~A/~A.~D.bak" dir name (get-universal-time))))
        (ensure-directories-exist (native-file-pathname dst))
        (ignore-errors (uiop:copy-file pn (native-file-pathname dst)))
        dst))))

(defun myagent-write-file-direct (path text)
  "直接写文件（不备份、不校验），仅供恢复日志等内部使用。"
  (ensure-directories-exist (native-file-pathname path))
  (with-open-file (out (native-file-pathname path)
                       :direction :output :if-exists :supersede
                       :if-does-not-exist :create :external-format :utf-8)
    (write-string (or text "") out)
    (finish-output out))
  t)

(defun myagent-write-journal (target backup)
  "写崩溃恢复日志（先写临时文件再替换，避免日志自身写坏）。"
  (let* ((j (myagent-journal-path))
         (tmp (format nil "~A.tmp" j))
         (body (format nil "(:target ~S :backup ~S :time ~D)~%"
                       target backup (get-universal-time))))
    (ignore-errors
      (myagent-write-file-direct tmp body)
      (myagent-replace-file tmp j))))

(defun myagent-replace-file (tmp target)
  "用 TMP 替换 TARGET：优先原子 move；被占用等原因失败时退化为直接覆写。
覆写期间若进程被强制结束，由启动期的 pending-edit 日志 + 备份兜底还原。"
  (let ((moved
          #+win32
          (progn
            (ignore-errors
              (uiop:run-program (list "cmd" "/c" "move" "/Y"
                                      (uiop:native-namestring (native-file-pathname tmp))
                                      (uiop:native-namestring (native-file-pathname target)))
                                :output :string :error-output :string :ignore-error-status t))
            (and (uiop:file-exists-p (native-file-pathname target))
                 (not (uiop:file-exists-p (native-file-pathname tmp)))
                 t))
          #-win32
          (progn
            (ignore-errors (rename-file (native-file-pathname tmp) (native-file-pathname target)))
            (and (uiop:file-exists-p (native-file-pathname target))
                 (not (uiop:file-exists-p (native-file-pathname tmp)))
                 t))))
    (if moved
        t
        (let ((txt (ignore-errors
                     (uiop:read-file-string (native-file-pathname tmp) :external-format :utf-8))))
          (when (stringp txt)
            (ignore-errors (myagent-write-file-direct target txt))
            (ignore-errors (delete-file (native-file-pathname tmp)))
            (uiop:file-exists-p (native-file-pathname target)))))))

(defun myagent-atomic-write (file-path text)
  "安全写文件：先备份、写临时文件、原子替换。
.lisp 文件若括号明显不配平（多为截断）只打印告警，不阻止写入；
任一步失败都保持原文件不变；成功返回 t。"
  (handler-case
      (let* ((file-path (if (stringp file-path) file-path (uiop:native-namestring file-path)))
             (resolved (resolve-path file-path))
             (pn (native-file-pathname resolved))
             (content (or text ""))
             (tmp (format nil "~A.tmp-~D-~D" resolved (get-universal-time) (random 1000000))))
        (ensure-directories-exist pn)
        ;; 对 .lisp 做一次粗略配平衡检查：可疑截断只告警，不阻断增量写入
        (when (and (myagent-lisp-path-p resolved)
                   (not (myagent-lisp-source-balanced-p content)))
          (format *error-output* "  [警告] 括号不配平，疑似被截断的 Lisp 源码: ~A~%" resolved))
        (let ((backup (myagent-backup-current-file resolved)))
          (myagent-write-file-direct tmp content)
          (myagent-write-journal resolved backup)
          (unless (myagent-replace-file tmp resolved)
            (ignore-errors (delete-file (native-file-pathname tmp)))
            (error "原子替换目标文件失败"))
          (ignore-errors (delete-file (native-file-pathname (myagent-journal-path))))
          t))
    (error (e)
      (format *error-output* "  [失败] 安全写入失败: ~A~%" e)
      nil)))

;;; ── 3. 写入文件 (write_file) ─────────────────────────

(defun myagent-verify-writeback (resolved expected)
  "落盘后回读校验：回读内容与 EXPECTED 不一致时打印结构化告警，返回不一致P。
只用于观测，不改变 write-file-text 的成功语义。"
  (handler-case
      (let* ((pn (native-file-pathname resolved))
             (actual (and (uiop:file-exists-p pn)
                          (uiop:read-file-string pn :external-format :utf-8)))
             (want (or expected "")))
        (cond
          ((null actual)
           (format *error-output*
                   "  [回读校验] 文件未落盘: ~A~%" resolved)
           t)
          ((string= actual want) nil)
          (t
           (format *error-output*
                   "  [回读校验] 内容不一致: ~A (期望 ~D 字符 / 实际 ~D 字节)~%"
                   resolved (length want) (or (safe-file-size pn) -1))
           t)))
    (error (e)
      (format *error-output* "  [回读校验] 回读失败: ~A (~A)~%" resolved e)
      t)))

(defun path-write-precheck (path)
  "纯函数：写入前对路径入参做零副作用预检，返回 NIL 表示放行。
否则返回结构化 plist（:code 为 empty_path / type_mismatch / drive_root / system_dir，
:message 为人类可读原因）。判定阶段不解析路径、不落盘，也不创建任何临时文件。"
  (cond
    ((null path)
     (list :code "empty_path" :message "路径为 NIL"))
    ((not (stringp path))
     (list :code "type_mismatch"
           :message (format nil "路径类型不支持: ~S" (type-of path))))
    (t
     (let ((trimmed (trim-whitespace path)))
       (cond
         ((zerop (length trimmed))
          (list :code "empty_path" :message "路径为空白"))
         ((let ((norm (normalize-slashes trimmed)))
            (or (string= norm "/")
                (and (= (length norm) 3)
                     (alpha-char-p (char norm 0))
                     (char= (char norm 1) #\:)
                     (char= (char norm 2) #\/))))
          (list :code "drive_root" :message "拒绝写入文件系统根或盘符根"))
         ((member (string-downcase trimmed)
                  '("/etc" "/usr" "/bin" "/system" "/etc/" "/usr/" "/bin/")
                  :test #'string=)
          (list :code "system_dir" :message "拒绝写入系统目录"))
         (t nil))))))

(defun write-file-text (file-path content)
  "创建或覆写文件（安全写入：语法校验 + 备份 + 原子替换 + 崩溃恢复日志）。
路径为空或类型不支持时直接返回 NIL 并告警：resolve-path 会把 nil / 空串回退为
当前工作目录，不拦截的话原子写入会在工作目录旁边生成 .tmp 临时文件。"
  (let ((precheck (path-write-precheck file-path)))
    (when precheck
      (format *error-output*
              "  ~A 写入文件失败：~A [~A] (~S)~%"
              (ui-tag-err "失败")
              (getf precheck :message)
              (getf precheck :code)
              file-path)
      (return-from write-file-text nil)))
  (let* ((resolved (resolve-path file-path))
         (text (or content ""))
         (ok (myagent-atomic-write resolved text)))
    (when ok
      (format t "  ~A 已写入文件: ~A~%" (ui-tag-ok "写入") resolved)
      ;; 回读校验仅告警：不一致时留下路径与数量线索，正常写入返回值不变
      (myagent-verify-writeback resolved text))
    ok))

(defun append-file-text (file-path content)
  "向已有文件末尾追加一行文本，若不存在则创建。"
  (let ((precheck (path-write-precheck file-path)))
    (when precheck
      (format *error-output*
              "  ~A 追加文件失败：~A [~A] (~S)~%"
              (ui-tag-err "失败")
              (getf precheck :message)
              (getf precheck :code)
              file-path)
      (return-from append-file-text nil)))
  (handler-case
      (let* ((resolved (resolve-path file-path))
             (pn (native-file-pathname resolved)))
        (if (not (uiop:file-exists-p pn))
            (write-file-text resolved content)
            (progn
              (let ((text (or content "")))
                (with-open-file (out pn :direction :output
                                        :if-exists :append
                                        :external-format :utf-8)
                  ;; 空内容不写入，避免凭空插入空行；内容已以换行结尾时不再补换行，防止尾部多出空行
                  (when (> (length text) 0)
                    (write-string text out)
                    (unless (member (char text (1- (length text))) '(#\Newline #\Return))
                      (terpri out)))))
              (format t "~A 已追加内容到文件: ~A~%" (ui-tag-ok "追加") resolved)
              t)))
    (error (e)
      (format *error-output* "  ~A 追加文件失败: ~A~%" (ui-tag-err "失败") e)
      nil)))

;;; ── 5. 文件内文本搜索 (search_text) ──────────────────

;;; 诊断：记录最近一次搜索的扫描行数、命中数与跳过原因，
;;; 让调用方可以区分「真无命中」与「被二进制或命中上限跳过」。
(defvar *last-search-diagnostic* nil
  "最近一次 search-in-file 的只读诊断 plist：:scanned / :hits / :skipped-reason。")

(defun search-diagnostic-summary (diag)
  "把 search-in-file 产生的诊断 plist 渲染为单行摘要。纯函数，不读写外部状态。"
  (if (null diag)
      "search_text 诊断: 无记录"
      (format nil "search_text 诊断: 扫描 ~D 行 / 命中 ~D / 截断 ~D 行 / 首截断偏移 ~A / 跳过原因 ~A"
              (or (getf diag :scanned) 0)
              (or (getf diag :hits) 0)
              (or (getf diag :truncated) 0)
              (let ((off (getf diag :first-truncation-offset)))
                (if (integerp off) off "none"))
              (or (getf diag :skipped-reason) "none"))))

(defun search-diagnostic-self-test ()
  "纯函数自测：无命中与二进制跳过两类诊断摘要都应带出正确原因。"
  (let ((no-match (search-diagnostic-summary
                   (list :scanned 3 :hits 0 :skipped-reason "no-match")))
        (binary (search-diagnostic-summary
                 (list :scanned 0 :hits 0 :skipped-reason "binary"))))
    (and (search "扫描 3" no-match :test #'char-equal)
         (search "no-match" no-match :test #'char-equal)
         (search "binary" binary :test #'char-equal)
         ;; 纯函数自测：超长行命中应给出可定位的截断偏移，短行应返回 nil
         (let* ((limit (max 1 *max-search-line-chars*))
                (long-line (concatenate 'string
                                        (make-string limit :initial-element #\a)
                                        "关键字"
                                        (make-string limit :initial-element #\b))))
           (and (eql 0 (search-line-truncation-offset long-line :start 0))
                (integerp (search-line-truncation-offset long-line :start (+ limit 1)))
                (null (search-line-truncation-offset "短行" :start 0))))
         t)))

(defun search-in-file (file-path search-text)
  "在指定文件中搜索包含目标文本的行，返回匹配行及行号。"
  (let ((pn (and (or (stringp file-path) (pathnamep file-path))
                 (ignore-errors (native-file-pathname file-path))))
        (results nil)
        (scanned 0)
        (skip-reason nil)
        (hits 0)
        (truncated 0)
        (first-truncate-offset nil))
    ;; 先写占位诊断：入参非法或文件不存在时不再残留上一轮结果，避免 search_diagnostics 误读
    (setf *last-search-diagnostic*
          (list :scanned 0 :hits 0 :truncated 0 :first-truncation-offset nil
                :skipped-reason
                (cond ((not (stringp search-text)) "invalid-query")
                      ((zerop (length search-text)) "empty-query")
                      ((not pn) "invalid-path")
                      ((not (uiop:file-exists-p pn)) "file-missing")
                      (t "not-run"))))
    ;; 调用方可能传入 nil / :null / 数字（JSON null 或类型错误），任意入参非字符串时直接返回空结果
    (when (and pn
               (stringp search-text)
               (> (length search-text) 0)
               (uiop:file-exists-p pn))
      ;; 二进制文件会被 ignore-errors 静默吞掉，调用方看到空结果会误判为“没有命中”；
      ;; 这里先探测前 8KB 是否含 NUL，命中时留下可观测告警，不改动搜索语义与返回值。
      (when (file-binary-probe pn)
        (setf skip-reason "binary")
        (format *error-output*
                "  [搜索告警] 文件疑似二进制，已跳过文本搜索: ~A~%"
                (uiop:native-namestring pn))
        ;; 告警已声明“已跳过”，此处必须真正短路：否则仍会按 UTF-8 逐行扫描二进制内容，
        ;; 既浪费读取预算，也可能把乱码行当成命中；同时补写诊断，避免保留占位 not-run。
        (setf *last-search-diagnostic*
              (list :scanned 0 :hits 0 :truncated 0
                    :first-truncation-offset nil
                    :skipped-reason "binary"))
        (return-from search-in-file (nreverse results)))
      ;; 无 NUL 但编码非法的文件会在 with-open-file 解码时抛错，被 ignore-errors 吞掉后
      ;; 诊断会回落成 no-match；先用只读探测分类，避免把“读失败”误报成“没有命中”。
      (multiple-value-bind (bad-byte bad-kind)
          (ignore-errors (utf8-byte-evidence pn :limit 65536))
        (when (integerp bad-byte)
          (setf *last-search-diagnostic*
                (list :scanned 0 :hits 0 :truncated 0
                      :first-truncation-offset nil
                      :skipped-reason "invalid-utf8"))
          (format *error-output*
                  "  [搜索告警] 文件不是合法 UTF-8，已跳过文本搜索: ~A（首个坏字节偏移 ~D，类型 ~A）~%"
                  (uiop:native-namestring pn) bad-byte bad-kind)
          (return-from search-in-file (nreverse results))))
      (ignore-errors
        (with-open-file (in pn :direction :input :external-format :utf-8)
          (loop for line = (read-line in nil nil)
                for line-num from 1
                while (and line (< hits *max-search-hits*))
                do (incf scanned)
                do (when (search search-text line :test #'char-equal)
                     (let* ((trimmed (trim-whitespace line))
                            ;; 查询串可能只出现在被裁剪掉的首尾空白里（如以空格结尾），trim 后会丢命中；
                            ;; 此时回退到原始行，保证 content 与截断偏移指向同一处真实命中。
                            (display-line (if (search search-text trimmed :test #'char-equal)
                                              trimmed
                                              line))
                            (match-pos (search search-text display-line :test #'char-equal))
                            (trunc-off (search-line-truncation-offset display-line :start match-pos)))
                       (when trunc-off
                         (incf truncated)
                         (unless first-truncate-offset
                           (setf first-truncate-offset trunc-off)))
                       (push (jobj "file" (uiop:native-namestring pn)
                                   "line" line-num
                                   "content" (truncate-search-line
                                              display-line
                                              :start match-pos))
                             results))
                     (incf hits))))))
      ;; 命中数封顶时明确告警：否则调用方会把「被截断」误当成「只有这么多命中」
      (when (>= hits *max-search-hits*)
        (setf skip-reason "hit-cap")
        (format *error-output*
                "  [搜索告警] 命中数达到上限 ~D，结果已截断: ~A~%"
                *max-search-hits* (uiop:native-namestring pn)))
      ;; 记录只读诊断，供 search_diagnostics 查询；不改变 search-in-file 返回值
      (setf *last-search-diagnostic*
            (list :scanned scanned :hits hits
                  :truncated truncated
                  :first-truncation-offset first-truncate-offset
                  :skipped-reason (or skip-reason
                                      (if (zerop hits) "no-match" "none"))))
    (nreverse results)))

;;; ── 6. 文件名搜索 (search_files) ─────────────────────

(defun search-files-in-dir (dir-path pattern &key (recursive t) (max-depth nil))
  "在目录中搜索文件名包含指定模式的文件。
目录或模式入参非字符串 / 空白 / 目录不存在时返回 nil，不退回当前工作目录。"
  (let ((results nil)
        (count 0))
    ;; 文件名匹配依赖 search 的字符比较，非字符串模式（nil / :null / 数字）直接返回空结果
    ;; 纯空白模式与 docstring 声明的「空白返回 nil」对齐，避免退化成匹配全部条目
    (unless (and (stringp pattern) (> (length (trim-whitespace pattern)) 0))
      (return-from search-files-in-dir nil))
    ;; 目录入参同样要校验：resolve-path 会把 nil / 空串回退到 cwd，
    ;; 不拦截的话调用方传错类型时会静默扫描整个工作目录并返回无关结果。
    (when (or (not (stringp dir-path))
              (zerop (length (trim-whitespace dir-path))))
      (return-from search-files-in-dir nil))
    ;; maxDepth 来自 JSON：与 list-directory-entries 保持一致先归一类型，
    ;; 否则字符串/非数值会参与 (> depth 0) 与 (1- depth) 抛类型错误并中断整轮搜索。
    (setf max-depth (normalize-list-depth-limit max-depth))
    (let ((root-pn (ignore-errors (native-dir-pathname dir-path))))
      (unless (and root-pn (uiop:directory-exists-p root-pn))
        (return-from search-files-in-dir nil)))
    (labels ((walk (current-dir depth)
               (when (fboundp 'note-worker-progress)
                 (funcall 'note-worker-progress))
               (when (>= count *max-dir-entries*)
                 (return-from walk))
               (let ((dir-pn (ignore-errors (native-dir-pathname current-dir))))
                 (when (and dir-pn (uiop:directory-exists-p dir-pn))
                   ;; 检查文件
                   (dolist (f (ignore-errors (uiop:directory-files dir-pn)))
                     (when (>= count *max-dir-entries*) (return))
                     (let ((name (pathname-basename f)))
                       (when (search pattern name :test #'char-equal)
                         (push (uiop:native-namestring f) results)
                         (incf count))))
                   ;; 检查子目录并递归
                   (dolist (sd (ignore-errors (uiop:subdirectories dir-pn)))
                     (when (>= count *max-dir-entries*) (return))
                     (let* ((name (pathname-basename sd))
                            (full-path (string-right-trim "/\\" (uiop:native-namestring sd))))
                       (when (search pattern name :test #'char-equal)
                         (push full-path results)
                         (incf count))
                       (when (and recursive
                                  (not (skip-dir-p name))
                                  (or (null max-depth) (> depth 0)))
                         (walk full-path (if max-depth (1- depth) nil)))))))))
      (walk (resolve-path dir-path) max-depth))
    (when (>= count *max-dir-entries*)
      (format *error-output* "  [搜索告警] 命中条目数达到上限 ~D，结果已截断: ~A~%"
              *max-dir-entries* (resolve-path dir-path)))
    (nreverse results)))

;;; ── 7. 获取文件详情 (get_file_info) ──────────────────

(defun get-file-info (file-path)
  "获取单个文件或目录的详细信息。
非字符串或空白路径（JSON null / 数字 / 空串）直接返回结构化错误，
避免 resolve-path 回退到当前目录后把 cwd 当成用户查询对象的假成功。"
  (when (or (not (stringp file-path))
            (zerop (length (trim-whitespace file-path))))
    (return-from get-file-info
      (jobj "error" (format nil "获取文件信息失败：路径参数为空或类型不支持 (~S)" file-path))))
  (let* ((resolved (resolve-path file-path))
         (dir-pn (ignore-errors (native-dir-pathname resolved)))
         (file-pn (ignore-errors (native-file-pathname resolved)))
         (is-dir (and dir-pn (uiop:directory-exists-p dir-pn)))
         (is-file (and (not is-dir) file-pn (uiop:file-exists-p file-pn))))
    (cond
      (is-dir
       (let ((mtime (ignore-errors (file-write-date dir-pn))))
         (jobj "path" resolved
               "size" 0
               "sizeFormatted" "0 B"
               "modifiedTime" (format-universal-time mtime)
               "isDirectory" t
               "isFile" :false)))
      (is-file
       (let ((size (or (safe-file-size file-pn) 0))
             (mtime (ignore-errors (file-write-date file-pn))))
         (jobj "path" resolved
               "size" size
               "sizeFormatted" (format-file-size size)
               "modifiedTime" (format-universal-time mtime)
               "isDirectory" :false
               "isFile" t)))
      (t
       (jobj "error" (format nil "无法获取文件信息（路径不存在）: ~A" resolved))))))

;;; ── 8. 复制文件 (copy_file) ──────────────────────────

(defun copy-file-path (source destination)
  "复制单个文件到目标路径，如目标父目录不存在则自动创建。
入参非字符串或空白时直接返回 nil；源与目标折叠后相同则拒绝并告警：
同路径复制会以 supersede 打开目标，把源文件截断成空文件。"
  (when (or (not (stringp source))
            (not (stringp destination))
            (zerop (length (trim-whitespace source)))
            (zerop (length (trim-whitespace destination))))
    (format *error-output* "  ~A 复制文件失败：源或目标路径为空/类型不支持 (~S -> ~S)~%"
            (ui-tag-err "失败") source destination)
    (return-from copy-file-path nil))
  (when (string-equal (myagent-collapse-path (resolve-path source))
                      (myagent-collapse-path (resolve-path destination)))
    (format *error-output* "  ~A 复制文件失败：源与目标是同一路径，同路径复制会截断原文件: ~A~%"
            (ui-tag-err "失败") (resolve-path source))
    (return-from copy-file-path nil))
  (handler-case
      (let ((src-pn (native-file-pathname source))
            (dest-pn (native-file-pathname destination)))
        (unless (uiop:file-exists-p src-pn)
          (return-from copy-file-path nil))
        (ensure-directories-exist dest-pn)
        (uiop:copy-file src-pn dest-pn)
        t)
    (error (e)
      (format *error-output* "  ~A 复制文件失败: ~A~%" (ui-tag-err "失败") e)
      nil)))

;;; ── 9. 移动文件或目录 (move_path) ────────────────────

(defun move-file-or-dir (source destination)
  "移动/重命名文件或目录。
入参非字符串或空白时返回结构化错误：resolve-path 会把 nil / 空串回退为
当前工作目录，不拦截就会把整个 cwd 当成源目录重命名走。"
  (when (or (not (stringp source))
            (not (stringp destination))
            (zerop (length (trim-whitespace source)))
            (zerop (length (trim-whitespace destination))))
    (return-from move-file-or-dir
      (jobj "error" (format nil "移动失败：源或目标路径为空/类型不支持 (~S -> ~S)"
                            source destination))))
  (handler-case
      (let* ((src-resolved (resolve-path source))
             (dest-resolved (resolve-path destination))
             (src-pn (native-file-pathname src-resolved))
             (dest-pn (native-file-pathname dest-resolved)))
        (unless (or (uiop:file-exists-p src-pn)
                    (uiop:directory-exists-p (native-dir-pathname src-resolved)))
          (return-from move-file-or-dir
            (jobj "error" (format nil "源路径不存在: ~A" src-resolved))))
        (ensure-directories-exist dest-pn)
        (rename-file src-pn dest-pn)
        (jobj "success" t "from" src-resolved "to" dest-resolved))
    (error (e)
      (jobj "error" (format nil "移动失败: ~A" e)))))

;;; ── 10. 删除文件或目录 (delete_path) ─────────────────

(defun delete-target-refuse-p (target)
  "判断删除目标是否必须拒绝：空入参、根目录或当前目录。
resolve-path 对 nil / 空白入参统一回退为 cwd，直接删除会清空整个工作区。"
  (let ((raw (and (stringp target) (trim-whitespace target))))
    (or (null raw)
        (zerop (length raw))
        (member raw '("." ".." "~" "/" "\\") :test #'string=)
        ;; "~/" 等写法与 "~" 等价，都会解析到用户主目录，必须一并拒绝
        (and (> (length raw) 1)
             (char= (char raw 0) #\~)
             (every (lambda (ch) (or (char= ch #\/) (char= ch #\\)))
                    (subseq raw 1))))))

(defun delete-target-abs-refuse-p (resolved)
  "判断解析后的绝对路径是否必须拒绝删除：盘符根（C:/）或文件系统根。
原始入参形如 \"C:\" / \"//\" / \"///\" 时 delete-target-refuse-p 拦不住，
resolve 之后会变成目录树根，递归删除将清空整盘。"
  ;; 除盘符根与 / 外，还需拦截 UNC 共享根（//server/share）：其子项全是网络内容，递归删除等于清空整个共享
  (let* ((norm (normalize-slashes (or resolved "")))
         (s (string-right-trim "/\\" norm))
         (unc-root
           (and (>= (length s) 2)
                (char= (char s 0) #\/)
                (char= (char s 1) #\/)
                (let ((segs 0) (start 0))
                  (loop for i from 0 to (length s)
                        do (when (or (= i (length s)) (char= (char s i) #\/))
                             (when (> (- i start) 0) (incf segs))
                             (setf start (1+ i))))
                  (<= segs 2)))))
    (or (zerop (length s))
        unc-root
        (and (= (length s) 2)
             (alpha-char-p (char s 0))
             (char= (char s 1) #\:)))))

(defun myagent-split-path-segments (s)
  "按正斜杠切分路径字符串，保留空段以便调用方自行过滤。"
  (let ((parts nil) (start 0))
    (loop for i from 0 below (length s)
          do (when (char= (char s i) #\/)
               (push (subseq s start i) parts)
               (setf start (1+ i))))
    (push (subseq s start) parts)
    (nreverse parts)))

(defun myagent-collapse-path (path)
  "把 PATH 里的 . 与 .. 段做纯文本折叠，返回统一正斜杠字符串。
仅用于删除前的安全判定（判断目标是否等于或高于工作目录），
不改变真实文件操作使用的解析结果。"
  (let* ((norm (normalize-slashes (or path "")))
         (drive (if (and (>= (length norm) 2)
                         (alpha-char-p (char norm 0))
                         (char= (char norm 1) #\:))
                    (subseq norm 0 2)
                    nil))
         (rest (if drive (subseq norm 2) norm))
         (absolute (and (> (length rest) 0) (char= (char rest 0) #\/)))
         (stack nil))
    (dolist (seg (myagent-split-path-segments rest))
      (cond
        ((string= seg "") nil)
        ((string= seg ".") nil)
        ((string= seg "..")
         (if (and stack (not (string= (car stack) "..")))
             (pop stack)
             (unless absolute (push ".." stack))))
        (t (push seg stack))))
    (let ((body (format nil "~{~A~^/~}" (nreverse stack)))
          (unc (and (>= (length rest) 2)
                    (char= (char rest 0) #\/)
                    (char= (char rest 1) #\/))))
      (cond
        (drive (format nil "~A/~A" drive body))
        ;; UNC 路径必须保留双斜杠前缀：否则 //server/share 会被折叠成 /server/share，
        ;; 与本地单斜杠路径混为一谈，使删除前的同路径/上级路径判定失真
        ((and absolute unc) (format nil "//~A" body))
        (absolute (format nil "/~A" body))
        (t (if (zerop (length body)) "." body))))))

(defun delete-file-or-dir (target)
  "删除文件或递归删除目录。"
  (when (delete-target-refuse-p target)
    (format *error-output* "  ~A 拒绝删除：目标路径为空或指向根/当前目录 (~S)~%"
            (ui-tag-err "失败") target)
    (return-from delete-file-or-dir nil))
  (handler-case
      (let* ((resolved (resolve-path target))
             (dir-pn (native-dir-pathname resolved))
             (file-pn (native-file-pathname resolved)))
        (let* ((collapsed (myagent-collapse-path resolved))
               (cwd-collapsed (myagent-collapse-path
                               (namestring (uiop:getcwd))))
               (ancestor-p (and (< (length collapsed) (length cwd-collapsed))
                                (string-equal collapsed
                                              (subseq cwd-collapsed 0 (length collapsed)))
                                (char= (char cwd-collapsed (length collapsed)) #\/))))
          (when (or (delete-target-abs-refuse-p resolved)
                    (delete-target-abs-refuse-p collapsed)
                    (string-equal collapsed cwd-collapsed)
                    ancestor-p)
            (format *error-output*
                    "  ~A 拒绝删除：目标指向盘符根、当前目录或其上级 (~A)~%"
                    (ui-tag-err "失败") resolved)
            (return-from delete-file-or-dir nil)))
        (cond
          ((uiop:directory-exists-p dir-pn)
           (uiop:delete-directory-tree dir-pn :validate t :if-does-not-exist :ignore)
           t)
          ((uiop:file-exists-p file-pn)
           (delete-file file-pn)
           t)
          (t nil)))
    (error (e)
      (format *error-output* "  ~A 删除失败: ~A~%" (ui-tag-err "失败") e)
      nil)))

;;; ── 路径安全样例集（纯函数自检，不改动任何文件） ──────

(defun myagent-path-safety-smoke-cases ()
  "返回路径安全样例表，每条为 (用例名 实际值 期望值)。"
  (let* ((cwd (myagent-collapse-path (namestring (uiop:getcwd))))
         (parent (myagent-collapse-path (resolve-path ".."))))
    (list
     (list "resolve-path 空入参回退工作目录"
           (myagent-collapse-path (resolve-path ""))
           cwd)
     (list "resolve-path ./.. 指向工作目录上级"
           (myagent-collapse-path (resolve-path "./.."))
           parent)
     (list "collapse-path 折叠 .."
           (myagent-collapse-path "C:/a/b/../c")
           "C:/a/c")
     (list "collapse-path 折叠 ."
           (myagent-collapse-path "/a/./b/")
           "/a/b")
     (list "delete 拒绝空入参" (and (delete-target-refuse-p nil) t) t)
     (list "delete 拒绝当前目录" (and (delete-target-refuse-p ".") t) t)
     (list "delete 拒绝上级目录" (and (delete-target-refuse-p "..") t) t)
     (list "delete 拒绝波浪号" (and (delete-target-refuse-p "~") t) t)
     (list "delete 放行普通子路径"
           (and (delete-target-refuse-p "notes/roadmap.md") t) nil)
     (list "delete 拒绝盘符根"
           (and (delete-target-abs-refuse-p "C:/") t) t)
     (list "delete 拒绝 C: 折叠结果"
           (and (delete-target-abs-refuse-p (myagent-collapse-path "C:.")) t) t)
     (list "delete 放行普通绝对路径"
           (and (delete-target-abs-refuse-p "C:/Users/x/file.txt") t) nil))))

(defun myagent-path-safety-smoke-test (&key verbose)
  "跑路径安全样例集，返回 (通过数 总数)；失败时打印用例名、期望与实际。"
  (let ((pass 0) (total 0))
    (dolist (item (myagent-path-safety-smoke-cases))
      (incf total)
      (destructuring-bind (name actual expected) item
        (if (equal actual expected)
            (incf pass)
            (format *error-output*
                    "  [失败] 路径安全样例失败：~A~%    期望: ~S~%    实际: ~S~%"
                    name expected actual))))
    (when verbose
      (format t "  路径安全样例 ~D/~D 通过~%" pass total))
    (values pass total)))

(defun myagent-path-safety-report-text (&key (include-pass nil))
  "把路径安全样例结果渲染成 Markdown 报告文本（纯函数，不写盘）。"
  (let ((pass 0) (total 0) (rows nil))
    (dolist (item (myagent-path-safety-smoke-cases))
      (incf total)
      (destructuring-bind (name actual expected) item
        (let ((ok (equal actual expected)))
          (when ok (incf pass))
          (when (or include-pass (not ok))
            (push (if ok
                      (format nil "- [通过] ~A" name)
                      (format nil "- [失败] ~A | 期望: ~S | 实际: ~S"
                              name expected actual))
                  rows)))))
    (format nil "# 路径安全样例报告~%~%~D/~D 通过~%~%~{~A~%~}"
            pass total (nreverse rows))))

(defun myagent-path-safety-failure-names (text)
  "从报告文本中按出现顺序提取失败用例名列表（纯函数）。"
  (let ((pos 0) (names nil) (marker "- [失败] "))
    (loop
      (let ((hit (search marker text :start2 pos)))
        (unless hit (return (nreverse names)))
        (let* ((name-start (+ hit (length marker)))
               (name-end (or (search " | " text :start2 name-start)
                             (length text))))
          (push (subseq text name-start name-end) names)
          (setf pos name-end))))))

(defun myagent-path-safety-report-diff (old-text new-text)
  "返回新增失败用例名（新报告有而旧报告无），纯函数不写盘。"
  (let ((old-names (myagent-path-safety-failure-names (or old-text ""))))
    (remove-if (lambda (name) (member name old-names :test #'string=))
               (myagent-path-safety-failure-names new-text))))

(defun myagent-path-safety-write-report
    (&key (path (merge-pathnames "notes/path-safety-report.md" *project-root*)))
  "把路径安全样例结果写入报告并与上次比对，返回 (values 路径 新增失败数)。"
  (let* ((new-text (myagent-path-safety-report-text))
         (old-text (if (probe-file path) (uiop:read-file-string path) ""))
         (new-failures (myagent-path-safety-report-diff old-text new-text)))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede
                              :if-does-not-exist :create :external-format :utf-8)
      (write-string new-text out))
    (when new-failures
      (format *error-output* "  [警告] 路径安全新增失败 ~D 项: ~{~A~^, ~}（详见 ~A）~%"
              (length new-failures) new-failures path))
    (values path (length new-failures))))

(myagent-path-safety-smoke-test)

(handler-case (myagent-path-safety-write-report)
  (error (e)
    (format *error-output* "  路径安全报告写入跳过: ~A~%" e)))

;;; ── 项目路径与数据目录（开源友好：不写死任何本地路径） ──────

(defvar *project-root*
  (let ((here (or *load-truename* *compile-file-truename*)))
    (if here
        (uiop:pathname-parent-directory-pathname
         (uiop:pathname-directory-pathname here))
        (uiop:pathname-directory-pathname (uiop:getcwd))))
  "项目根目录（加载时动态计算：本文件所在 lisp/ 的上一级）。")

(defun project-root ()
  "返回项目根目录字符串（不含末尾斜杠）。可用环境变量 MYAGENT_ROOT 覆盖。"
  (let ((env (uiop:getenv "MYAGENT_ROOT")))
    (string-right-trim
     "/\\"
     (normalize-slashes
      (if (and env (> (length (trim-whitespace env)) 0))
          (resolve-path env)
          (namestring *project-root*))))))

(defun myagent-memory-dir ()
  "记忆目录：默认 <项目根>/memory；可用环境变量 MYAGENT_MEMORY_DIR 覆盖。"
  (let ((env (uiop:getenv "MYAGENT_MEMORY_DIR")))
    (string-right-trim
     "/\\"
     (normalize-slashes
      (if (and env (> (length (trim-whitespace env)) 0))
          (resolve-path env)
          (format nil "~A/memory" (project-root)))))))


(defun myagent-self-iteration-memory-dir ()
  "自省子 Agent 专属记忆目录：默认 <项目根>/.myagent/self-iteration-memory。
   可用环境变量 MYAGENT_SELF_ITERATION_MEMORY_DIR 覆盖。
   与主进程记忆（myagent-memory-dir）物理隔离，避免两边的经验互相污染。"
  (let ((env (uiop:getenv "MYAGENT_SELF_ITERATION_MEMORY_DIR")))
    (string-right-trim
     (list #\/ (code-char 92))
     (normalize-slashes
      (if (and env (> (length (trim-whitespace env)) 0))
          (resolve-path env)
          (format nil "~A/.myagent/self-iteration-memory" (project-root)))))))

;;; ── 大文件精确文本补丁（只改少量片段，无需整文件重写） ─────

(defun patch-text-normalize-eol (text crlf-p)
  "把 TEXT 的换行统一为 LF；CRLF-P 为真时统一为 CRLF。"
  (let ((s (substitute #\Newline #\Return (or text ""))))
    (if crlf-p
        (with-output-to-string (out)
          (loop for ch across s
                do (if (char= ch #\Newline)
                       (progn (write-char #\Return out)
                              (write-char #\Newline out))
                       (write-char ch out))))
        s)))

(defun patch-text-file (path find-text replace-text &key all)
  "在 PATH 指向的 UTF-8 文本文件中做精确子串替换。
   返回 (values 成功P 替换次数 说明)；ALL 为真时替换全部匹配，
   否则要求 FIND-TEXT 在文件中唯一出现。"
  (handler-case
      (let* ((pn (if (fboundp 'native-file-pathname)
                     (native-file-pathname path)
                     path))
             (content (with-open-file (in pn :direction :input :external-format :utf-8)
                        (with-output-to-string (out)
                          (let ((buf (make-string 8192)))
                            (loop for n = (read-sequence buf in)
                                  while (plusp n)
                                  do (write-string buf out :end n))))))
             (crlf-p (and (search (format nil "~C~C" #\Return #\Newline) content) t))
             (needle (patch-text-normalize-eol find-text crlf-p))
             (repl (patch-text-normalize-eol replace-text crlf-p)))
        (cond
          ((zerop (length needle))
           (values nil 0 "find 不能为空"))
          ((null (search needle content))
           (values nil 0 "未找到目标文本（请确认缩进与换行与文件内容完全一致）"))
          (t
           (let ((first (search needle content)))
             (if (and (not all)
                      (search needle content :start2 (+ first (length needle))))
                 (values nil 0 "目标文本出现多次，请提供更长的唯一片段，或设 all=true")
                 (let ((count 0) (pos 0))
                   ;; 这里直接覆写目标文件（不经临时文件替换），先留一份备份，
                   ;; 万一写入中途失败/被打断，仍可从 .myagent/backups 还原原内容。
                   (ignore-errors
                     (myagent-backup-current-file
                      (or (ignore-errors (uiop:native-namestring pn)) (princ-to-string pn))))
                   (with-open-file (out pn :direction :output
                                           :if-exists :supersede
                                           :external-format :utf-8)
                     (loop for hit = (search needle content :start2 pos)
                           while hit
                           do (write-string content out :start pos :end hit)
                              (write-string repl out)
                              (incf count)
                              (setf pos (+ hit (length needle))))
                     (write-string content out :start pos))
                   (values t count nil)))))))
    (error (e) (values nil 0 (format nil "~A" e)))))

