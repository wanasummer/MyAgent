;;;; lisp/json.lisp
;;;; 纯 Common Lisp 零依赖 JSON 解析器与序列化器 (RFC 8259)
;;;; 支持 UTF-8、代理对 (Emoji)、Hash-Table 对象、列表数组。
;;;;
;;;; 数据映射约定：
;;;;   JSON Object  <-> Hash-Table (:test 'equal)
;;;;   JSON Array   <-> List (nil 表示空数组 []) 或 Vector
;;;;   JSON String  <-> String
;;;;   JSON Number  <-> Integer / Double-Float
;;;;   JSON true    <-> t 或 :true
;;;;   JSON false   <-> :false
;;;;   JSON null    <-> :null

(in-package :cl-user)

;;; ── 便捷构造函数与访问器 ──────────────────────────────

(defun jobj (&rest kvs)
  "快速构建 JSON 对象 (equal hash-table)。用法: (jobj \"role\" \"user\" \"content\" \"hi\")"
  (when (oddp (length kvs))
    (error "jobj 期望偶数个键值参数，实际收到 ~D 个" (length kvs)))
  (let ((ht (make-hash-table :test 'equal)))
    (loop for (k v) on kvs by #'cddr
          do (setf (gethash (if (symbolp k) (string-downcase (symbol-name k)) (princ-to-string k)) ht) v))
    ht))

(defun jget (obj key &optional default)
  "从 JSON 对象 (hash-table) 中读取字段。"
  (if (hash-table-p obj)
      (gethash key obj default)
      default))

(defun (setf jget) (val obj key)
  "设置 JSON 对象 (hash-table) 中的字段。"
  (setf (gethash key obj) val))

(defun jtrue-p (val)
  "判断 JSON 值是否为真（非 nil、非 :false、非 :null）。"
  (and val (not (eq val :false)) (not (eq val :null))))

;;; ── JSON 序列化 (Encode) ──────────────────────────────

(defun write-json-string (str stream)
  "将 Lisp 字符串转义并写入流。"
  (write-char #\" stream)
  (loop for ch across str
        for code = (char-code ch)
        do (case ch
             (#\" (write-string "\\\"" stream))
             (#\\ (write-string "\\\\" stream))
             (#\Backspace (write-string "\\b" stream))
             (#\Page (write-string "\\f" stream))
             (#\Newline (write-string "\\n" stream))
             (#\Return (write-string "\\r" stream))
             (#\Tab (write-string "\\t" stream))
             (otherwise
              (if (< code 32)
                  (format stream "\\u~4,'0X" code)
                  (write-char ch stream)))))
  (write-char #\" stream))

(defparameter *json-encode-max-depth* 512
  "JSON 编码允许的最大嵌套深度，用于拦住循环引用与超深结构。")

(defparameter *json-float-max-digits* 17
  "浮点转 JSON 文本时尝试的最多有效数字位数，double-float 往返通常 17 位足够。")

(defun json-normalize-number-text (text)
  "把 ~G 输出整理成合法 JSON 数字文本：d/D 指数标记改为 e，小数点两侧补足数字。"
  (let* ((s (map 'string (lambda (ch)
                           (if (or (char= ch #\d) (char= ch #\D)) #\e ch))
                 text))
         (epos (position #\e s :test #'char-equal)))
    (cond
      ((and epos (plusp epos) (char= (char s (1- epos)) #\.))
       (concatenate 'string (subseq s 0 epos) "0" (subseq s epos)))
      ((and (null epos) (plusp (length s))
            (char= (char s (1- (length s))) #\.))
       (concatenate 'string s "0"))
      ((and (null epos) (not (find #\. s)))
       (concatenate 'string s ".0"))
      (t s))))

(defun json-float-string (value)
  "把实数编码为 JSON 数字的最短可往返文本；超大/超小指数用 e 表示，不写数百位整数段。"
  (let ((d (coerce value 'double-float)))
    (unless (= d d)
      (error "JSON 不支持 NaN 数值"))
    (unless (<= (- most-positive-double-float) d most-positive-double-float)
      (error "JSON 不支持无穷大数值: ~S" value))
    (let ((*read-default-float-format* 'double-float)
          (*read-base* 10)
          (*read-eval* nil))
      (loop for digits from 1 to *json-float-max-digits*
            for candidate = (json-normalize-number-text
                             (format nil "~,vG" digits d))
            when (handler-case (= d (read-from-string candidate))
                   (error () nil))
              return candidate
            finally (return (json-normalize-number-text
                             (format nil "~,17G" d)))))))

(defun json-list-cycle-p (list)
  "纯函数：用 Floyd 判圈检测列表 cdr 链是否存在环，避免循环列表编码时无限循环。"
  (let ((slow list)
        (fast list))
    (loop
      (setf fast (cdr fast))
      (unless (consp fast) (return nil))
      (setf fast (cdr fast))
      (setf slow (cdr slow))
      (unless (consp fast) (return nil))
      (when (eq slow fast) (return t)))))

(defun write-json-value (val stream &optional (depth 0))
  "将 Lisp 值序列化为 JSON 写入 stream；超过 *json-encode-max-depth* 时报错而非栈溢出。"
  (when (> depth *json-encode-max-depth*)
    (error "JSON 编码嵌套超限（>~D），可能存在循环引用" *json-encode-max-depth*))
  (cond
    ((or (eq val t) (eq val :true))
     (write-string "true" stream))
    ((eq val :false)
     (write-string "false" stream))
    ((eq val :null)
     (write-string "null" stream))
    ((null val)
     (write-string "[]" stream))
    ((stringp val)
     (write-json-string val stream))
    ((integerp val)
     (format stream "~D" val))
    ((realp val)
     (write-string (json-float-string val) stream))
    ((symbolp val)
     (write-json-string (string-downcase (symbol-name val)) stream))
    ((hash-table-p val)
     (write-char #\{ stream)
     (let ((first t))
       (maphash (lambda (k v)
                  (unless first (write-char #\, stream))
                  (setf first nil)
                  (write-json-string (cond ((stringp k) k)
                                           ((symbolp k) (string-downcase (symbol-name k)))
                                           (t (princ-to-string k)))
                                    stream)
                  (write-char #\: stream)
                  (write-json-value v stream (1+ depth)))
                val))
     (write-char #\} stream))
    ((listp val)
     (when (json-list-cycle-p val)
       (error "JSON 编码检测到循环列表引用，无法序列化"))
     (write-char #\[ stream)
     (loop for (item . rest) on val
           do (write-json-value item stream (1+ depth))
              (cond ((null rest))
                    ((consp rest) (write-char #\, stream))
                    (t (error "JSON 编码不支持非正规列表（dotted list），尾部为 ~S" rest))))
     (write-char #\] stream))
    ((vectorp val)
     (write-char #\[ stream)
     (loop for i from 0 below (length val)
           do (when (> i 0) (write-char #\, stream))
              (write-json-value (aref val i) stream (1+ depth)))
     (write-char #\] stream))
    (t
     (write-json-string (princ-to-string val) stream))))

(defun json-encode (val)
  "将 Lisp 数据结构编码为 JSON 字符串。"
  (with-output-to-string (s)
    (write-json-value val s)))

;;; ── JSON 解析 (Decode) ────────────────────────────────

(defun json-whitespace-p (ch)
  (and ch (member ch '(#\Space #\Tab #\Newline #\Return))))

(defun skip-json-whitespace (str pos len)
  (loop while (and (< pos len) (json-whitespace-p (char str pos)))
        do (incf pos))
  pos)

(defun parse-hex4 (str pos len)
  (when (> (+ pos 4) len)
    (error "JSON 字符串 \\u 转义不完整，位置 ~D" pos))
  (let ((end (+ pos 4)))
    (unless (loop for i from pos below end
                  always (digit-char-p (char str i) 16))
      (error "JSON 转义序列含非十六进制字符，位置 ~D" pos))
    (parse-integer str :start pos :end end :radix 16)))

(defun json-push-codepoint (code out)
  "把码点写入可变字符向量；孤立代理对等非法码点给出可读错误而非类型错误。"
  (let ((ch (and (integerp code) (code-char code))))
    (unless ch
      (error "JSON 字符串含非法码点 #x~X（孤立代理对）" code))
    (vector-push-extend ch out)))

(defun parse-json-string (str pos len)
  "从 pos (指向起始双引号之后) 解析 JSON 字符串，返回 (values string new-pos)。"
  (let ((out (make-array 32 :element-type 'character :fill-pointer 0 :adjustable t)))
    (loop
      (when (>= pos len)
        (error "JSON 字符串未闭合"))
      (let ((ch (char str pos)))
        (incf pos)
        (when (< (char-code ch) 32)
          (error "JSON 字符串含未转义控制字符 #x~X，位置 ~D" (char-code ch) (1- pos)))
        (cond
          ((char= ch #\")
           (return (values (copy-seq out) pos)))
          ((char= ch #\\)
           (when (>= pos len)
             (error "JSON 转义序列未完成"))
           (let ((esc (char str pos)))
             (incf pos)
             (case esc
               (#\" (vector-push-extend #\" out))
               (#\\ (vector-push-extend #\\ out))
               (#\/ (vector-push-extend #\/ out))
               (#\b (vector-push-extend #\Backspace out))
               (#\f (vector-push-extend #\Page out))
               (#\n (vector-push-extend #\Newline out))
               (#\r (vector-push-extend #\Return out))
               (#\t (vector-push-extend #\Tab out))
               (#\u
                (let ((code1 (parse-hex4 str pos len)))
                  (incf pos 4)
                  ;; 处理 UTF-16 代理对 (Surrogate Pair: D800..DBFF + DC00..DFFF)
                  (if (and (<= #xD800 code1 #xDBFF)
                           (<= (+ pos 6) len)
                           (char= (char str pos) #\\)
                           (char= (char str (+ pos 1)) #\u))
                      (let ((code2 (parse-hex4 str (+ pos 2) len)))
                        (if (<= #xDC00 code2 #xDFFF)
                            (let ((full-code (+ #x10000
                                                (ash (- code1 #xD800) 10)
                                                (- code2 #xDC00))))
                              (incf pos 6)
                              (json-push-codepoint full-code out))
                            (json-push-codepoint code1 out)))
                      (json-push-codepoint code1 out))))
               (otherwise
                (error "JSON 字符串含非法转义字符 ~C，位置 ~D" esc (1- pos))))))
          (t
           (vector-push-extend ch out)))))))

(defun parse-json-number (str pos len)
  "解析 JSON 数字，返回 (values number new-pos)；强制十进制，避免受 *read-base* 影响。"
  (let ((start pos)
        (is-float nil)
        (*read-base* 10))
    (when (and (< pos len) (char= (char str pos) #\-))
      (incf pos))
    ;; 整数部分：必须有数字，且不允许前导零后跟更多数字
    (cond
      ((and (< pos len) (char= (char str pos) #\0))
       (incf pos)
       (when (and (< pos len) (digit-char-p (char str pos)))
         (error "JSON 数字不允许前导零，位置 ~D" start)))
      ((and (< pos len) (digit-char-p (char str pos)))
       (loop while (and (< pos len) (digit-char-p (char str pos)))
             do (incf pos)))
      (t
       (error "JSON 数字缺少整数部分，位置 ~D" start)))
    (when (and (< pos len) (char= (char str pos) #\.))
      (setf is-float t)
      (incf pos)
      (unless (and (< pos len) (digit-char-p (char str pos)))
        (error "JSON 数字小数点后缺少数字，位置 ~D" start))
      (loop while (and (< pos len) (digit-char-p (char str pos)))
            do (incf pos)))
    (when (and (< pos len) (member (char str pos) '(#\e #\E)))
      (setf is-float t)
      (incf pos)
      (when (and (< pos len) (member (char str pos) '(#\+ #\-)))
        (incf pos))
      (unless (and (< pos len) (digit-char-p (char str pos)))
        (error "JSON 数字指数部分缺少数字，位置 ~D" start))
      (loop while (and (< pos len) (digit-char-p (char str pos)))
            do (incf pos)))
    (let ((num-str (subseq str start pos)))
      (when (or (zerop (length num-str))
                (string= num-str "-")
                (member (char num-str (1- (length num-str))) '(#\. #\e #\E #\+ #\-)))
        (error "JSON 数字格式非法: '~A'，位置 ~D" num-str start))
      (if is-float
          (let ((*read-default-float-format* 'double-float)
                (*read-eval* nil))
            (handler-case (values (read-from-string num-str) pos)
              (error (e)
                (error "JSON 数字解析失败: '~A'，位置 ~D，原因 ~A" num-str start e))))
          (values (parse-integer num-str) pos)))))

(defparameter *json-decode-max-depth* 256
  "JSON 解码允许的最大嵌套深度，拦住超深数组/对象导致的栈溢出。")

(defun parse-json-value (str pos len &optional (depth 0))
  "从 pos 解析任意 JSON 值，返回 (values val new-pos)；超过 *json-decode-max-depth* 时报错而非栈溢出。"
  (when (> depth *json-decode-max-depth*)
    (error "JSON 解码嵌套超限（>~D），疑似病态深层结构" *json-decode-max-depth*))
  (setf pos (skip-json-whitespace str pos len))
  (when (>= pos len)
    (error "JSON 意外结束"))
  (let ((ch (char str pos)))
    (cond
      ;; String
      ((char= ch #\")
       (parse-json-string str (1+ pos) len))
      ;; Object
      ((char= ch #\{)
       (let ((ht (make-hash-table :test 'equal)))
         (incf pos)
         (setf pos (skip-json-whitespace str pos len))
         (when (and (< pos len) (char= (char str pos) #\}))
           (return-from parse-json-value (values ht (1+ pos))))
         (loop
           (setf pos (skip-json-whitespace str pos len))
           (unless (and (< pos len) (char= (char str pos) #\"))
             (error "JSON 对象期望字符串键，位置 ~D" pos))
           (multiple-value-bind (key next-pos)
               (parse-json-string str (1+ pos) len)
             (setf pos (skip-json-whitespace str next-pos len))
             (unless (and (< pos len) (char= (char str pos) #\:))
               (error "JSON 对象期望 ':'，位置 ~D" pos))
             (multiple-value-bind (val val-pos)
                 (parse-json-value str (1+ pos) len (1+ depth))
               (setf (gethash key ht) val)
               (setf pos (skip-json-whitespace str val-pos len))
               (when (>= pos len)
                 (error "JSON 对象未闭合"))
               (let ((sep (char str pos)))
                 (incf pos)
                 (cond
                   ((char= sep #\}) (return (values ht pos)))
                   ((char= sep #\,))
                   (t (error "JSON 对象期望 ',' 或 '}'，实际为 ~C，位置 ~D" sep (1- pos))))))))))
      ;; Array
      ((char= ch #\[)
       (let ((items nil))
         (incf pos)
         (setf pos (skip-json-whitespace str pos len))
         (when (and (< pos len) (char= (char str pos) #\]))
           (return-from parse-json-value (values nil (1+ pos))))
         (loop
           (multiple-value-bind (val next-pos)
               (parse-json-value str pos len (1+ depth))
             (push val items)
             (setf pos (skip-json-whitespace str next-pos len))
             (when (>= pos len)
               (error "JSON 数组未闭合"))
             (let ((sep (char str pos)))
               (incf pos)
               (cond
                 ((char= sep #\]) (return (values (nreverse items) pos)))
                 ((char= sep #\,))
                 (t (error "JSON 数组期望 ',' 或 ']'，实际为 ~C，位置 ~D" sep (1- pos)))))))))
      ;; true
      ((and (<= (+ pos 4) len) (string= str "true" :start1 pos :end1 (+ pos 4)))
       (values t (+ pos 4)))
      ;; false
      ((and (<= (+ pos 5) len) (string= str "false" :start1 pos :end1 (+ pos 5)))
       (values :false (+ pos 5)))
      ;; null
      ((and (<= (+ pos 4) len) (string= str "null" :start1 pos :end1 (+ pos 4)))
       (values :null (+ pos 4)))
      ;; Number
      ((or (char= ch #\-) (digit-char-p ch))
       (parse-json-number str pos len))
      (t
       (error "非法 JSON 字符 '~C' 在位置 ~D" ch pos)))))

(defun json-decode (str)
  "将 JSON 字符串解析为 Lisp 数据结构。"
  (unless (stringp str)
    (error "json-decode 期望字符串，实际为 ~S" (type-of str)))
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return #\ufeff) str)))
    (when (zerop (length trimmed))
      (error "空 JSON 字符串"))
    (multiple-value-bind (val end-pos)
        (parse-json-value trimmed 0 (length trimmed))
      (let ((trailing (skip-json-whitespace trimmed end-pos (length trimmed))))
        (when (< trailing (length trimmed))
          (error "JSON 值后存在多余内容，位置 ~D" trailing))
        (values val)))))

;;; ── 解码失败定位诊断（纯函数，只读）──────────────────

(defun json-error-snippet (str pos &optional (radius 10))
  "纯函数：返回 pos 处的偏移、行列与前后 radius 个字符片段，不改动入参、不写盘。"
  (unless (stringp str)
    (error "json-error-snippet 期望字符串，实际为 ~S" (type-of str)))
  (let* ((len (length str))
         (p (max 0 (min (or pos 0) len)))
         (line 1)
         (col 1))
    (dotimes (i p)
      (if (char= (char str i) #\Newline)
          (progn (incf line) (setf col 1))
          (incf col)))
    (list :offset p
          :line line
          :column col
          :before (subseq str (max 0 (- p radius)) p)
          :after (subseq str p (min len (+ p radius))))))

(defun json-error-offset-from-message (message)
  "纯函数：从错误文本的「位置 N」提取偏移，缺失时返回 nil。"
  (when (stringp message)
    (let ((start (search "位置 " message)))
      (when start
        (multiple-value-bind (n end)
            (parse-integer message :start (+ start (length "位置 ")) :junk-allowed t)
          (declare (ignore end))
          n)))))

(defun json-repair-hints (str)
  "纯函数：扫描 JSON 文本，对非法转义 / 尾逗号 / 未闭合字符串返回首个机读修法建议，合法或非字符串返回 nil。"
  (when (and (stringp str) (plusp (length str)))
    (let ((len (length str))
          (i 0)
          (in-string nil)
          (escaped nil)
          (string-start 0)
          (hint nil))
      (loop while (and (< i len) (null hint)) do
        (let ((ch (char str i)))
          (cond
            (escaped
             (cond
               ((char= ch #\u)
                (unless (and (<= (+ i 4) (1- len))
                             (loop for k from (1+ i) below (+ i 5)
                                   always (digit-char-p (char str k) 16)))
                  (setf hint (list :code :bad-unicode-escape
                                   :offset (1- i)
                                   :length 6
                                   :suggest "修正四位十六进制或删除该转义"))))
               ((not (find ch '(#\\ #\" #\/ #\b #\f #\n #\r #\t) :test #'char=))
                (setf hint (list :code :illegal-escape
                                 :offset (1- i)
                                 :suggest "删除反斜杠或改用合法转义序列"))))
             (setf escaped nil))
            (in-string
             (cond ((char= ch #\\) (setf escaped t))
                   ((char= ch #\") (setf in-string nil))
                   ((< (char-code ch) 32)
                    (setf hint (list :code :control-char
                                     :offset i
                                     :length 1
                                     :suggest "转义或删除字符串内未转义控制字符")))))
            ((char= ch #\") (setf in-string t) (setf string-start i))
            ((char= ch #\,)
             (let ((j (position-if-not
                       (lambda (c) (find c '(#\Space #\Tab #\Newline #\Return)))
                       str :start (1+ i))))
               (when (and j (or (char= (char str j) #\}) (char= (char str j) #\])))
                 (setf hint (list :code :trailing-comma
                                  :offset i
                                  :suggest "删除该逗号")))))
            (t nil)))
        (incf i))
      (or hint
          (when in-string
            (list :code :unclosed-string
                  :offset string-start
                  :suggest "在文本末尾补齐双引号"))))))

(defun json-leading-trim-count (str)
  "纯函数：返回 json-decode 前导裁剪会跳过的字符数（空格/制表/换行/回车/BOM），非字符串返回 0。"
  (if (stringp str)
      (or (position-if-not
           (lambda (c) (find c '(#\Space #\Tab #\Newline #\Return #\ufeff) :test #'char=))
           str)
          (length str))
      0))

(defun json-repair-preview (str &optional (hint (json-repair-hints str)))
  "纯函数：按首个修复 hint 生成候选文本并用 json-decode 复核，返回只读预览 plist；不修改入参、不写盘。"
  (when (and (stringp str) hint)
    (let* ((code (getf hint :code))
           (offset (getf hint :offset))
           (len (length str))
           (candidate
             (cond
               ((eq code :unclosed-string)
                (concatenate 'string str (string (code-char 34))))
               ((and (eq code :bad-unicode-escape)
                     (integerp offset)
                     (<= 0 offset)
                     (< offset len))
                (let ((escape-end (min len (+ offset 2))))
                  (loop while (and (< escape-end len)
                                   (< escape-end (min len (+ offset 6)))
                                   (digit-char-p (char str escape-end) 16))
                        do (incf escape-end))
                  (concatenate 'string
                               (subseq str 0 offset)
                               (subseq str escape-end))))
               ((and (integerp offset) (<= 0 offset) (< offset len))
                (concatenate 'string (subseq str 0 offset) (subseq str (1+ offset))))
               (t nil))))
      (when candidate
        (let ((ok (handler-case (progn (json-decode candidate) t)
                    (error () nil))))
          (list :hint-code code
                :offset offset
                :candidate candidate
                :decoded-ok ok
                :before-length len
                :after-length (length candidate)))))))

(defun json-decode-diagnostic (str)
  "尝试解码：成功返回 (:ok t :value V)；失败返回含偏移、行列与上下文的诊断 plist，不改变 json-decode 行为。"
  (handler-case
      (list :ok t :value (json-decode str))
    (error (e)
      (let* ((msg (princ-to-string e))
             (raw (json-error-offset-from-message msg))
             (lead (json-leading-trim-count str))
             (pos (if (stringp str)
                      (max 0 (min (length str) (+ lead (or raw (length str)))))
                      (or raw 0)))
             (snip (and (stringp str) (json-error-snippet str pos))))
        (list :ok nil
              :error msg
              :offset (getf snip :offset)
              :line (getf snip :line)
              :column (getf snip :column)
              :before (getf snip :before)
              :after (getf snip :after)
              :hints (json-repair-hints str)
              :repair-preview (json-repair-preview str))))))

(defun json-diagnostic-smoke ()
  "冒烟：非法十六进制转义、截断、尾随内容三类坏 JSON 均须产出偏移与前后片段。"
  (dolist (sample (list (cons "bad-escape" "{\"a\":\"\\u12G4\"}")
                        (cons "truncated" "{\"a\": [1, 2")
                        (cons "trailing" "{\"a\":1} x")))
    (let ((d (json-decode-diagnostic (cdr sample))))
      (unless (and (null (getf d :ok))
                   (integerp (getf d :offset))
                   (integerp (getf d :line))
                   (integerp (getf d :column))
                   (stringp (getf d :before))
                   (stringp (getf d :after)))
        (error "JSON 诊断冒烟失败: ~A -> ~S" (car sample) d))))
  (let* ((bad "{\"a\":\"\\u12G4\"}")
         (d (json-decode-diagnostic bad))
         (p (getf d :repair-preview)))
    (unless (and (eq (getf p :hint-code) :bad-unicode-escape)
                 (getf p :decoded-ok))
      (error "JSON 非法 \\u 转义修复预览冒烟失败: ~S" d)))
  t)

;;; ── 编解码往返样例探针（纯函数，只读）─────────────────

(defparameter *json-roundtrip-samples*
  (list (cons "escape-quote" "a\"b\\c")
        (cons "control-tab" (string #\Tab))
        (cons "emoji-surrogate" "😀🚀")
        (cons "cjk" "中文测试")
        (cons "large-float" 1.2345678901234567d0)
        (cons "tiny-float" 1.0d-300)
        (cons "int-boundary" 9007199254740993)
        (cons "neg-int" -9007199254740993)
        (cons "zero" 0))
  "往返探针样例集：转义、代理对、超大浮点与整数边界。")

(defun json-roundtrip-fixture-snapshot ()
  "纯函数：把当前样例的编码文本固化为 (名称 . 文本) 夹具，不写盘。"
  (loop for (name . value) in *json-roundtrip-samples*
        collect (cons name (json-encode value))))

(defun json-roundtrip-fixture-drift (baseline &optional (current (json-roundtrip-fixture-snapshot)))
  "纯函数：逐条比较基线夹具与当前编码文本，返回差异列表；无漂移返回 NIL，
每一项形如 (:name 名称 :expect 旧文本 :actual 新文本)。"
  (let ((cur (copy-alist current)))
    (loop for (name . old) in baseline
          for hit = (assoc name cur :test #'string=)
          unless (and hit (string= old (cdr hit)))
            collect (list :name name :expect old :actual (cdr hit)))))

(defun json-roundtrip-fixture-smoke ()
  "自检：篡改一条基线后断言恰好检出该条漂移，返回 T 或 NIL；失败时打印样例名与新旧文本。"
  (let* ((baseline (json-roundtrip-fixture-snapshot))
         (target (first baseline)))
    (if (null target)
        t
        (let* ((name (car target))
               (old (cdr target))
               (mutated (copy-alist baseline))
               (new (concatenate 'string old "x"))
               (drift nil))
          (setf (cdr (assoc name mutated :test #'string=)) new)
          (setf drift (json-roundtrip-fixture-drift baseline mutated))
          (if (and (= 1 (length drift))
                   (string= name (getf (first drift) :name))
                   (string= old (getf (first drift) :expect))
                   (string= new (getf (first drift) :actual)))
              t
              (progn
                (format *error-output*
                        "~&[json] 夹具漂移自检失败: 样例 ~A 旧 ~S 新 ~S 差异 ~S~%"
                        name old new drift)
                nil))))))

(defparameter *json-roundtrip-fixture-smoke-result*
  (json-roundtrip-fixture-smoke)
  "加载期夹具漂移自检结果：T 通过；失败时已打印样例名与新旧文本。")

(defun json-roundtrip-equal-p (a b)
  "纯函数：比较解码结果与原值；浮点按双精度容差比，其余用 equal。"
  (cond
    ((and (realp a) (realp b) (not (integerp a)) (not (integerp b)))
     (let ((x (coerce a 'double-float)) (y (coerce b 'double-float)))
       (or (= x y)
           (<= (abs (- x y)) (* 1d-15 (max 1d0 (abs x)))))))
    ((and (integerp a) (integerp b)) (= a b))
    (t (equal a b))))

(defun json-fuzz-next (state)
  "纯函数：线性同余伪随机数发生器，返回 (values 新状态 数值)。"
  (let ((next (mod (+ (* 1103515245 state) 12345) 2147483648)))
    (values next next)))

(defun json-fuzz-string (state)
  "纯函数：按状态生成短字符串，返回 (values 字符串 新状态)。"
  (multiple-value-bind (st n) (json-fuzz-next state)
    (let ((chars "abcXYZ019_-中😀")
          (len (mod n 8))
          (out (make-string-output-stream)))
      (dotimes (i len)
        (multiple-value-bind (st2 idx) (json-fuzz-next st)
          (setf st st2)
          (write-char (char chars (mod idx (length chars))) out)))
      (values (get-output-stream-string out) st))))

(defun json-fuzz-scalar (state)
  "纯函数：生成标量，返回 (values 值 新状态)。"
  (multiple-value-bind (st n) (json-fuzz-next state)
    (case (mod n 6)
      (0 (values n st))
      (1 (values (- n) st))
      (2 (values (/ (coerce n 'double-float) 7d0) st))
      (3 (json-fuzz-string st))
      (4 (values t st))
      (t (values (if (evenp n) :false :null) st)))))

(defun json-fuzz-value (state depth)
  "纯函数：生成嵌套 JSON 值，返回 (values 值 新状态)。"
  (multiple-value-bind (st roll) (json-fuzz-next state)
    (if (or (<= depth 0) (< (mod roll 10) 4))
        (json-fuzz-scalar st)
        (multiple-value-bind (st2 n) (json-fuzz-next st)
          (if (< (mod roll 10) 7)
              (let ((items nil) (st3 st2))
                (dotimes (i (mod n 4))
                  (multiple-value-bind (v next) (json-fuzz-value st3 (1- depth))
                    (push v items) (setf st3 next)))
                (values (nreverse items) st3))
              (let ((ht (make-hash-table :test 'equal)) (st3 st2))
                (dotimes (i (mod n 3))
                  (multiple-value-bind (v next) (json-fuzz-value st3 (1- depth))
                    (setf (gethash (format nil "k~D" i) ht) v)
                    (setf st3 next)))
                (values ht st3)))))))

(defun json-fuzz-canonical (v)
  "纯函数：把值转为键序稳定的可复核文本，供指纹与最小样例输出。"
  (cond
    ((hash-table-p v)
     (let ((keys nil))
       (maphash (lambda (k ignored) (declare (ignore ignored)) (push k keys)) v)
       (format nil "(obj ~{~A~^ ~})"
               (mapcar (lambda (k)
                         (format nil "~A:~A" k (json-fuzz-canonical (gethash k v))))
                       (sort keys #'string<)))))
    ((and (listp v) (not (stringp v)))
     (format nil "[~{~A~^ ~}]" (mapcar #'json-fuzz-canonical v)))
    ((stringp v) (format nil "~S" v))
    (t (format nil "~S" v))))

(defun json-fuzz-deep-equal-p (a b)
  "纯函数：递归比较含 hash-table 的解码结果，浮点沿用容差比较。"
  (cond
    ((and (vectorp a) (vectorp b)
          (not (stringp a)) (not (stringp b)))
     (and (= (length a) (length b))
          (loop for i below (length a)
                always (json-fuzz-deep-equal-p (aref a i) (aref b i)))))
    ((and (vectorp a) (listp b) (not (stringp a)) (not (stringp b)))
     (json-fuzz-deep-equal-p (coerce a 'list) b))
    ((and (listp a) (vectorp b) (not (stringp a)) (not (stringp b)))
     (json-fuzz-deep-equal-p a (coerce b 'list)))
    ((and (hash-table-p a) (hash-table-p b))
     (and (= (hash-table-count a) (hash-table-count b))
          (loop for k being the hash-keys of a using (hash-value v)
                always (multiple-value-bind (v2 found) (gethash k b)
                         (and found (json-fuzz-deep-equal-p v v2))))))
    ((and (listp a) (listp b) (not (stringp a)) (not (stringp b)))
     (and (= (length a) (length b))
          (loop for x in a for y in b always (json-fuzz-deep-equal-p x y))))
    ((and (stringp a) (stringp b)) (string= a b))
    ((and (numberp a) (numberp b)) (json-roundtrip-equal-p a b))
    (t (equal a b))))

(defun json-fuzz-fingerprint (pairs)
  "纯函数：对 (名称 . 规范化文本) 列表生成稳定指纹。"
  (format nil "~{~A~^;~}"
          (mapcar (lambda (p) (format nil "~A=~A" (car p) (cdr p))) pairs)))

(defun json-fuzz-reproduces-p (value)
  "纯函数：该值经过 encode->decode 后是否仍不一致。"
  (handler-case
      (not (json-fuzz-deep-equal-p value (json-decode (json-encode value))))
    (error () t)))

(defun json-fuzz-shrink-candidates (value)
  "纯函数：返回规模更小的候选值列表，用于把差异缩到最小。"
  (cond
    ((hash-table-p value)
     (let ((keys nil))
       (maphash (lambda (k ignored) (declare (ignore ignored)) (push k keys)) value)
       (loop for k in keys
             collect (let ((copy (make-hash-table :test 'equal)))
                       (maphash (lambda (k2 v2)
                                  (unless (equal k2 k) (setf (gethash k2 copy) v2)))
                                value)
                       copy))))
    ((and (listp value) (not (stringp value)))
     (loop for i below (length value)
           collect (append (subseq value 0 i) (subseq value (1+ i)))))
    (t nil)))

(defun json-fuzz-shrink (value &optional (budget 40))
  "纯函数：反复尝试更小候选，直到差异不再复现或预算用尽。"
  (if (<= budget 0)
      value
      (let ((cand (find-if #'json-fuzz-reproduces-p
                           (json-fuzz-shrink-candidates value))))
        (if cand (json-fuzz-shrink cand (1- budget)) value))))

;;; ── 编码缺陷注入基准：固定种子描述符（纯函数，只读）─────────

(defparameter *json-defect-kinds*
  '((:escape . 11) (:surrogate . 23) (:float-tail . 37) (:depth . 53) (:control . 71))
  "五类编码缺陷及固定种子盐值：转义、代理对、浮点尾数、深度、控制字符。")

(defun json-defect-injection-plan (&key (seed 20261114))
  "纯函数：按固定种子为五类编码缺陷各生成一条注入描述符。
返回列表，每项形如 (:kind 类别 :seed 种子 :mutation 注入文本 :expect-probe T)。
不编码、不解码、不写盘、不改全局变量，同一种子连续两次调用指纹一致。"
  (loop for (kind . salt) in *json-defect-kinds*
        collect (list :kind kind
                      :seed (mod (+ seed salt) 2147483648)
                      :mutation (case kind
                                  (:escape (concatenate 'string (string (code-char 92)) (string (code-char 34))))
                                  (:surrogate (concatenate 'string (string (code-char 92)) "uD83D"))
                                  (:float-tail "1.2345678901234567e-300")
                                  (:depth "[[[[[[[[[[0]]]]]]]]]]")
                                  (:control (string (code-char 1)))
                                  (t "?"))
                      :expect-probe t)))

(defparameter *json-defect-injection-plan*
  (json-defect-injection-plan)
  "加载期固化五类缺陷注入描述符，供下一轮真实注入与最小样例收缩复用。")

(defparameter *json-defect-injection-plan-fingerprint*
  (let ((a (sxhash (json-defect-injection-plan)))
        (b (sxhash (json-defect-injection-plan))))
    (unless (= a b)
      (format *error-output* "~&[json] 注入描述符指纹不稳定: ~D vs ~D~%" a b))
    a)
  "五类注入描述符的稳定指纹；两次生成不一致时加载期打印告警。")

;;; ── 编码缺陷最小样例收缩：五类探针 + 贪心收缩（纯函数，只读）─────────

(defun json-defect-char-code (ch)
  "纯函数：返回字符码点，非字符返回 -1，供控制字符探针使用。"
  (if (characterp ch) (char-code ch) -1))

(defun json-defect-nesting-depth (text)
  "纯函数：统计文本中方括号的最大嵌套深度，供深度类缺陷探针使用。"
  (let ((depth 0) (max-depth 0))
    (loop for ch across text
          do (cond ((char= ch #\[) (incf depth) (setf max-depth (max max-depth depth)))
                   ((char= ch #\]) (setf depth (max 0 (1- depth))))))
    max-depth))

(defun json-defect-probe-detects-p (kind text)
  "纯函数：按类别断言文本仍保留对应编码缺陷，供收缩时判定最小样例是否仍可检出。"
  (and (stringp text)
       (plusp (length text))
       (case kind
         (:escape (search (concatenate 'string (string (code-char 92)) (string (code-char 34))) text))
         (:surrogate (search (concatenate 'string (string (code-char 92)) "uD83D") text))
         (:float-tail (let ((dot (position #\. text)))
                        (and dot
                             (> (count-if #'digit-char-p (subseq text (1+ dot))) 15))))
         (:depth (>= (json-defect-nesting-depth text) 8))
         (:control (find-if (lambda (ch) (< (json-defect-char-code ch) 32)) text))
         (t nil))))

(defun json-defect-shrink-text (kind text &optional (budget 64))
  "纯函数：贪心删除字符，直到缺陷不再被探针检出或预算用尽，返回单条最小样例。"
  (if (or (<= budget 0) (<= (length text) 1))
      text
      (let ((cand (loop for i below (length text)
                        for shorter = (concatenate 'string (subseq text 0 i) (subseq text (1+ i)))
                        when (json-defect-probe-detects-p kind shorter)
                          return shorter)))
        (if cand (json-defect-shrink-text kind cand (1- budget)) text))))

(defun json-defect-minimal-samples (&key (seed 20261114))
  "纯函数：对五类注入描述符各断言探针检出并收缩为单条最小样例。
返回 :ok、:samples（含类别、种子、检出标记与最小样例）与稳定 :fingerprint；不写盘、不改入参。"
  (let ((rows (loop for desc in (json-defect-injection-plan :seed seed)
                    for kind = (getf desc :kind)
                    for mutation = (getf desc :mutation)
                    for detected = (and (json-defect-probe-detects-p kind mutation) t)
                    collect (list :kind kind
                                  :seed (getf desc :seed)
                                  :detected detected
                                  :minimal (and detected (json-defect-shrink-text kind mutation))))))
    (list :ok (every (lambda (row) (getf row :detected)) rows)
          :samples rows
          :fingerprint (json-fuzz-fingerprint
                        (mapcar (lambda (row)
                                  (cons (string-downcase (symbol-name (getf row :kind)))
                                        (format nil "~A|~A"
                                                (getf row :detected)
                                                (getf row :minimal))))
                                rows)))))

(let ((report (json-defect-minimal-samples)))
  (unless (getf report :ok)
    (format *error-output* "~&[json] 缺陷最小样例收缩未全部检出: ~S~%"
            (getf report :samples))))

(defun json-roundtrip-fuzz-probe (&key (count 200) (seed 20261114) (depth 3))
  "纯函数：固定种子生成嵌套结构做往返比对，输出最小差异与稳定指纹；不写盘、不改入参。"
  (let ((state seed) (pairs nil) (mismatches nil))
    (dotimes (i count)
      (multiple-value-bind (value next-state) (json-fuzz-value state depth)
        (setf state next-state)
        (let* ((name (format nil "fuzz-~D" i))
               (text (json-encode value))
               (decoded (handler-case (list t (json-decode text)) (error () nil)))
               (ok (and decoded (json-fuzz-deep-equal-p value (second decoded)))))
          (push (cons name (json-fuzz-canonical value)) pairs)
          (unless ok
            (let ((minimal (json-fuzz-shrink value)))
              (push (list :name name
                          :expect (json-fuzz-canonical minimal)
                          :text (json-encode minimal)
                          :actual (handler-case
                                      (json-fuzz-canonical (json-decode (json-encode minimal)))
                                    (error () "decode-error")))
                    mismatches))))))
    (list :ok (null mismatches)
          :count count
          :seed seed
          :fingerprint (json-fuzz-fingerprint (nreverse pairs))
          :mismatches (nreverse mismatches))))

(defun json-roundtrip-probe ()
  "冒烟：样例集跑 encode->decode 往返比对，失败时打印样例名、码点与新旧文本，返回 t。"
  (dolist (sample *json-roundtrip-samples*)
    (let* ((name (car sample))
           (orig (cdr sample))
           (text (json-encode orig))
           (back (handler-case (json-decode text)
                   (error (e)
                     (error "JSON 往返解码失败 [~A] 文本=~S 原因=~A" name text e)))))
      (unless (json-roundtrip-equal-p orig back)
        (error "JSON 往返不一致 [~A] 原值=~S 码点=~S 文本=~S 回读=~S"
               name orig (and (stringp orig) (map 'list #'char-code orig))
               text back))))
  t)

(handler-case (json-roundtrip-probe)
  (error (e) (format *error-output* "~&[json] 往返自检失败: ~A~%" e)))

(let ((fuzz (json-roundtrip-fuzz-probe)))
  (unless (getf fuzz :ok)
    (format *error-output* "~&[json] 模糊往返检出 ~D 条差异，首条 ~S~%"
            (length (getf fuzz :mismatches)) (first (getf fuzz :mismatches)))))

(defun json-number-strictness-smoke ()
  "冒烟：RFC 8259 非法数字写法必须拒绝，合法写法必须通过。"
  (dolist (bad (list "-.5" "1.e5" "2.e-3" "01" "-01" "1e" "1e+" "." "-"))
    (unless (handler-case (progn (json-decode bad) nil) (error () t))
      (error "JSON 数字严格性冒烟失败：应拒绝 ~S 却被接受" bad)))
  (dolist (good (list "0" "-0" "1.5" "1e3" "1E-3" "0.0" "-12.25e+2"))
    (unless (realp (json-decode good))
      (error "JSON 数字严格性冒烟失败：应接受 ~S" good)))
  t)

(handler-case (json-number-strictness-smoke)
  (error (e) (format *error-output* "~&[json] 数字严格性自检失败: ~A~%" e)))

(defun json-diagnostic-leading-space-smoke ()
  "自检：前导空白不能让失败偏移错位；尾随 x 的偏移须落在原文的 x 上。"
  (let* ((text "   {\"a\":1} x")
         (d (json-decode-diagnostic text))
         (off (getf d :offset)))
    (unless (and (null (getf d :ok))
                 (integerp off)
                 (<= 0 off (1- (length text)))
                 (char= (char text off) #\x))
      (error "JSON 前导空白诊断偏移自检失败: ~S" d))
    t))

(handler-case (json-diagnostic-leading-space-smoke)
  (error (e) (format *error-output* "~&[json] 前导空白诊断自检失败: ~A~%" e)))

(handler-case (json-diagnostic-smoke)
  (error (e) (format *error-output* "~&[json] 诊断自检失败: ~A~%" e)))
