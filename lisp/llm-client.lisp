;;;; lisp/llm-client.lisp
;;;; DeepSeek 专用 LLM 客户端 (Anthropic Messages 兼容协议)
;;;; 使用原生 curl 进行二进制 UTF-8 临时文件传输，避免命令行长度与编码问题。
;;;; 交互式控制台下默认走 SSE 流式输出：边生成边显示，工具调用块增量拼接。

(in-package :cl-user)

(defparameter *temp-counter* 0)

(defparameter *llm-temp-file-max-age* 86400
  "临时请求/响应文件的最长保留秒数；超龄文件在后续创建临时文件时顺带清理，回收重试失败遗留的文件。")

(defun llm-temp-file-name-ours-p (name type)
  "纯函数：判断临时文件名 NAME/TYPE 是否为本客户端创建的 JSON 遗留文件；
覆盖 req-/resp-/header- 以及实际生成的 myagent-req-/myagent-resp-/myagent-stream- 前缀。"
  (and (stringp name) (stringp type) (string-equal "json" type)
       (let ((len (length name)))
         (or (and (>= len 4) (string= "req-" name :end2 4))
             (and (>= len 5) (string= "resp-" name :end2 5))
             (and (>= len 7) (string= "header-" name :end2 7))
             (and (>= len 12) (string= "myagent-req-" name :end2 12))
             (and (>= len 13) (string= "myagent-resp-" name :end2 13))
             (and (>= len 15) (string= "myagent-stream-" name :end2 15))))))

(defun llm-temp-max-age-value (raw)
  "把临时文件保留秒数规整到 [600, 604800]：下限避免并行请求仍在写入的
req-/resp- 文件被超龄清理误删，上限保证回收仍然有效；非法类型回落默认 86400。"
  (let ((n (cond ((integerp raw) raw)
                 ((and (stringp raw) (ignore-errors (parse-integer raw))))
                 (t nil))))
    (cond ((null n) 86400)
          ((< n 600) 600)
          ((> n 604800) 604800)
          (t n))))

(defun smoke-test-llm-temp-file-prefixes ()
  "纯函数冒烟自检：确保实际生成的 myagent-* 临时文件会被清理，外部 JSON 不被误删。"
  (dolist (n '("req-1.json" "resp-1.json" "header-1.json"
               "myagent-req-1-2-3.json" "myagent-resp-1-2-3.json"
               "myagent-stream-req-1-2-3.json"))
    (unless (llm-temp-file-name-ours-p n "json")
      (error "LLM 冒烟自检失败：~A 应判定为可清理临时文件" n)))
  (dolist (n '("other.json" "notes.json"))
    (when (llm-temp-file-name-ours-p n "json")
      (error "LLM 冒烟自检失败：~A 不应被清理" n)))
  (when (llm-temp-file-name-ours-p "myagent-req-1.txt" "txt")
    (error "LLM 冒烟自检失败：非 json 类型不应被清理"))
  (unless (and (= 600 (llm-temp-max-age-value 1))
               (= 86399 (llm-temp-max-age-value 86399))
               (= 604800 (llm-temp-max-age-value 10000000))
               (= 86400 (llm-temp-max-age-value "oops")))
    (error "LLM 冒烟自检失败：临时文件保留秒数未按安全区间钳制"))
  t)

(smoke-test-llm-temp-file-prefixes)

(defun prune-stale-llm-temp-files (&optional (max-age *llm-temp-file-max-age*))
  "删除临时目录中超过 MAX-AGE 秒的 req-/resp-/header-*.json 遗留文件，返回删除数；
仅扫描临时目录中的 req-/resp-/header-/myagent-req-/myagent-resp-/myagent-stream- 前缀，任何异常静默跳过，避免误删其它程序文件。"
  (let* ((age (llm-temp-max-age-value max-age))
         (cutoff (- (get-universal-time) age))
         (removed 0))
    (dolist (p (ignore-errors (uiop:directory-files (uiop:temporary-directory))))
      (handler-case
          (let* ((name (file-namestring p))
                 (type (pathname-type p))
                 (ours (llm-temp-file-name-ours-p name type)))
            (when (and ours
                       (< (or (ignore-errors (file-write-date p)) (get-universal-time))
                          cutoff)
                       (ignore-errors (delete-file p)))
              (incf removed)))
        (error () nil)))
    removed))

(defun make-temp-filepath (prefix)
  "生成唯一的临时文件路径。"
  (incf *temp-counter*)
  ;; 每 32 次创建顺带清理超龄遗留文件：成本低，且不会触碰仍在使用的晚间新文件。
  (when (and (integerp *temp-counter*)
             (zerop (mod *temp-counter* 32)))
    (ignore-errors (prune-stale-llm-temp-files)))
  (let ((tmp-dir (namestring (uiop:temporary-directory))))
    ;; 中断后的后台请求可能与新请求并行，加入随机数避免临时文件名冲突
    (format nil "~A~A-~D-~D-~D.json"
            (normalize-slashes tmp-dir)
            prefix
            (get-universal-time)
            (random 1000000)
            *temp-counter*)))

(defun curl-executable ()
  "返回 curl 可执行文件名（Windows 用 curl.exe，其它平台用 curl），可用 MYAGENT_CURL 覆盖。"
  (let* ((raw (uiop:getenv "MYAGENT_CURL"))
         (override (and (stringp raw)
                        (string-trim '(#\Space #\Tab #\Return) raw))))
    (or (and override (plusp (length override)) override)
        #+win32 "curl.exe"
        #-win32 "curl")))

(defparameter *http-connect-timeout* "10"
  "建立连接的超时秒数（避免网络异常时长时间静默）。")

(defparameter *http-max-time* "600"
  "非流式请求的总超时秒数；用户也可以随时按 ESC 中断。非交互长回答可能超过 3 分钟，默认放宽到 600 秒。")

(defparameter *http-max-time-limit* 3600
  "非流式总超时的硬上限（秒），防止环境变量被误配成极端值。")

(defun http-time-limit-value (raw fallback)
  "把超时上限参数规整为正整数秒；热重载成 nil / 浮点 / 非正数时回落 FALLBACK。
与 http-max-attempts-value 的防御策略保持一致，避免 min 收到非数字抛类型错误。"
  (if (and (integerp raw) (plusp raw)) (max 10 raw) fallback))

(defparameter *http-connect-timeout-limit* 120
  "连接超时硬上限（秒）；热重载成非法值时回落 120。")

(defun http-connect-timeout-value ()
  "连接超时秒数文本：把 *http-connect-timeout* 规整为 [1, 上限] 的十进制文本；
热重载成 nil / 浮点 / 非正数字符串时回落默认值 10，避免 curl 收到非法参数。"
  (let* ((limit (if (and (integerp *http-connect-timeout-limit*)
                         (plusp *http-connect-timeout-limit*))
                    *http-connect-timeout-limit*
                    120))
         (n (cond ((integerp *http-connect-timeout*) *http-connect-timeout*)
                  ((stringp *http-connect-timeout*)
                   (ignore-errors (parse-integer *http-connect-timeout*)))
                  (t nil))))
    (format nil "~D" (max 1 (min limit (or n 10))))))

(defun %http-time-seconds-value (raw fallback)
  "把超时配置（整数或十进制字符串）规整为正整数秒；其它类型或非法值回落 FALLBACK。"
  (let ((n (cond ((integerp raw) raw)
                 ((stringp raw) (ignore-errors (parse-integer raw)))
                 (t nil))))
    (if (and n (plusp n)) n fallback)))

(defun http-max-time-value ()
  "非流式请求的实际总超时秒数：MYAGENT_HTTP_MAX_TIME 优先，
钳制到 [10, *http-max-time-limit*]；非法值回落默认。返回整数。"
  (flet ((clamp (n) (max 10 (min (http-time-limit-value *http-max-time-limit* 3600) n))))
    (let ((v (and (fboundp 'get-env)
                  (ignore-errors (get-env "MYAGENT_HTTP_MAX_TIME")))))
      (clamp (if v
                 (%http-time-seconds-value v (%http-time-seconds-value *http-max-time* 600))
                 (%http-time-seconds-value *http-max-time* 600))))))

(defparameter *http-stream-max-time* "900"
  "流式请求的总超时秒数。流式回答可能持续数分钟，沿用 180 秒会在长输出时被 curl 强制截断；用户仍可随时按 ESC 中断。")

(defparameter *http-stream-max-time-limit* 3600
  "流式总超时的硬上限（秒），与非流式一致，防止环境变量被误配成极端值。")

(defun http-stream-max-time-value ()
  "流式请求的实际总超时秒数：MYAGENT_HTTP_STREAM_MAX_TIME 优先，回落到
MYAGENT_HTTP_MAX_TIME；钳制到 [10, *http-stream-max-time-limit*]，非法值回落 900。返回整数。"
  (flet ((clamp (n) (max 10 (min (http-time-limit-value *http-stream-max-time-limit* 3600) n))))
    (or (let* ((v (and (fboundp 'get-env)
                       (ignore-errors (get-env "MYAGENT_HTTP_STREAM_MAX_TIME"))))
               (n (and (stringp v) (ignore-errors (parse-integer v)))))
          (and n (plusp n) (clamp n)))
        (let* ((v (and (fboundp 'get-env)
                       (ignore-errors (get-env "MYAGENT_HTTP_MAX_TIME"))))
               (n (and (stringp v) (ignore-errors (parse-integer v)))))
          (and n (plusp n) (clamp n)))
        (clamp (%http-time-seconds-value *http-max-time* 600)))))

;;; ── 流式状态 ─────────────────────────────────────────

(defparameter *stream-enabled* t
  "是否启用流式输出。仅交互式控制台生效，非交互场景（--prompt 等）自动回退为整包响应。")

(defvar *stream-output-started* nil
  "本次请求是否已经输出过正文增量（供等待提示与最终回显判断）。")

(defvar *active-stream-proc* nil
  "当前正在运行的流式 curl 子进程；按 ESC 时主线程可直接终止它以立即唤醒 read-line。")

(defun abort-active-llm-stream ()
  "立即终止当前正在执行的流式 curl 子进程（供 ESC 中断调用）。"
  (let ((p *active-stream-proc*))
    (when (and p (ignore-errors (uiop:process-alive-p p)))
      (ignore-errors (uiop:terminate-process p :force t)))
    ;; 终止后立即清空句柄：避免后续 ESC 重复终止同一进程，
    ;; 也让请求结束后的诊断不再看到已失效的活动进程。
    (setf *active-stream-proc* nil))
  t)

(defun stream-mode-active-p ()
  "当前是否应该走流式输出。"
  (and *stream-enabled*
       (boundp '*raw-console-active*)
       (symbol-value '*raw-console-active*)))

(defun stream-output-started-p ()
  "本次请求是否已经打印过正文（供 run-agent 判断是否还需要回显最终答案）。"
  (and *stream-output-started* t))

(defun request-cancelled-p ()
  "用户是否已请求中断当前任务。"
  (and (fboundp 'agent-cancel-requested-p)
       (ignore-errors (funcall 'agent-cancel-requested-p))))

;;; ── 非流式请求（回退路径） ───────────────────────────

;;; ── HTTP 失败重试 ───────────────────────────────────

(define-condition http-retryable-error (error)
  ((message :initarg :message :initform "HTTP 请求失败" :reader http-retryable-message)
   (status :initarg :status :initform nil :reader http-retryable-status))
  (:report (lambda (c s) (format s "~A" (http-retryable-message c)))))

(defparameter *http-max-attempts* 3
  "单次请求最多尝试次数（含首次）。可用环境变量 MYAGENT_HTTP_RETRIES 覆盖。")

(defparameter *http-retry-base-delay* 1.0
  "首次重试前的等待秒数，之后按 2 倍指数退避（1s / 2s / 4s ...）。")

(defparameter *http-retry-max-delay* 8.0
  "单次重试等待上限（秒）。")

(defparameter *http-max-attempts-limit* 10
  "尝试次数硬上限：防止 MYAGENT_HTTP_RETRIES 被误配成极大值后长时间反复重试。")

(defun http-max-attempts-value ()
  "实际使用的最大尝试次数：MYAGENT_HTTP_RETRIES 优先，并钳制到 [1, *http-max-attempts-limit*]。"
  (flet ((clamp-attempts (n)
           (let ((limit (if (and (integerp *http-max-attempts-limit*)
                                 (plusp *http-max-attempts-limit*))
                            *http-max-attempts-limit*
                            10))
                 (k (if (and (integerp n) (plusp n)) n 3)))
             (max 1 (min limit k)))))
    (or (let ((v (and (fboundp 'get-env)
                      (ignore-errors (get-env "MYAGENT_HTTP_RETRIES")))))
          (and v (let ((n (ignore-errors (parse-integer v))))
                   (and n (plusp n) (clamp-attempts n)))))
        (clamp-attempts *http-max-attempts*))))

(defun retryable-http-status-p (code)
  "临时性故障（超时 / 限流 / 网关与 5xx）值得重试；
400 / 401 / 403 这类配置或权限错误重试也不会好。"
  (and (integerp code)
       (member code '(408 425 429 500 502 503 504 520 521 522 523 524 529) :test #'=)
       t))

(defun http-retry-param (value fallback)
  "把退避参数规整为 0..600 秒的双精度浮点；非法类型或负数时回落 FALLBACK。"
  (cond ((and (realp value) (not (minusp value)))
         (min 600.0d0 (coerce value 'double-float)))
        (t (coerce fallback 'double-float))))

(defun http-retry-delay (attempt)
  "第 ATTEMPT 次失败后应等待的秒数（指数退避 + 上限）。
参数被热重载或 eval_lisp 改成非法类型/极端值时回落默认并钳制，避免请求路径抛类型错误。"
  (let* ((n (if (and (integerp attempt) (plusp attempt)) attempt 1))
         (base (http-retry-param *http-retry-base-delay* 1.0))
         (cap (max base (http-retry-param *http-retry-max-delay* 8.0))))
    (min cap (* base (expt 2.0d0 (min 16 (1- n)))))))

(defun interruptible-retry-sleep (seconds label)
  "在重试等待期内按 0.25 秒切片轮询取消标志：用户按 ESC 后立即抛错，
避免单次最长 8 秒的 sleep 让取消延迟生效；非法秒数按 0 处理。"
  (let* ((d (if (and (realp seconds) (plusp seconds))
                (coerce seconds 'double-float)
                0.0d0))
         (waited 0.0d0))
    (loop while (< waited d)
          do (let ((step (min 0.25d0 (- d waited))))
               (sleep step)
               (incf waited step))
             (when (request-cancelled-p)
               (error "~A 已取消，停止重试" label)))
    t))

(defun do-with-http-retry (label thunk &key no-retry-p)
  "执行 THUNK；捕获 http-retryable-error 后按指数退避重试。
NO-RETRY-P 返回真时立即放弃重试（例如流式响应已经输出过内容，重试会重复显示）。"
  (loop with max = (http-max-attempts-value)
        for attempt from 1
        do (handler-case
               (return (funcall thunk))
             (http-retryable-error (e)
               (when (or (>= attempt max)
                         (request-cancelled-p)
                         (and no-retry-p (funcall no-retry-p)))
                 (error "~A失败（已尝试 ~D 次）：~A"
                        label attempt (http-retryable-message e)))
               (let ((d (http-retry-delay attempt)))
                 (format t "  ~A ~A 第 ~D/~D 次失败：~A，~,1Fs 后重试~%"
                         (ui-tag-warn "重试") label attempt max
                         (http-retryable-message e) d)
                 (finish-output)
                 (interruptible-retry-sleep d label))))))

(defun http-error-snippet (text &key (limit 160))
  "把响应正文压平为单行并截断到 LIMIT 字符，用于错误信息展示。
   避免超长或含换行的正文刷屏、掩盖真正的错误原因。"
  (let* ((s (if (stringp text) text (princ-to-string (or text ""))))
         (flat (substitute #\Space #\Newline
                           (substitute #\Space #\Return s)))
         ;; 错误展示是最后一道防线：LIMIT 被热重载成非正整数时回落 160，
         ;; 避免格式化真实错误时再抛类型错误、用二次异常掩盖失败原因。
         (lim (if (and (integerp limit) (plusp limit)) limit 160)))
    (if (> (length flat) lim)
        (concatenate 'string (subseq flat 0 lim) "...")
        flat)))

(defun http-response-status-from-headers (text)
  "解析 curl 保存的响应头，取最后一个 HTTP 状态（兼容代理握手和 100 Continue）。"
  (let ((status nil))
    (with-input-from-string (in (or text ""))
      (loop for line = (read-line in nil nil) while line
            when (and (>= (length line) 5) (string-equal "HTTP/" line :end2 5))
              do (let* ((space (position #\Space line))
                        (code (and space (ignore-errors
                                          (parse-integer line :start (or (position-if #'digit-char-p line :start (1+ space)) (1+ space)) :junk-allowed t)))))
                   (when (and (integerp code) (<= 100 code 599)) (setf status code)))))
    status))

(defun signal-llm-api-error (response &optional status)
  "保留 HTTP / SSE API 的真实错误；认证和输入错误不重试，临时服务错误可重试。"
  (let* ((detail (jget response "error"))
         (kind (jget detail "type"))
         (code (jget detail "code"))
         (message (or (jget detail "message")
                      (and (stringp detail) detail)
                      (http-error-snippet (json-encode response))))
         (effective-status
           (or status
               (cond ((member kind '("authentication_error" "permission_error") :test #'equal) 401)
                     ((member kind '("invalid_request_error" "not_found_error") :test #'equal) 400)
                     ((equal kind "rate_limit_error") 429)
                     (t 502))))
         (description (format nil "~A~@[ (~A)~]: ~A"
                              (if status (format nil "HTTP ~D" status) "SSE API error")
                              (or code kind) (http-error-snippet message))))
    (if (retryable-http-status-p effective-status)
        (error 'http-retryable-error :status effective-status :message description)
        (error "~A" description))))

(defun smoke-test-llm-error-handling ()
  "纯函数冒烟自检：防止 HTTP 状态和 API 错误原因在后续热重载中再次丢失。"
  (unless (eql 502 (http-response-status-from-headers
                    (format nil "HTTP/1.1 200 Connection established~%~%HTTP/2 502 Bad Gateway~%")))
    (error "LLM 冒烟自检失败：HTTP 最终状态解析异常"))
  (let ((failure nil))
    (handler-case
        (signal-llm-api-error (jobj "error" (jobj "code" "fixture_code" "message" "fixture failure")) 502)
      (http-retryable-error (e) (setf failure e)))
    (unless (and failure (eql 502 (http-retryable-status failure))
                 (search "fixture_code" (princ-to-string failure)))
      (error "LLM 冒烟自检失败：HTTP 错误原因或重试分类丢失")))
  t)

(smoke-test-llm-error-handling)

(defun smoke-test-http-retry-classification ()
  "纯函数冒烟自检：锁定重试白名单与不可重试状态，避免退避策略误伤配置错误。"
  (dolist (code '(408 425 429 500 502 503 504 520 521 522 523 524 529))
    (unless (retryable-http-status-p code)
      (error "LLM 冒烟自检失败：状态码 ~D 应为可重试" code)))
  (dolist (code '(400 401 403 404 422))
    (when (retryable-http-status-p code)
      (error "LLM 冒烟自检失败：状态码 ~D 不应重试" code)))
  (when (retryable-http-status-p nil)
    (error "LLM 冒烟自检失败：空状态码不应被判为可重试"))
  (unless (null (http-response-status-from-headers "not a header line"))
    (error "LLM 冒烟自检失败：缺少状态行时应返回 NIL"))
  ;; 状态行可能因代理或多空格写成 "HTTP/1.1  502"，首个空格后不是数字，必须继续定位到数字
  (unless (eql 502 (http-response-status-from-headers
                    (format nil "HTTP/1.1  502 Bad Gateway~%")))
    (error "LLM 冒烟自检失败：多空格状态行解析异常"))
  t)

(smoke-test-http-retry-classification)

(defun smoke-test-http-retry-parameters ()
  "纯函数冒烟自检：退避参数被改成非法类型或极端值时不得抛类型错误。"
  (let ((*http-retry-base-delay* "oops")
        (*http-retry-max-delay* nil))
    (let ((d (http-retry-delay 1)))
      (unless (and (realp d) (<= 1.0d0 d 2.0d0))
        (error "LLM 冒烟自检失败：非法退避参数未回落默认值（得到 ~S）" d))))
  (let ((d (http-retry-delay 1000000)))
    (unless (and (realp d) (<= d 8.0d0))
      (error "LLM 冒烟自检失败：超大重试次数未被上限钳制（得到 ~S）" d)))
  (unless (integerp (http-max-attempts-value))
    (error "LLM 冒烟自检失败：尝试次数应为整数"))
  (let ((*http-connect-timeout* nil))
    (unless (string= "10" (http-connect-timeout-value))
      (error "LLM 冒烟自检失败：非法连接超时未回落默认值")))
  (let ((*http-connect-timeout* "99999"))
    (unless (string= (format nil "~D" *http-connect-timeout-limit*)
                     (http-connect-timeout-value))
      (error "LLM 冒烟自检失败：连接超时未按上限钳制")))
  t)

(smoke-test-http-retry-parameters)

(defun smoke-test-http-error-snippet ()
  "纯函数冒烟自检：错误摘要上限被热重载成非法值时不得抛类型错误，
且正常上限下的截断长度必须可控。"
  (unless (stringp (http-error-snippet "boom" :limit nil))
    (error "LLM 冒烟自检失败：非法 snippet 上限未回落默认值"))
  (let ((s (http-error-snippet (make-string 500 :initial-element #\a) :limit 8)))
    (unless (and (stringp s) (= 11 (length s)))
      (error "LLM 冒烟自检失败：snippet 截断未按上限生效（得到 ~S）" s)))
  t)

(smoke-test-http-error-snippet)

(defun http-post-json (url headers body-obj)
  "通过 curl.exe 发送 POST JSON 请求，返回解析后的 JSON 对象。"
  (let ((req-file (make-temp-filepath "myagent-req"))
        (resp-file (make-temp-filepath "myagent-resp")))
    (unwind-protect
         (progn
           ;; 1. 将 JSON 写入 UTF-8 临时文件
           (with-open-file (out (native-file-pathname req-file)
                                :direction :output
                                :if-exists :supersede
                                :if-does-not-exist :create
                                :external-format :utf-8)
             (write-json-value body-obj out))
           ;; 2. 组装 curl 命令参数
           (let ((cmd (list (curl-executable) "-s" "-S" "-X" "POST" url
                            "--connect-timeout" (http-connect-timeout-value)
                            "--max-time" (format nil "~D" (http-max-time-value)))))
             (dolist (h headers)
               (setf cmd (append cmd (list "-H" h))))
             (setf cmd (append cmd
                               (list "--data-binary" (format nil "@~A" (uiop:native-namestring (native-file-pathname req-file)))
                                     "-o" (uiop:native-namestring (native-file-pathname resp-file))
                                     "-w" "%{http_code}")))
             (multiple-value-bind (stdout stderr exit-code)
                 (handler-case
                     (uiop:run-program cmd
                                       :output :string
                                       :error-output :string
                                       :ignore-error-status t)
                   (error (e)
                     (error "无法启动 ~A（请检查 MYAGENT_CURL 或系统 PATH）：~A"
                            (curl-executable) e)))
                              (unless (and (integerp exit-code) (zerop exit-code))
                 (error 'http-retryable-error
                        :message (format nil "curl exit ~A: ~A" exit-code
                                         (http-error-snippet stderr))))
               (let* ((status-code (or (ignore-errors (parse-integer (trim-whitespace stdout))) 0))
                      (resp-text (if (uiop:file-exists-p (native-file-pathname resp-file))
                                     (uiop:read-file-string (native-file-pathname resp-file) :external-format :utf-8)
                                     "")))
                 (when (zerop status-code)
                   ;; 未能从 %{http_code} 解析出状态码，通常意味着连接被提前断开或代理截断，按临时故障重试
                   (error 'http-retryable-error
                          :status nil
                          :message (format nil "未取得 HTTP 状态码（curl 输出：~A）"
                                           (http-error-snippet stdout))))
                 (when (or (< status-code 200) (>= status-code 300))
                   (if (retryable-http-status-p status-code)
                       (error 'http-retryable-error
                              :status status-code
                              :message (format nil "HTTP ~D: ~A" status-code
                                               (http-error-snippet resp-text)))
                       (error "DeepSeek API Error ~D (可通过 /model 重新配置 Key 或模型): ~A"
                              status-code (http-error-snippet resp-text))))
                 (let ((trimmed (trim-whitespace (or resp-text ""))))
                   ;; 网关 / 限流层偶尔会返回 2xx 但空正文，直接解码只会抛出晦涩的 JSON 错误
                   (when (zerop (length trimmed))
                     (error 'http-retryable-error
                            :status status-code
                            :message (format nil "HTTP ~D 返回空响应体（可能被网关拦截或连接被提前断开）"
                                             status-code)))
                   (handler-case (json-decode trimmed)
                     (error ()
                       (error 'http-retryable-error
                              :status status-code
                              :message (format nil "HTTP ~D 响应体 JSON 解析失败（可能被截断或网关改写）：~A"
                                               status-code (http-error-snippet trimmed))))))))))
      ;; 清理临时文件
      (ignore-errors (when (uiop:file-exists-p (native-file-pathname req-file))
                       (delete-file (native-file-pathname req-file))))
      (ignore-errors (when (uiop:file-exists-p (native-file-pathname resp-file))
                       (delete-file (native-file-pathname resp-file)))))))

(defparameter *default-max-output-tokens* 65536
  "单次响应的最大输出 tokens（上限，不是固定生成量）。可用 MYAGENT_MAX_TOKENS 覆盖。
    deepseek-flash / deepseek-v4-pro 官方 max_output_tokens = 393216；默认 65536 兼顾长文件写入与成本。")

(defparameter *max-output-tokens-limit* 393216
  "max_tokens 硬上限：与官方 max_output_tokens 对齐，防止 MYAGENT_MAX_TOKENS 被误配成极端值。")

(defun effective-max-output-tokens ()
  "实际发送给 API 的 max_tokens：MYAGENT_MAX_TOKENS（.env 或系统环境变量）优先，
钳制到 [1, *max-output-tokens-limit*]；非法值或非正数回落默认值。"
  (let* ((limit (if (and (integerp *max-output-tokens-limit*)
                         (plusp *max-output-tokens-limit*))
                    *max-output-tokens-limit*
                    393216))
         (default (if (and (integerp *default-max-output-tokens*)
                           (plusp *default-max-output-tokens*))
                      (min limit *default-max-output-tokens*)
                      (min limit 65536))))
    (flet ((sanitize (n)
             (and (integerp n) (plusp n) (max 1 (min limit n)))))
      (or (let ((v (and (fboundp 'get-env)
                        (ignore-errors (get-env "MYAGENT_MAX_TOKENS")))))
            (and v (sanitize (ignore-errors (parse-integer v)))))
          default))))

(defun send-deepseek-request (config system messages tools)
  "向 DeepSeek Anthropic 兼容端点发送非流式请求。"
  (let* ((url (format nil "~A/v1/messages" (llm-config-base-url config)))
         (headers (list "Content-Type: application/json"
                        (format nil "x-api-key: ~A" (llm-config-api-key config))
                        "anthropic-version: 2023-06-01"))
         (body (jobj "model" (llm-config-model config)
                     "max_tokens" (effective-max-output-tokens)
                     "system" system
                     "messages" messages
                     "tools" tools)))
    (http-post-json url headers body)))

;;; ── SSE 流式请求 ─────────────────────────────────────

(defun sse-json-payload (line)
  "从 `data: {...}` 行提取 JSON 字符串并去掉首尾空白；不是 data 行或负载为空时返回 nil。"
  (when (and (stringp line) (> (length line) 5)
             (string-equal "data:" line :end2 5))
    (let ((payload (string-trim '(#\Space #\Tab #\Return #\Linefeed)
                                (subseq line 5))))
      (unless (zerop (length payload)) payload))))

(defun sse-line-probe-cases ()
  "SSE 行解析样例集：每项为 (输入 . 期望)，期望 nil 表示应判为非 data 行。"
  (list
   (cons "data: {\"a\":1}" "{\"a\":1}")
   (cons "data:{\"a\":1}" "{\"a\":1}")
   (cons (format nil "data: {\"a\":1}~C" #\Return) "{\"a\":1}")
   (cons "data: [DONE]" "[DONE]")
   (cons "Data: {\"x\":2}" "{\"x\":2}")
   (cons "data:     " nil)
   (cons "data:" nil)
   (cons "event: message_start" nil)
   (cons ": keep-alive" nil)
   (cons "" nil)
   (cons nil nil)
   (cons (concatenate 'string "data: " (make-string 20000 :initial-element #\a))
         (make-string 20000 :initial-element #\a))))

(defun sse-line-probe-run (&optional (stream *standard-output*))
  "跑 SSE 行解析样例集，返回 (通过数 . 失败数)；失败时打印用例、期望与实际。"
  (let ((pass 0) (fail 0))
    (dolist (case (sse-line-probe-cases))
      (let ((actual (sse-json-payload (car case)))
            (expect (cdr case)))
        (if (equal actual expect)
            (incf pass)
            (progn
              (incf fail)
              (when stream
                (format stream "~&SSE 探针失败: 输入 ~S 期望 ~S 实际 ~S~%"
                        (car case) expect actual))))))
    (when stream
      (format stream "~&SSE 探针: 通过 ~D 例 / 失败 ~D 例~%" pass fail))
    (cons pass fail)))

(defun %env-flag-enabled-p (name)
  "把环境变量 NAME 解析为开关：空值、0、false、no、off 视为关闭，其余非空值视为开启。"
  (let ((v (uiop:getenv name)))
    (when (and (stringp v) (plusp (length v)))
      (let ((s (string-downcase
                (string-trim '(#\Space #\Tab #\Return #\Linefeed) v))))
        (not (member s '("" "0" "false" "no" "off") :test #'string=))))))

(defparameter *sse-line-probe-on-load-p*
  (%env-flag-enabled-p "MYAGENT_SSE_PROBE")
  "为真时加载期跑一次 SSE 行解析探针（设 MYAGENT_SSE_PROBE=1 开启，0/false 关闭）。")

(defparameter *sse-line-probe-last-result*
  (when *sse-line-probe-on-load-p* (sse-line-probe-run)))

(defparameter *sse-record-path*
  (let ((v (uiop:getenv "MYAGENT_SSE_RECORD")))
    (and (stringp v)
         (let ((s (string-trim '(#\Space #\Tab #\Return #\Linefeed) v)))
           (and (plusp (length s)) s))))
  "SSE 录制文件路径：设置后把每个事件的 data 负载按行追加落盘，供离线回放夹具使用；
未设置（默认）时不录制，也不产生任何文件写入。")

(defun maybe-record-sse-payload (payload)
  "把一条 SSE data 负载追加写入录制文件（每行一个）；未启用、负载非法、
目录不存在或写入失败时静默跳过，绝不打断流式请求。"
  (when (and *sse-record-path* (stringp payload) (plusp (length payload)))
    (ignore-errors
      (with-open-file (out *sse-record-path*
                           :direction :output
                           :if-exists :append
                           :if-does-not-exist :create
                           :external-format :utf-8)
        (write-line payload out)))))


(defun sse-fixture-load (path)
  "读取 SSE 回放夹具（每行一个负载或原始 JSON），返回 (事件列表 . 首个坏行号)；缺失或读取失败返回 (nil . 0)。"
  (when (and (stringp path) (plusp (length path)))
    (handler-case
        (with-open-file (in path :direction :input :external-format :utf-8
                                 :if-does-not-exist nil)
          (if (null in)
              (values nil 0)
              (let ((events nil) (bad 0) (n 0))
                (loop for line = (read-line in nil :eof)
                      until (eq line :eof)
                      do (incf n)
                         (let* ((trimmed (string-right-trim '(#\Return) line))
                                (payload (or (sse-json-payload trimmed)
                                             (let ((s (string-trim '(#\Space #\Tab) trimmed)))
                                               (and (plusp (length s)) s)))))
                           (when (and payload (not (string= payload "[DONE]")))
                             (let ((obj (ignore-errors (json-decode payload))))
                               (if (hash-table-p obj)
                                   (push obj events)
                                   (when (zerop bad) (setf bad n)))))))
                (values (nreverse events) bad))))
      (error () (values nil 0)))))

(defun sse-fixture-bad-line-offset (text)
  "估算被截断负载的疑似截断偏移（1 基字符位置）：去除尾部空白后的长度。"
  (let ((s (if (stringp text) text "")))
    (max 1 (length (string-right-trim '(#\Space #\Tab #\Return #\Linefeed) s)))))

(defun sse-fixture-bad-line-attribution (path)
  "只读归因夹具首个坏行：返回 (:line :offset :suggest-start :suggest-end)，无坏行或读取失败返回 nil。"
  (when (and (stringp path) (plusp (length path)))
    (handler-case
        (with-open-file (in path :direction :input :external-format :utf-8
                                 :if-does-not-exist nil)
          (when in
            (let ((n 0) (result nil))
              (loop for line = (read-line in nil :eof)
                    until (eq line :eof)
                    do (incf n)
                       (unless result
                         (let* ((trimmed (string-right-trim '(#\Return) line))
                                (payload (or (sse-json-payload trimmed)
                                             (let ((s (string-trim '(#\Space #\Tab) trimmed)))
                                               (and (plusp (length s)) s)))))
                           (when (and payload (not (string= payload "[DONE]")))
                             (let ((obj (ignore-errors (json-decode payload))))
                               (unless (hash-table-p obj)
                                 (setf result
                                       (list :line n
                                             :offset (sse-fixture-bad-line-offset payload)
                                             :suggest-start (max 1 (- n 2))
                                             :suggest-end n))))))))
              result)))
      (error () nil))))

(defparameter *sse-fixture-slice-keep-limit* 32
  "临时目录中 sse-slice-*.sse 切片的留存上限；非正数表示不清理。")

(defun sse-fixture-slice-files ()
  "只读列出临时目录中 sse-slice-*.sse 切片，按修改时间从新到旧排序。"
  (let ((files (ignore-errors (uiop:directory-files (uiop:temporary-directory)))))
    (sort (remove-if-not
           (lambda (p)
             (handler-case
                 (let ((name (file-namestring p))
                       (type (pathname-type p)))
                   (and (>= (length name) 10)
                        (string= "sse-slice-" name :end2 10)
                        type
                        (string-equal "sse" type)))
               (error () nil)))
           files)
          #'>
          :key (lambda (p) (or (ignore-errors (file-write-date p)) 0)))))

(defun sse-fixture-slice-prune-plan (files limit)
  "纯函数：从按新到旧排序的 FILES 中选出超过 LIMIT 的旧切片。"
  (if (and (integerp limit) (plusp limit))
      (nthcdr limit files)
      nil))

(defun sse-fixture-slice-prune! (&optional (limit *sse-fixture-slice-keep-limit*))
  "按修改时间淘汰超出 LIMIT 的旧切片并打印淘汰数；仅作用于临时目录。"
  (handler-case
      (let* ((files (sse-fixture-slice-files))
             (doomed (sse-fixture-slice-prune-plan files limit))
             (removed 0))
        (dolist (p doomed)
          (when (ignore-errors (delete-file p))
            (incf removed)))
        (when (plusp removed)
          (format *standard-output* "~&SSE 切片留存清理: 淘汰 ~D 份，保留 ~D 份~%"
                  removed (- (length files) removed)))
        removed)
    (error () 0)))

(defparameter *sse-slice-index-path*
  (merge-pathnames "sse-slice-index.tsv" (uiop:temporary-directory))
  "SSE 切片索引文件：每行一条 时间<TAB>坏行<TAB>行数<TAB>路径，仅写入临时目录。")

(defparameter *sse-slice-index-limit* 64
  "SSE 切片索引最多保留条数；非整数或非正数时不裁剪。")

(defun sse-slice-index-line (bad-line lines path &optional (stamp (get-universal-time)) source)
  "纯函数：把一次切片导出记录编码成单行索引文本（不含换行）；第五列记录来源夹具，可为空。"
  (format nil "~D~C~D~C~D~C~A~C~A"
          (or stamp 0) #\Tab (or bad-line 0) #\Tab (or lines 0) #\Tab (or path "") #\Tab (or source "")))

(defun sse-slice-index-parse-line (line)
  "纯函数：解析索引行，返回 (:stamp :bad-line :lines :path :source)；兼容四列旧行，格式非法返回 nil。"
  (let ((parts (and (stringp line) (uiop:split-string line :separator '(#\Tab)))))
    (when (and parts (member (length parts) '(4 5)))
      (let ((stamp (ignore-errors (parse-integer (first parts))))
            (bad (ignore-errors (parse-integer (second parts))))
            (n (ignore-errors (parse-integer (third parts)))))
        (when (and stamp bad n)
          (list :stamp stamp :bad-line bad :lines n :path (fourth parts)
                :source (or (fifth parts) "")))))))

(defun sse-slice-index-read-lines ()
  "只读读取索引文件中的非空行；文件缺失或读取失败返回空列表。"
  (let ((file *sse-slice-index-path*))
    (when (uiop:file-exists-p file)
      (ignore-errors
        (with-open-file (in file :direction :input :external-format :utf-8
                                 :if-does-not-exist nil)
          (when in
            (loop for line = (read-line in nil :eof)
                  until (eq line :eof)
                  for s = (string-trim '(#\Space #\Tab #\Return) line)
                  when (plusp (length s)) collect s)))))))

(defun sse-slice-index-append! (path lines bad-line &optional source)
  "把一次切片导出登记进临时目录索引并按上限裁剪；SOURCE 为来源夹具，失败静默返回 nil。"
  (handler-case
      (let* ((new (sse-slice-index-line bad-line lines path (get-universal-time) source))
             (all (append (sse-slice-index-read-lines) (list new)))
             (limit (and (integerp *sse-slice-index-limit*)
                         (plusp *sse-slice-index-limit*)
                         *sse-slice-index-limit*))
             (kept (if limit (last all (min limit (length all))) all)))
        (with-open-file (out *sse-slice-index-path* :direction :output
                             :if-exists :supersede :if-does-not-exist :create
                             :external-format :utf-8)
          (dolist (l kept)
            (unless (find #\Newline l)
              (write-line l out))))
        (length kept))
    (error () nil)))

(defun sse-slice-index-lookup (bad-line &optional (stream *standard-output*))
  "只读查询：按坏行号列出历史切片路径、行数与生成时间，返回匹配条目列表。"
  (let* ((entries (remove nil (mapcar #'sse-slice-index-parse-line
                                      (sse-slice-index-read-lines))))
         (hits (remove-if-not
                (lambda (e) (and (integerp bad-line)
                                 (= (getf e :bad-line) bad-line)))
                entries)))
    (when stream
      (format stream "~&SSE 切片索引: 坏行 ~D 命中 ~D 条~%" bad-line (length hits))
      (dolist (e hits)
        (format stream "  ~A（~D 行，~D，来源 ~A）~%"
                (getf e :path) (getf e :lines) (getf e :stamp)
                (let ((src (getf e :source)))
                  (if (and (stringp src) (plusp (length src))) src "未知")))))
    hits))

(defun sse-fixture-slice-radius (value)
  "把切片半径规整为 0..64 的整数；热重载成 nil / 浮点 / 负数时回落 2，超大值钳制到 64。"
  (let ((n (if (and (integerp value) (not (minusp value))) value 2)))
    (min 64 n)))

(defun sse-fixture-slice-export (path &key (radius 2))
  "把夹具中首个坏行及其前后各 RADIUS 行导出为临时最小复现夹具，返回 (:path :lines :bad-line)；源夹具只读，无坏行或失败返回 nil。"
  (let ((attr (sse-fixture-bad-line-attribution path)))
    (when attr
      (let* ((bad (getf attr :line))
             (start (max 1 (- bad (sse-fixture-slice-radius radius))))
             (target (merge-pathnames
                      (format nil "sse-slice-~D.sse" bad)
                      (uiop:temporary-directory))))
        (handler-case
            (let ((kept 0) (n 0))
              (with-open-file (out target :direction :output
                                          :if-exists :supersede
                                          :if-does-not-exist :create
                                          :external-format :utf-8)
                (with-open-file (in path :direction :input :external-format :utf-8)
                  (loop for line = (read-line in nil :eof)
                        until (eq line :eof)
                        do (incf n)
                           (when (<= start n (+ bad (sse-fixture-slice-radius radius)))
                             (write-line line out)
                             (incf kept)))))
                            (sse-fixture-slice-prune!)
              (sse-slice-index-append! (namestring target) kept (- bad start -1) path)
              (list :path (namestring target) :lines kept
                    :bad-line (- bad start -1)))
          (error () nil))))))

(defun sse-fixture-replay-run (path &optional (stream *standard-output*))
  "只读回放 SSE 夹具：解析每条负载并统计事件类型，返回 (可解析数 . 首个坏行号)；不触网、不改录制文件。"
  (multiple-value-bind (events bad) (sse-fixture-load path)
    (let ((counts (make-hash-table :test 'equal)))
      (dolist (ev events)
        (let ((k (jget ev "type")))
          (when (stringp k)
            (setf (gethash k counts) (1+ (or (gethash k counts) 0))))))
      (when stream
        (format stream "~&SSE 夹具回放: 可解析 ~D 条 / 首个坏行 ~D~%" (length events) bad)
        (loop for k being the hash-keys of counts
              do (format stream "  ~A: ~D~%" k (gethash k counts))))
      (when (and stream (plusp bad))
        (let ((attr (sse-fixture-bad-line-attribution path)))
          (when attr
            (format stream "~&SSE 夹具坏行归因: 行 ~D / 疑似截断偏移 ~D / 建议重录 ~D-~D 行~%"
                    (getf attr :line) (getf attr :offset)
                    (getf attr :suggest-start) (getf attr :suggest-end))
            (let ((slice (sse-fixture-slice-export path)))
              (when slice
                (format stream "~&SSE 最小复现切片: ~A（~D 行，坏行 ~D）~%"
                        (getf slice :path) (getf slice :lines)
                        (getf slice :bad-line)))))))
      (cons (length events) bad))))

(defparameter *sse-replay-fixture-path*
  (let ((v (uiop:getenv "MYAGENT_SSE_REPLAY")))
    (and (stringp v)
         (let ((s (string-trim '(#\Space #\Tab #\Return #\Linefeed) v)))
           (and (plusp (length s)) s))))
  "SSE 回放夹具路径：设置后加载期跑一次只读回放检查；未设置（默认）时不产生任何读取。")

(defparameter *sse-replay-last-result*
  (when *sse-replay-fixture-path*
    (sse-fixture-replay-run *sse-replay-fixture-path*))
  "最近一次加载期 SSE 夹具回放结果 (可解析数 . 首个坏行号)，未启用时为 nil。")

(defun assemble-stream-blocks (blocks)
  "把流式累积的块按 index 顺序还原为标准 content 数组。"
  (let ((out nil)
        ;; 上游异常帧可能缺失 index 或给出非数字，过滤后再排序，避免 sort 抛类型错误
        (keys (loop for k being the hash-keys of blocks
                    when (and (integerp k) (not (minusp k)))
                      collect k)))
    (dolist (idx (sort keys #'<))
      (let* ((b (gethash idx blocks))
             (ty (jget b "type")))
        (cond
          ((equal ty "text")
           (let ((txt (jget b "text")))
             (when (and (stringp txt) (plusp (length txt)))
               (push (jobj "type" "text" "text" txt) out))))
          ((equal ty "thinking")
           (push (jobj "type" "thinking"
                       "thinking" (or (jget b "thinking") "")
                       "signature" (or (jget b "signature") ""))
                 out))
          ((equal ty "tool_use")
           (push (jobj "type" "tool_use"
                       "id" (or (jget b "id") "")
                       "name" (or (jget b "name") "")
                       "input" (or (jget b "input") (jobj)))
                 out)))))
    (nreverse out)))

(defun content-block-comparable-value (v)
  "纯函数：把 content 字段规整为可比较形式；哈希表/列表序列化为 JSON 文本，
其余（字符串、数字、nil）原样返回，使 tool_use 的 input 差异也能被定位。"
  (if (or (hash-table-p v) (consp v))
      (ignore-errors (with-output-to-string (s) (write-json-value v s)))
      v))

(defun content-blocks-first-diff (expected actual)
  "纯函数：逐块比对两段 content 数组，返回首个差异的 (:index 索引 :field 字段名 :expected 期望 :actual 实际)，完全一致时返回 nil。"
  (let ((ne (length expected)) (na (length actual)) (re expected) (ra actual))
    (dotimes (i (min ne na))
      (let* ((e (pop re))
             (a (pop ra))
             (te (jget e "type"))
             (ta (jget a "type")))
        (unless (equal te ta)
          (return-from content-blocks-first-diff
            (list :index i :field "type" :expected te :actual ta)))
        (dolist (f (cond ((equal te "text") '("text"))
                         ((equal te "thinking") '("thinking" "signature"))
                         ((equal te "tool_use") '("id" "name" "input"))
                         (t nil)))
          (let ((ve (content-block-comparable-value (jget e f)))
                (va (content-block-comparable-value (jget a f))))
            (unless (equal ve va)
              (return-from content-blocks-first-diff
                (list :index i :field f :expected ve :actual va)))))))
    (unless (= ne na)
      (list :index (min ne na) :field "length" :expected ne :actual na))))

(defun content-blocks-diff-self-test (&optional (stream *standard-output*))
  "纯函数自测：一致时返回 nil，文本差异与长度差异都能定位到索引与字段名。"
  (let* ((a (list (jobj "type" "text" "text" "hi")))
         (b (list (jobj "type" "text" "text" "hi")))
         (c (list (jobj "type" "text" "text" "ho")))
         (d (list (jobj "type" "text" "text" "hi")
                  (jobj "type" "tool_use" "id" "t1" "name" "read_file")))
         (text-diff (content-blocks-first-diff a c))
         (len-diff (content-blocks-first-diff a d))
         (ok (and (null (content-blocks-first-diff a b))
                  text-diff
                  (eql (getf text-diff :index) 0)
                  (equal (getf text-diff :field) "text")
                  len-diff
                  (eql (getf len-diff :index) 1)
                  (equal (getf len-diff :field) "length"))))
    (when stream
      (format stream "~&content 块差异定位自测: ~A~%" (if ok "通过" "失败")))
    ok))

(defun assemble-stream-blocks-probe-cases ()
  "流式块装配样例集：每项为 (累积块哈希表 . 期望的 content 类型序列)。"
  (list
   (cons (let ((h (make-hash-table :test 'eql)))
           (setf (gethash 0 h) (jobj "type" "text" "text" "hi"))
           (setf (gethash 1 h) (jobj "type" "tool_use" "id" "t1" "name" "read_file"
                                     "input" (jobj "path" "a")))
           h)
         '("text" "tool_use"))
   (cons (let ((h (make-hash-table :test 'eql)))
           (setf (gethash 3 h) (jobj "type" "thinking" "thinking" "深" "signature" "s"))
           h)
         '("thinking"))
   ;; 缺失 index / 浮点 index 的异常帧应被过滤，而不是让 sort 抛类型错误
   (cons (let ((h (make-hash-table :test 'eql)))
           (setf (gethash nil h) (jobj "type" "text" "text" "lost"))
           (setf (gethash 1.5 h) (jobj "type" "text" "text" "float"))
           h)
         nil)))

(defun assemble-stream-blocks-probe-run (&optional (stream *standard-output*))
  "跑流式块装配样例集，返回 (通过数 . 失败数)；失败时打印期望与实际。"
  (let ((pass 0) (fail 0))
    (dolist (case (assemble-stream-blocks-probe-cases))
      (let ((actual (mapcar (lambda (b) (jget b "type"))
                            (assemble-stream-blocks (car case))))
            (expect (cdr case)))
        (if (equal actual expect)
            (incf pass)
            (progn
              (incf fail)
              (when stream
                (format stream "~&装配探针失败: 期望 ~S 实际 ~S~%" expect actual))))))
    (when stream
      (format stream "~&装配探针: 通过 ~D 例 / 失败 ~D 例~%" pass fail))
    (content-blocks-diff-self-test stream)
    (cons pass fail)))

(defun sse-fuzz-next (state)
  "纯函数：线性同余推进一个 32 位状态，返回 (新状态 . 0..65535 的取值)。"
  (let ((s (mod (+ (* 1103515245 state) 12345) 2147483648)))
    (cons s (mod (floor s 65536) 65536))))

(defun sse-fuzz-cases (&key (seed 20261113) (count 200))
  "纯函数：以固定种子生成 COUNT 组 SSE 累积块，键可能缺失、为浮点或负数，覆盖异常帧。"
  (let ((state seed) (cases nil))
    (dotimes (i count)
      (let ((h (make-hash-table :test 'eql)))
        (let ((s0 (sse-fuzz-next state)))
          (setf state (car s0))
          (dotimes (j (mod (cdr s0) 5))
            (let* ((s1 (sse-fuzz-next state))
                   (v1 (cdr s1)))
              (setf state (car s1))
              (let* ((s2 (sse-fuzz-next state))
                     (v2 (cdr s2)))
                (setf state (car s2))
                (let ((key (case (mod v1 4)
                             (0 (mod v2 4))
                             (1 (* 1.0 (mod v2 4)))
                             (2 nil)
                             (t -1))))
                  (setf (gethash key h)
                        (case (mod v2 3)
                          (0 (jobj "type" "text" "text" (format nil "t~D" v2)))
                          (1 (jobj "type" "thinking" "thinking" "k"
                                   "signature" "s"))
                          (t (jobj "type" "tool_use" "id" (format nil "id~D" v2)
                                   "name" "x" "input" (jobj))))))))))
        (push (cons i h) cases)))
    (nreverse cases)))

(defun sse-fuzz-probe-run (&key (seed 20261113) (count 200)
                                (stream *standard-output*))
  "模糊自检：固定种子生成 SSE 序列重放进 assemble-stream-blocks，断言不抛错且两次装配结果一致。"
  (let ((pass 0) (fail 0))
    (dolist (case (sse-fuzz-cases :seed seed :count count))
      (let ((ok (handler-case
                    (equal (assemble-stream-blocks (cdr case))
                           (assemble-stream-blocks (cdr case)))
                  (error () nil))))
        (if ok
            (incf pass)
            (progn
              (incf fail)
              (when stream
                (format stream "~&SSE 模糊自检失败: 种子 ~D 第 ~D 组~%"
                        seed (car case)))))))
    (when stream
      (format stream "~&SSE 模糊自检: 种子 ~D 通过 ~D 组 / 失败 ~D 组~%"
              seed pass fail))
    (cons pass fail)))

(when *sse-line-probe-on-load-p*
  (assemble-stream-blocks-probe-run)
  (sse-fuzz-probe-run))

(defun stream-truncation-exit-code-p (code)
  "curl 非零退出码中属于「已发出部分数据但传输未完成」的集合：
   18=部分文件 / 28=总超时 / 52=空回复 / 55=发送失败 / 56=接收失败 / 92=HTTP2 流错误。
   这类退出码只要已累积内容块，就保全结果并标记 truncated，而不是丢弃后重试。"
  (and (integerp code)
       (member code '(18 28 52 55 56 92) :test #'=)
       t))

(defun drain-stream-string (stream)
  "读完一个字符流，返回其全部文本（读不到时返回空串）。"
  (if (null stream)
      ""
      (let ((out (make-string-output-stream)))
        (handler-case
            (loop for line = (read-line stream nil nil)
                  while line
                  do (write-string line out) (terpri out))
          (error () nil))
        (get-output-stream-string out))))

(defun send-deepseek-request-stream (config system messages tools)
  "以 SSE 方式请求模型：正文增量实时打印，工具调用参数增量拼接，
返回与非流式完全一致的响应对象（content / usage / stop_reason）。
被用户中断时返回 NIL。"
  (let* ((url (format nil "~A/v1/messages" (llm-config-base-url config)))
         (headers (list "Content-Type: application/json"
                        (format nil "x-api-key: ~A" (llm-config-api-key config))
                        "anthropic-version: 2023-06-01"))
         (body (jobj "model" (llm-config-model config)
                     "max_tokens" (effective-max-output-tokens)
                     "stream" t
                     "system" system
                     "messages" messages
                     "tools" tools))
         (req-file (make-temp-filepath "myagent-stream-req"))
         (header-file (make-temp-filepath "myagent-stream-headers"))
         (non-sse-body (make-string-output-stream))
         (non-sse-chars 0)
         (blocks (make-hash-table :test 'eql))
         (in-tokens 0)
         (out-tokens 0)
         (stop-reason nil)
         (cancelled nil)
         (text-renderer nil)
         (proc nil))
    (labels ((emit-text (txt)
             "正文增量：立即打印；已取消则只累积不显示。"
             (unless (request-cancelled-p)
               (setf *stream-output-started* t)
               (when (and (null text-renderer) (fboundp 'md-stream-start))
                 (setf text-renderer (funcall 'md-stream-start)))
               (if (and text-renderer (fboundp 'md-stream-feed))
                   (funcall 'md-stream-feed text-renderer txt)
                   (progn (write-string txt) (finish-output)))))
           (handle-event (obj)
             (let ((etype (jget obj "type")))
               (cond
                 ((equal etype "error")
                  (signal-llm-api-error obj))
                 ((equal etype "message_start")
                  (let* ((msg (jget obj "message"))
                         (u (jget msg "usage")))
                    (when (hash-table-p u)
                      (setf in-tokens (or (jget u "input_tokens") 0)))))

                 ((equal etype "content_block_start")
                  (let* ((idx (jget obj "index"))
                         (cb (jget obj "content_block"))
                         (ty (and (hash-table-p cb) (jget cb "type")))
                         (b (jobj "type" ty)))
                    (cond
                      ((equal ty "text")
                       (setf (jget b "text") (or (jget cb "text") "")))
                      ((equal ty "thinking")
                       (setf (jget b "thinking") (or (jget cb "thinking") "")
                             (jget b "signature") (or (jget cb "signature") "")))
                      ((equal ty "tool_use")
                       (setf (jget b "id") (or (jget cb "id") "")
                             (jget b "name") (or (jget cb "name") "")
                             (jget b "_json") "")
                       ;; 兼容在 content_block_start 直接下发完整 input、后续无 delta 的上游，
                       ;; 否则 content_block_stop 回退成空对象，工具参数会丢失
                       (let ((full (jget cb "input")))
                         (when (hash-table-p full)
                           (setf (jget b "input") full)))))
                    (setf (gethash idx blocks) b)))

                 ((equal etype "content_block_delta")
                  (let* ((idx (jget obj "index"))
                         (b (gethash idx blocks))
                         (d (jget obj "delta"))
                         (dt (and (hash-table-p d) (jget d "type"))))
                    (when b
                      (cond
                        ((equal dt "text_delta")
                         (let ((txt (jget d "text")))
                           (when (stringp txt)
                             (setf (jget b "text")
                                   (concatenate 'string (or (jget b "text") "") txt))
                             (emit-text txt))))
                        ((equal dt "thinking_delta")
                         (let ((tx (jget d "thinking")))
                           (when (stringp tx)
                             (setf (jget b "thinking")
                                   (concatenate 'string (or (jget b "thinking") "") tx)))))
                        ((equal dt "signature_delta")
                         (let ((sg (jget d "signature")))
                           (when (stringp sg)
                             (setf (jget b "signature")
                                   (concatenate 'string (or (jget b "signature") "") sg)))))
                        ((equal dt "input_json_delta")
                         (let ((pj (jget d "partial_json")))
                           (when (stringp pj)
                             (setf (jget b "_json")
                                   (concatenate 'string (or (jget b "_json") "") pj)))))))))

                 ((equal etype "content_block_stop")
                  (when (and text-renderer (fboundp 'md-stream-finish))
                    (funcall 'md-stream-finish text-renderer)
                    (setf text-renderer nil))
                  (let ((b (gethash (jget obj "index") blocks)))
                    (when (and b (equal (jget b "type") "tool_use"))
                      (let* ((raw-json (jget b "_json"))
                             (parsed (and (stringp raw-json)
                                          (plusp (length raw-json))
                                          (ignore-errors (json-decode raw-json)))))
                        ;; 参数 JSON 损坏或不是对象时，静默回退空对象会让模型看起来在“无参调用工具”，此处留痕便于诊断
                        (when (and (stringp raw-json) (plusp (length raw-json))
                                   (or (null parsed) (not (hash-table-p parsed))))
                          (format t "  ~A 工具 ~A 参数 JSON 无法解析为对象，按已有参数回退：~A~%"
                                  (ui-tag-warn "警告")
                                  (or (jget b "name") "?")
                                  (http-error-snippet raw-json))
                          (finish-output))
                        ;; 上游若在 content_block_start 里直接下发完整 input，且没有后续
                        ;; input_json_delta，raw-json 为空；此时不能把已有参数覆盖成空对象
                        (setf (jget b "input")
                              (if (hash-table-p parsed)
                                  parsed
                                  (or (jget b "input") (jobj))))))))

                 ((equal etype "message_delta")
                  (let ((d (jget obj "delta"))
                        (u (jget obj "usage")))
                    (when (hash-table-p d)
                      (let ((sr (jget d "stop_reason")))
                        (when (stringp sr) (setf stop-reason sr))))
                    (when (hash-table-p u)
                      (let ((o (jget u "output_tokens")))
                        (when (numberp o) (setf out-tokens o))))))))))
      (unwind-protect
           (progn
             (with-open-file (out (native-file-pathname req-file)
                                  :direction :output
                                  :if-exists :supersede
                                  :if-does-not-exist :create
                                  :external-format :utf-8)
               (write-json-value body out))
             (setf *stream-output-started* nil)
             (setf proc
                   (uiop:launch-program
                    (append (list (curl-executable) "-s" "-S" "-N" "-X" "POST" url
                                  "--connect-timeout" (http-connect-timeout-value)
                                  "--max-time" (format nil "~D" (http-stream-max-time-value)))
                            (loop for h in headers append (list "-H" h))
                            (list "--data-binary"
                                  (format nil "@~A" (uiop:native-namestring (native-file-pathname req-file)))
                                  "--dump-header" (uiop:native-namestring (native-file-pathname header-file))))
                    :output :stream :error-output :stream))
             (setf *active-stream-proc* proc)
             (let ((stream (uiop:process-info-output proc)))
               (unwind-protect
                    (loop
                      (when (request-cancelled-p)
                        (setf cancelled t)
                        (ignore-errors (uiop:terminate-process proc :force t))
                        (return))
                      (let ((raw (if (streamp stream)
                                    (read-line stream nil :eof)
                                    :eof)))
                        (when (request-cancelled-p)
                          (setf cancelled t)
                          (ignore-errors (uiop:terminate-process proc :force t))
                          (return))
                        (when (eq raw :eof) (return))
                        (let* ((line (string-right-trim '(#\Return) raw))
                               (payload (sse-json-payload line)))
                          ;; 非 2xx 时代理通常返回普通 JSON，不能把错误正文当作空 SSE 丢弃。
                          (when (and (null payload) (< non-sse-chars 8192)
                                     (plusp (length line))
                                     (not (char= (char line 0) #\:))
                                     (not (and (>= (length line) 6) (string-equal "event:" line :end2 6))))
                            (let ((part (subseq line 0 (min (length line) (- 8192 non-sse-chars)))))
                              (write-string part non-sse-body)
                              (terpri non-sse-body)
                              (incf non-sse-chars (length part))))
                          (when (and payload (plusp (length payload))
                                     (not (string= payload "[DONE]")))
                            (maybe-record-sse-payload payload)
                            (let ((obj (ignore-errors (json-decode payload))))
                              (when (hash-table-p obj)
                                (handle-event obj)))))))
                 (ignore-errors (close stream))))
             (when (request-cancelled-p)
               (setf cancelled t))
             (let* ((code (ignore-errors (uiop:wait-process proc)))
                    (err (ignore-errors (drain-stream-string
                                         (uiop:process-info-error-output proc)))))
               (when (and text-renderer (fboundp 'md-stream-finish))
                 (funcall 'md-stream-finish text-renderer)
                 (setf text-renderer nil))
               (when *stream-output-started*
                 (format t "~%")
                 (finish-output))
                              ;; wait-process 只有在 stderr 也为空时才把「取不到退出码」视为正常结束，
                              ;; 否则按可重试错误上报，避免静默返回空 content
                              (unless (or cancelled
                                          (eql code 0)
                                          (and (null code) (string= "" (or err "")))
                                          (and (stream-truncation-exit-code-p code)
                                               (plusp (hash-table-count blocks))
                                               (progn
                                                 (setf stop-reason "truncated")
                                                 (format t "  ~A 流式传输未完成（超时或连接中断），保留已累积 ~D 个内容块~%"
                                                         (ui-tag-warn "警告")
                                                         (hash-table-count blocks))
                                                 (finish-output)
                                                 t)))
                 (error 'http-retryable-error
                        :message (format nil "curl exit ~A: ~A" code (http-error-snippet (or err ""))))))
             (unless cancelled
               (let* ((headers (if (uiop:file-exists-p (native-file-pathname header-file))
                                   (uiop:read-file-string (native-file-pathname header-file) :external-format :utf-8)
                                   ""))
                      (status (http-response-status-from-headers headers)))
                 (when (and status (not (<= 200 status 299)))
                   (let* ((raw-error (get-output-stream-string non-sse-body))
                          (parsed (ignore-errors (json-decode raw-error))))
                     (signal-llm-api-error
                      (if (hash-table-p parsed) parsed (jobj "error" (http-error-snippet raw-error))) status)))))
             (if cancelled
                 nil
                 (jobj "stop_reason" (or stop-reason "end_turn")
                       "usage" (jobj "input_tokens" in-tokens
                                     "output_tokens" out-tokens)
                       "content" (assemble-stream-blocks blocks))))
        (when (eq *active-stream-proc* proc)
          (setf *active-stream-proc* nil))
        (ignore-errors (when (and proc (uiop:process-alive-p proc))
                         (uiop:terminate-process proc :force t)))
        (ignore-errors (when (uiop:file-exists-p (native-file-pathname req-file))
                         (delete-file (native-file-pathname req-file))))
        (ignore-errors (when (uiop:file-exists-p (native-file-pathname header-file))
                         (delete-file (native-file-pathname header-file))))))))

(defun chat-with-tools (&key system messages tools)
  "调用当前配置的 DeepSeek 模型；交互式控制台默认使用流式输出。
网络故障、429 限流、5xx 网关错误等临时性失败会自动重试（指数退避，
上限 *http-max-attempts* 次，可用 MYAGENT_HTTP_RETRIES 覆盖）；
一旦流式内容已经开始输出，就不再重试，避免重复显示。"
  (let ((config (resolve-llm-config)))
    (do-with-http-retry
     "LLM 请求"
     (lambda ()
       (setf *stream-output-started* nil)
       (if (stream-mode-active-p)
           (let ((res (send-deepseek-request-stream config system messages tools)))
             (cond
               ((null res) res)
               ((equal (jget res "stop_reason") "cancelled") res)
               ;; 流式一个事件都没收到：多半是网关/限流把错误当普通 JSON 返回，重试通常可恢复
               ((and (null (jget res "content")) (not *stream-output-started*))
                (error 'http-retryable-error
                       :message "流式响应为空（可能被限流或网关错误）"))
               (t res)))
           (send-deepseek-request config system messages tools)))
     :no-retry-p (lambda () *stream-output-started*))))
