;;;; lisp/ui.lisp
;;;; 终端视觉层：纯文本提示标签 + ANSI 配色（不输出任何 emoji）。
;;;;
;;;; 设计：
;;;;   1. 所有提示统一为「[标签] 内容」形式，标签按语义着色：
;;;;      [成功] 绿 / [失败] 红 / [警告] 黄 / [提示] 青 / [配置] 蓝
;;;;   2. 颜色可用性只检测一次并缓存；Windows 下自动为控制台开启
;;;;      ENABLE_VIRTUAL_TERMINAL_PROCESSING（失败则退化为纯文本）。
;;;;   3. 输出被重定向到文件 / 管道时自动关闭颜色，避免写入转义垃圾。

;; 渲染约定（强制）：自省提示必须先于缓存命中/模型状态行输出，
;; 且提示文本不带任何前导缩进（去掉两空格前缀），保持与用户输入左对齐。
(in-package :cl-user)

; 自省提示渲染：无缩进输出，调用方应在缓存状态行之前打印。
; 注意：必须置于 in-package 之后，否则热重载时会按加载时的 *package* 定义，
; 可能落到非 CL-USER 包中导致调用方找不到该函数。
(defun print-iteration-notice (text)
  ;; 标签与正文必须走同一条输出降级通道：
  ;; 强制颜色但输出被重定向时，标签转义不得泄漏进日志。
  ;; 显式传入 *standard-output*，让 ui-write-safe/降级逻辑按目标流判断 TTY。
  (let* ((body (if (stringp text) text (princ-to-string text)))
         (line (concatenate 'string (ui-tag-info "自省") " " body)))
    (multiple-value-bind (safe stripped-count)
        (ui-sanitize-output line
                            :tty (not (ui-output-noninteractive-p *standard-output*)))
      (declare (ignore stripped-count))
      (format t "~&~A~%" safe))
    (finish-output)))

(defvar *ui-color-mode* :auto
  "颜色模式：:auto 自动检测；t 强制开启；nil 关闭。")

(defvar *ui-color-cache* :unknown
  "颜色可用性缓存；:unknown 表示尚未检测。")

(defvar *ui-color-cached-source* :undecided
  "缓存判定对应的真实来源关键字；缓存命中时用于只读溯源，避免退化为 :cached。")

(defvar *ui-color-last-source* :undecided
  "最近一次颜色判定的来源关键字；仅供只读溯源查询，不参与着色决策。")

(defparameter *ui-color-source-labels*
  '((:mode-on . "强制开启(模式)")
    (:mode-off . "显式关闭(模式)")
    (:force-env . "强制开启(环境)")
    (:force-off-env . "显式关闭(环境)")
    (:no-color . "NO_COLOR")
    (:myagent-no-color . "MYAGENT_NO_COLOR")
    (:term-dumb . "终端不支持")
    (:noninteractive . "输出重定向")
    (:windows-vt . "Windows VT")
    (:windows-no-vt . "Windows 无 VT")
    (:default . "终端提示")
    (:cached . "缓存")
    (:undecided . "未判定"))
  "颜色判定来源到中文标签的只读映射。")

(defun ui-color-source-label (source)
  "纯函数：把来源关键字映射为中文标签；未知来源返回符号名或「未知」。"
  (let ((pair (assoc source *ui-color-source-labels*)))
    (cond (pair (cdr pair))
          ((symbolp source) (string-downcase (symbol-name source)))
          (t "未知"))))

(defparameter *ui-esc* (string (code-char 27))
  "ANSI 转义字符 ESC。")

(defun ui-reset-color-cache ()
  "清空颜色检测缓存（切换 /color 模式后调用）。"
  (setf *ui-color-cache* :unknown
        *ui-color-cached-source* :undecided
        *ui-color-last-source* :undecided)
  t)

(defun ui-enable-vt ()
  "在 Windows 控制台上尝试开启 ANSI VT 处理；可用返回 T。"
  (when (fboundp 'win32-enable-vt-processing)
    (ignore-errors (funcall 'win32-enable-vt-processing))))

(defun ui-env-blank-p (name)
  "环境变量不存在或仅含空白时返回 T（避免空串被当成已设置）。"
  (let ((value (uiop:getenv name)))
    (or (null value)
        (string= (string-trim '(#\Space #\Tab #\Return #\Newline)
                              (princ-to-string value))
                 ""))))

(defun ui-term-dumb-p ()
  "终端显式声明不支持 ANSI 时返回 T：TERM=dumb 或 ConEmuANSI=OFF。"
  (let ((term (uiop:getenv "TERM"))
        (conemu (uiop:getenv "ConEmuANSI")))
    (or (and (stringp term)
             (string-equal (string-trim '(#\Space #\Tab #\Return #\Newline)
                                       term)
                             "dumb"))
        (and (stringp conemu)
             (string-equal (string-trim '(#\Space #\Tab #\Return #\Newline)
                                       conemu)
                             "OFF")))))

(defun ui-term-hint-p ()
  "终端环境变量是否暗示支持 ANSI 颜色。"
  (and (not (ui-term-dumb-p))
       (or (not (ui-env-blank-p "TERM"))
           (not (ui-env-blank-p "COLORTERM"))
           (not (ui-env-blank-p "WT_SESSION"))
           (not (ui-env-blank-p "ConEmuANSI")))
       t))

(defun ui-in-memory-stream-p (&optional (stream *standard-output*))
  "判断流是否为内存捕获流（broadcast-stream / string-stream，如冒烟自检静默流）。
此类临时绑定不属于进程 stdout 重定向，不得据此把全局颜色缓存永久判死为无色。"
  (typep stream '(or broadcast-stream string-stream)))

(defun ui-output-noninteractive-p (&optional (stream *standard-output*))
  "目标流（默认标准输出）被重定向到文件/管道时返回 T。
若目标流是内存流（如冒烟自检的 make-broadcast-stream），
则穿透检查底层 sb-sys:*stdout*；无法检测时返回 NIL，宁可保留颜色也不误关。"
  (handler-case
      (let ((stream (if (and (ui-in-memory-stream-p stream)
                             (boundp 'sb-sys:*stdout*))
                        (symbol-value 'sb-sys:*stdout*)
                        stream)))
        (and (not (ui-in-memory-stream-p stream))
             (fboundp 'interactive-stream-p)
             (not (interactive-stream-p stream))))
    (error () nil)))

(defun ui-env-value (name)
  "返回去空白后的环境变量值；未设置或仅含空白时返回 NIL。"
  (let ((value (uiop:getenv name)))
    (when value
      (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline)
                                  (princ-to-string value))))
        (unless (string= trimmed "") trimmed)))))

(defun ui-env-truthy-p (value)
  "纯函数：环境变量值是否表示显式开启（去空白后非空且不是 0/false/no/off）。"
  (let ((v (and (stringp value)
                (string-trim '(#\Space #\Tab #\Return #\Newline) value))))
    (and v
         (plusp (length v))
         (not (member (string-downcase v)
                      '("0" "false" "no" "off")
                      :test #'string=)))))

(defun ui-color-env-source ()
  "探测环境并返回颜色判定来源关键字；副作用仅为 Windows 下尝试开启 VT。
来源取值：:force-env / :force-off-env / :no-color / :myagent-no-color /
:term-dumb / :noninteractive / :windows-vt / :windows-no-vt / :default。"
  (let* ((force-name
           ;; 按优先级取第一个「已设置」的变量，而非第一个非空值：
           ;; 高优先级显式关闭（MYAGENT_FORCE_COLOR=0）不应被
           ;; 低优先级开启（FORCE_COLOR=1）覆盖。
           (find-if (lambda (name) (ui-env-value name))
                    '("MYAGENT_FORCE_COLOR" "FORCE_COLOR" "CLICOLOR_FORCE")))
         (force (and force-name (ui-env-value force-name))))
    (cond
      ((ui-env-truthy-p force)
       ;; 强制开启时仍要在 Windows 上尝试打开 VT，否则转义序列可能不被渲染。
       (when (uiop:os-windows-p) (ui-enable-vt))
       :force-env)
      (force :force-off-env)
      ;; NO_COLOR 规范：只有非空值才算显式禁用，空串/纯空白视为未设置。
      ((ui-env-value "NO_COLOR") :no-color)
      ((ui-env-value "MYAGENT_NO_COLOR") :myagent-no-color)
      ((ui-term-dumb-p) :term-dumb)
      ((uiop:os-windows-p)
       ;; Windows 下优先用 Win32 GetConsoleMode/SetConsoleMode 实测控制台句柄：
       ;; 只要 STD_OUTPUT_HANDLE 是真实控制台且开启 VT 成功，或终端环境变量明确提示支持颜色，
       ;; 即判定为 :windows-vt（不被上层临时流绑定误判为 :noninteractive）。
       (cond
             ;; 重定向到文件/管道时必须先判非交互：即使 win32-enable-vt-processing
             ;; 直接操作 CONOUT$ 句柄并成功开启 VT，也不能把转义序列写进日志。
             ;; 内存捕获流由 ui-output-noninteractive-p 内部穿透，仍保留自检着色。
             ((ui-output-noninteractive-p) :noninteractive)
             ((and (ui-enable-vt) t)
              :windows-vt)
             ((ui-term-hint-p) :windows-vt)
             (t :windows-no-vt)))
      ((ui-output-noninteractive-p) :noninteractive)
      (t :default))))

(defun ui-color-source-supported-p (source)
  "纯函数：来源关键字是否表示允许输出 ANSI 颜色。
采用白名单：仅 :force-env / :windows-vt / :default 视为支持；新增来源若漏登记则默认关闭颜色（fail-closed），避免未知来源误开转义输出。"
  (and (member source
               '(:force-env :windows-vt :default)
               :test #'eq)
       t))

(defun ui-color-env-supported-p ()
  "仅探测环境本身是否支持 ANSI 颜色（不含自动/强制开关）。
行为与旧实现一致，额外把判定来源封装进 ui-color-env-source 以便只读溯源。"
  (ui-color-source-supported-p (ui-color-env-source)))

(defun ui-color-on-p ()
  "当前是否应输出 ANSI 颜色：模式开关实时生效，只缓存稳定环境探测结果，
避免运行中切到 /color on|off 后仍沿用启动时的旧判定。
注意：若在 cli.lisp 加载前（win32-enable-vt-processing 尚未定义）或内存捕获流中
得到否定结果，不写入永久缓存，防止启动期自检把真实控制台永久污染为无色。"
  (cond
    ((eq *ui-color-mode* t)
     (setf *ui-color-last-source* :mode-on)
     t)
    ((null *ui-color-mode*)
     (setf *ui-color-last-source* :mode-off)
     nil)
    (t
     (if (eq *ui-color-cache* :unknown)
         (let* ((source (ui-color-env-source))
                (supported (if (ui-color-source-supported-p source) t nil))
                (transient-negative
                  (and (not supported)
                       (or (ui-in-memory-stream-p *standard-output*)
                           (and (uiop:os-windows-p)
                                (not (fboundp 'win32-enable-vt-processing)))))))
           (setf *ui-color-last-source* source)
           (unless transient-negative
             (setf *ui-color-cache* supported
                   *ui-color-cached-source* source))
           supported)
         (progn
           (setf *ui-color-last-source* *ui-color-cached-source*)
           (eq *ui-color-cache* t))))))

(defun ui-color-last-source ()
  "只读查询：返回最近一次颜色判定的来源关键字。"
  *ui-color-last-source*)

(defun ui-color-last-source-label ()
  "只读查询：返回最近一次颜色判定来源的中文标签。"
  (ui-color-source-label *ui-color-last-source*))

;;; ── 基础着色 ────────────────────────────────────────────

(defun ui-style-valid-p (style)
  "style 是否为合法的 ANSI SGR 参数串（如 \"1;36\"）。
要求：字符串非空、只含数字与分号，且每个分号分段都非空。
\"1;\"、\";36\"、\"1;;36\" 这类空分段会被部分终端当成 0，
渲染出意外样式，故一律按非法处理并返回 NIL。"
  (and (stringp style)
       (plusp (length style))
       (let ((ok t)
             (digits-in-segment 0))
         (loop for ch across style
               do (cond ((digit-char-p ch)
                         (incf digits-in-segment))
                        ((char= ch #\;)
                         (unless (plusp digits-in-segment)
                           (setf ok nil))
                         (setf digits-in-segment 0))
                        (t (setf ok nil))))
         (and ok (plusp digits-in-segment)))))

(defun ui-colorize (style text)
  "按 ANSI 参数着色（style 如 \"1;36\"）；颜色关闭时原样返回。
非字符串入参先规范化为字符串，避免 concatenate 抛类型错误。"
  (let ((body (if (stringp text) text (princ-to-string text)))
        (code (and (ui-style-valid-p style) style)))
    (if (and code (ui-color-on-p))
        (concatenate 'string *ui-esc* "[" code "m" body *ui-esc* "[0m")
        body)))

(defun ui-bold (s) (ui-colorize "1" s))
(defun ui-dim (s) (ui-colorize "90" s))
(defun ui-gray (s) (ui-colorize "90" s))
(defun ui-red (s) (ui-colorize "31" s))
(defun ui-green (s) (ui-colorize "32" s))
(defun ui-yellow (s) (ui-colorize "33" s))
(defun ui-blue (s) (ui-colorize "34" s))
(defun ui-magenta (s) (ui-colorize "35" s))
(defun ui-cyan (s) (ui-colorize "36" s))

;;; ── 语义标签（替代 emoji 的唯一提示方案） ───────────────

(defun ui-tag (label style)
  "生成彩色方括号标签，例如 (ui-tag \"成功\" \"1;32\") → [成功]。
label 非字符串时先规范化为字符串；nil 视为缺失标签，与纯空白标签一样
直接返回空串；标签内的 C0（除空白，统一折叠为单个空格）与 C1
控制字符（U+0080-U+009F，含 CSI 注入）一律丢弃；方括号改写为全角
「［］」以保持配对；标签超过 120 显示列时截断并补省略号，
避免污染终端或伪造颜色。"
  (let* ((raw (cond ((stringp label) label)
                    ((null label) "")
                    (t (princ-to-string label))))
         ;; 标签内若混入换行 / 制表符（例如把多行错误信息当标签传入），
         ;; 会打断「[标签] 内容」的单行形态并破坏方括号配对，
         ;; 故先把整段空白折叠成单个空格，再去掉首尾空白。
         (text (let ((out (make-string-output-stream))
                     (prev-blank nil))
                 (loop for ch across raw
                       do (if (member ch '(#\Space #\Tab #\Return #\Newline))
                              (unless prev-blank (write-char #\Space out))
                              (when (let ((code (char-code ch)))
                                      (and (> code 31)
                                           (/= code 127)
                                           (not (<= #x80 code #x9F))))
                                (write-char (case ch (#\[ #\［) (#\] #\］) (t ch)) out)))
                          (setf prev-blank
                                (and (member ch '(#\Space #\Tab #\Return #\Newline))
                                     t)))
                 (string-trim '(#\Space) (get-output-stream-string out)))))
    ;; 标签过长会把「[标签] 内容」压成整屏噪音，故限制最大可见长度；
    ;; 截断后可能留下尾随空白，再 trim 一次保持与短标签一致。
    (when (> (ui-display-columns text) 120)
      (setf text (string-trim '(#\Space)
                              (ui-truncate-display text 120))))
    (if (string= text "")
        ""
        (ui-colorize style (format nil "[~A]" text)))))

(defun ui-tag-ok (label) (ui-tag label "1;32"))
(defun ui-tag-err (label) (ui-tag label "1;31"))
(defun ui-tag-warn (label) (ui-tag label "1;33"))
(defun ui-tag-info (label) (ui-tag label "36"))
(defun ui-tag-key (label) (ui-tag label "1;34"))

(defun ui-rule (&optional (width 60) (ch #\─))
  "返回一条灰色分隔线；width 非正整数回退 60，超上限按 512 截断防超大分配，ch 非字符回退 #\\─。"
  (let ((w (if (and (integerp width) (plusp width))
               (min width 512)
               60))
        (c (if (characterp ch) ch #\─)))
    (ui-dim (make-string w :initial-element c))))

(defun ui-palette-preview ()
  "返回一行配色样例，便于 /color 命令验证终端是否支持颜色。"
  (format nil "~A ~A ~A ~A ~A"
          (ui-tag-ok "成功") (ui-tag-err "失败") (ui-tag-warn "警告")
          (ui-tag-info "提示") (ui-tag-key "配置")))

;;; ── 终端能力矩阵（一次判定，多处共用） ───────────────

(defun ui-unicode-safe-p ()
  "纯函数：常用制表符与全角码点能否按原码位往返；异常按不支持处理。"
  (handler-case
      (and (char= (code-char #x2500) #\─)
           (char= (code-char #x4E2D) #\中)
           (char= (code-char #xFF21) #\Ａ))
    (error () nil)))

(defun ui-width-bucket (width)
  "纯函数：把终端列宽归入 :narrow / :standard / :wide；非正整数按 :narrow。"
  (cond ((not (and (integerp width) (plusp width))) :narrow)
        ((< width 80) :narrow)
        ((<= width 120) :standard)
        (t :wide)))

(defun ui-capability-degrade-label (color unicode bucket)
  "纯函数：由颜色开关、Unicode 支持与列宽档位推导降级策略文案。
color 为 NIL 表示关闭颜色；unicode 为 NIL 表示只能输出 ASCII 制表符。"
  (cond ((not color) "纯文本")
        ((not unicode) "ASCII 制表符")
        ((eq bucket :narrow) "窄版折行")
        (t "全量渲染")))

(defun ui-normalized-columns (width &optional (fallback 80))
  "纯函数：把列宽入参规范化为正整数；非正整数取 fallback（非正整数则 80）。"
  (let ((fb (if (and (integerp fallback) (plusp fallback)) fallback 80)))
    (if (and (integerp width) (plusp width)) width fb)))

(defun ui-visible-length (text)
  "纯函数：统计可见字符数，统一调用 ui-ansi-sequence-end 跳过 CSI/OSC 控制序列；
非 SGR 的 CSI（如 ESC[2J）与 OSC 不再误吞其后的可见文本；非字符串按 0 处理。"
  (if (not (stringp text))
      0
      (let ((n 0) (i 0) (len (length text)) (esc (code-char 27)))
        (loop while (< i len)
              do (if (char= (char text i) esc)
                     (multiple-value-bind (next keep)
                         (ui-ansi-sequence-end text i)
                       (declare (ignore keep))
                       (setf i next))
                     (progn (incf n) (incf i))))
        n)))

(defun ui-wide-char-p (ch)
  "纯函数：判断字符是否为终端双宽（CJK / 全角 / 常见表情区）字符。"
  (and (characterp ch)
       (let ((code (char-code ch)))
         (or (<= #x1100 code #x115F)
             (<= #x2E80 code #xA4CF)
             (<= #xAC00 code #xD7A3)
             (<= #xF900 code #xFAFF)
             (<= #xFE30 code #xFE4F)
             (<= #xFF00 code #xFF60)
             (<= #xFFE0 code #xFFE6)
             (<= #x1F300 code #x1F64F)
             (<= #x1F680 code #x1F6FF)
             (<= #x1F900 code #x1F9FF)
             (<= #x1FA70 code #x1FAFF)
             (<= #x20000 code #x3FFFD)))))

(defun ui-ansi-sequence-end (text start)
  "纯函数：解析 text 从 start 起的 ANSI 序列，返回 (values 结束索引 是否保留)。
CSI 仅保留 SGR（终止字节为 m），其余 CSI 与全部 OSC 都丢弃；未终止序列吞到末尾并丢弃。"
  (let ((len (length text))
        (esc (code-char 27)))
    (cond
      ((or (not (integerp start))
           (< start 0)
           (>= (1+ start) len))
       (values len nil))
      ((char= (char text (1+ start)) #\[)
       (let ((j (+ start 2)))
         (loop while (and (< j len)
                          (or (< (char-code (char text j)) #x40)
                              (> (char-code (char text j)) #x7E)))
               do (incf j))
         (if (>= j len)
             (values len nil)
             (values (1+ j) (char= (char text j) #\m)))))
      ((char= (char text (1+ start)) #\])
       (let ((j (+ start 2)))
         (loop while (< j len)
               do (cond ((char= (char text j) (code-char 7))
                         (return (values (1+ j) nil)))
                        ((and (char= (char text j) esc)
                              (< (1+ j) len)
                              (char= (char text (1+ j)) #\\))
                         (return (values (+ j 2) nil)))
                        (t (incf j)))
               finally (return (values len nil)))))
      (t (values (min len (+ start 2)) nil)))))

(defun ui-display-columns (text)
  "纯函数：终端显示列宽，双宽字符计 2，跳过 CSI/OSC 控制序列；非字符串按 0。"
  (if (not (stringp text))
      0
      (let ((n 0) (i 0) (len (length text)) (esc (code-char 27)))
        (loop while (< i len) do
          (if (char= (char text i) esc)
              (multiple-value-bind (next keep)
                  (ui-ansi-sequence-end text i)
                (declare (ignore keep))
                (setf i next))
              (progn
                (incf n (if (ui-wide-char-p (char text i)) 2 1))
                (incf i))))
        n)))

(defun ui-truncate-display (text width &key (ellipsis "…"))
  "纯函数：把 text 截断到终端显示列宽 width 之内，双宽字符不拆半，
仅保留 SGR 序列；CSI 与 OSC 控制序列被丢弃；发生截断时补 ellipsis，
且若结果含 SGR 则追加 ESC[0m 收尾，避免样式泄漏与未闭合序列。"
  (let* ((w (ui-normalized-columns width))
         (s (if (stringp text) text (princ-to-string (or text ""))))
         (total (ui-display-columns s))
         (fits (<= total w))
         (raw-ell (if (stringp ellipsis) ellipsis ""))
         (ell (if (or fits (> (ui-display-columns raw-ell) w)) "" raw-ell))
         (limit (if fits w (- w (ui-display-columns ell))))
         (out (make-string-output-stream))
         (cols 0) (i 0) (len (length s))
         (esc (code-char 27))
         (saw-esc nil)
         (truncated nil))
    (loop while (< i len)
          do (cond
               ((char= (char s i) esc)
                (multiple-value-bind (next keep)
                    (ui-ansi-sequence-end s i)
                  (when keep
                    (write-string (subseq s i next) out)
                    (setf saw-esc t))
                  (setf i next)))
               (t
                (let ((cw (if (ui-wide-char-p (char s i)) 2 1)))
                  (if (> (+ cols cw) limit)
                      (setf truncated t
                            i len)
                      (progn (write-char (char s i) out)
                             (incf cols cw)
                             (incf i)))))))
    (let ((body (get-output-stream-string out)))
      (when truncated
        (setf body (concatenate 'string body ell)))
      (if (and truncated saw-esc)
          (concatenate 'string body *ui-esc* "[0m")
          body))))

(defun ui-render-check (text width &key expect-esc)
  "纯函数：断言显示列宽不超列宽且 ESC 有无符合预期，返回 (values ok 原因)。"
  (let* ((w (ui-normalized-columns width))
         (visible (ui-display-columns text))
         (has-esc (and (stringp text) (search *ui-esc* text))))
    (cond ((> visible w)
           (values nil (format nil "显示宽度 ~D 超过列宽 ~D" visible w)))
          ((and expect-esc (not has-esc))
           (values nil "期望含 ANSI 转义但未出现"))
          ((and (not expect-esc) has-esc)
           (values nil "期望纯文本却出现 ANSI 转义"))
          (t (values t nil)))))

(defun ui-strip-ansi (text)
  "纯函数：移除 CSI/OSC 控制序列，返回可见字符序列；非字符串按空串。"
  (if (not (stringp text))
      ""
      (let ((out (make-string-output-stream))
            (i 0) (len (length text)) (esc (code-char 27)))
        (loop while (< i len) do
          (if (char= (char text i) esc)
              (multiple-value-bind (next keep)
                  (ui-ansi-sequence-end text i)
                (declare (ignore keep))
                (setf i next))
              (progn (write-char (char text i) out) (incf i))))
        (get-output-stream-string out))))

(defun ui-sanitize-output (text &key (tty (not (ui-output-noninteractive-p)))
                                    (color (ui-color-on-p)))
  "按输出模式降级 ANSI 控制序列：仅 tty 且 color 为真时保留 SGR，
其余模式剥离全部 CSI/OSC；未终止序列吞到末尾且只计一次。
tty/color 显式传入时为纯函数；返回 (values 文本 剥离计数)，不改入参。"
  (if (not (stringp text))
      (values "" 0)
      (let ((out (make-string-output-stream))
            (i 0) (len (length text)) (esc (code-char 27))
            (stripped 0) (keep-sgr (and tty color)))
        (loop while (< i len) do
          (if (char= (char text i) esc)
              (multiple-value-bind (next keep)
                  (ui-ansi-sequence-end text i)
                (if (and keep-sgr keep)
                    (write-string (subseq text i next) out)
                    (incf stripped))
                (setf i next))
              (progn (write-char (char text i) out) (incf i))))
        (values (get-output-stream-string out) stripped))))

(defun ui-write-safe (text &optional (stream *standard-output*))
  "把 text 按输出模式降级后写入 stream，返回 (values 写入文本 剥离计数)。
TTY 判定按目标 stream 计算，避免显式传入文件/管道流时仍写入转义序列。"
  (multiple-value-bind (safe stripped)
      (ui-sanitize-output text
                          :tty (not (ui-output-noninteractive-p stream)))
    (write-string safe stream)
    (values safe stripped)))

(defun ui-invariant-next-state (state)
  "纯函数：线性同余伪随机状态推进，固定种子下结果可复现。"
  (mod (+ (* 1103515245 state) 12345) 2147483648))

(defun ui-invariant-sample (seed)
  "纯函数：由种子生成一条含 ANSI、CJK 双宽与空白的文本及目标列宽。"
  (let* ((s0 (ui-invariant-next-state (mod (abs seed) 2147483648)))
         (len (mod s0 13))
         (width (1+ (mod (ui-invariant-next-state s0) 20))))
    (let ((out (make-string-output-stream)) (state s0))
      (dotimes (k len)
        (setf state (ui-invariant-next-state state))
        (let ((pick (mod state 8)))
          (cond ((= pick 0)
                 (write-string (coerce (list (code-char 27) #\[ #\3 #\1 #\m) 'string) out))
                ((= pick 1)
                 (write-string (coerce (list (code-char 27) #\[ #\0 #\m) 'string) out))
                ((= pick 2) (write-char #\Space out))
                ((= pick 3) (write-char #\中 out))
                ((= pick 4) (write-char (code-char #x3042) out))
                ((= pick 5) (write-char (code-char #x1F600) out))
                ((= pick 6) (write-char #\a out))
                (t (write-char #\Z out)))))
      (values (get-output-stream-string out) width))))

(defun ui-render-invariant-self-test (&optional stream (seed 20261113) (count 200))
  "纯函数：固定种子生成随机样本，断言截断后不超列宽且省略号前为原可见前缀。"
  (let ((failures '()))
    (dotimes (k count)
      (multiple-value-bind (s w) (ui-invariant-sample (+ seed k))
        (let* ((out (ui-truncate-display s w))
               (cols (ui-display-columns out))
               (raw (ui-strip-ansi s))
               (shown (ui-strip-ansi out))
               (fits (<= (ui-display-columns s) w))
               (prefix (if (and (not fits) (plusp (length shown)))
                           (subseq shown 0 (1- (length shown)))
                           shown))
               (reason (cond ((> cols w)
                              (format nil "显示宽度 ~D 超过列宽 ~D" cols w))
                             ((not (eql 0 (search prefix raw)))
                              "省略号前内容不是原可见前缀")
                             (t nil))))
          (when reason
            (push (list k reason s w out) failures)
            (when stream
              (format stream "  ~A 样本#~D 种子~D 原因:~A 样本:~S 列宽:~D 输出:~S~%"
                      (ui-tag-err "渲染不变量失败") k (+ seed k) reason s w out))))))
    (nreverse failures)))

(defun ui-render-check-samples (&optional (stream *standard-output*))
  "用窄屏彩色 / 窄屏无色两组输入自测渲染不变量；返回失败列表并打印期望与实际。"
  (let ((cases (list (list "窄屏彩色" 40 (let ((*ui-color-mode* t)) (ui-rule 40)) t)
                     (list "窄屏无色" 40 (let ((*ui-color-mode* nil)) (ui-rule 40)) nil)
                     ;; 双宽字符必须按两列计：10 个汉字在 10 列宽下应判定超宽。
                     (list "双宽超列" 10 (make-string 10 :initial-element #\中) nil :over)
                     ;; 交通类表情（U+1F680 起）同样按双宽计，否则窄屏截断会溢出。
                     (list "火箭双宽" 10
                           (make-string 10 :initial-element (code-char #x1F680))
                           nil :over)
                     ;; 截断后的文本必须重新落回列宽内，且不残留未闭合 ANSI。
                     (list "截断不超列" 20
                           (ui-truncate-display (make-string 30 :initial-element #\中) 20)
                           nil)))
        (failures '()))
    (dolist (item cases)
      (destructuring-bind (name width text expect-esc &optional (expect :fits)) item
        (multiple-value-bind (ok reason)
            (ui-render-check text width :expect-esc expect-esc)
          (unless (if (eq expect :over) (not ok) ok)
            (push (list name reason) failures)
            (format stream "  ~A ~A 原因:~A~%"
                    (ui-tag-err "渲染断言失败") name
                    (or reason
                        (if (eq expect :over) "应判定超宽但通过" "应通过却判定超宽")))))))
    (append (nreverse failures)
            (ui-render-invariant-self-test stream))))

(defun ui-capability-summary (&key (width nil) (color :auto))
  "一行终端能力矩阵：颜色 / 列宽档位 / Unicode 制表符 + 降级策略。
width 与 color 可显式传入以便纯函数自测；color 为 :auto 时才实时探测。"
  (let* ((w (ui-normalized-columns
             (or width
                 (and (fboundp 'console-width) (ignore-errors (console-width)))
                 80)))
         (c (if (eq color :auto)
                (and (fboundp 'ui-color-on-p) (ignore-errors (ui-color-on-p)))
                color))
         (bucket (ui-width-bucket w))
         (unicode (ui-unicode-safe-p)))
    (format nil "颜色:~A 宽度:~D(~A) Unicode:~A 降级:~A"
            (if c "开" "关") w
            (ecase bucket (:narrow "窄") (:standard "标准") (:wide "宽"))
            (if unicode "支持" "纯ASCII")
            (ui-capability-degrade-label c unicode bucket))))

(defun ui-capability-samples ()
  "返回降级样例：(名称 期望文案 color unicode 列宽档位)。"
  (list (list "无色窄屏" "纯文本" nil t :narrow)
        (list "无色宽屏" "纯文本" nil t :wide)
        (list "纯ASCII" "ASCII 制表符" t nil :standard)
        (list "窄屏彩色" "窄版折行" t t :narrow)
        (list "宽屏彩色" "全量渲染" t t :wide)))

(defun ui-capability-samples-check (&optional (stream *standard-output*))
  "逐条校验 ui-capability-degrade-label；返回失败列表并打印期望与实际。"
  (let ((failures '()))
    (dolist (sample (ui-capability-samples))
      (destructuring-bind (name expect color unicode bucket) sample
        (let ((actual (ui-capability-degrade-label color unicode bucket)))
          (unless (string= expect actual)
            (push (list name expect actual) failures)
            (format stream "  ~A ~A 期望:~A 实际:~A~%"
                    (ui-tag-err "样例失败") name expect actual)))))
    (nreverse failures)))

(defparameter *ui-render-baseline-file* nil
  "渲染基线文件路径；NIL 表示关闭基线比对，默认不改变任何输出。")

(defun ui-split-lines (text)
  "纯函数：按换行切分文本并保留空行；非字符串按空串处理。"
  (let ((s (if (stringp text) text (princ-to-string (or text ""))))
        (lines '())
        (start 0))
    (loop for i from 0 below (length s)
          when (char= (char s i) (code-char 10))
            do (push (string-right-trim (list (code-char 13))
                                        (subseq s start i))
                     lines)
               (setf start (1+ i)))
    (push (string-right-trim (list (code-char 13)) (subseq s start))
          lines)
    (nreverse lines)))

(defun ui-first-diff-line (baseline current)
  "纯函数：逐行比对两段文本，返回首个差异的 (values 行号 基线行 当前行)；
完全一致时返回 (values nil nil nil)，行号从 1 开始。"
  (let ((b (ui-split-lines baseline))
        (c (ui-split-lines current))
        (i 0))
    (loop
      (cond ((and (null b) (null c))
             (return (values nil nil nil)))
            (t
             (let ((bl (pop b))
                   (cl (pop c)))
               (incf i)
               (unless (equal bl cl)
                 (return (values i bl cl)))))))))

(defparameter *ui-diff-fingerprint-log* '()
  "最近基线差异的原始记录（基线行 当前行），最多保留 200 条，仅用于只读指纹归并。")

(defun ui-diff-fingerprint (expected actual)
  "纯函数：按首个差异行的基线行与当前行内容生成指纹，忽略行号避免位移噪声。"
  (format nil "~A=>~A"
          (if (stringp expected)
              (string-trim '(#\Space #\Tab) expected)
              "<none>")
          (if (stringp actual)
              (string-trim '(#\Space #\Tab) actual)
              "<none>")))

(defun ui-diff-fingerprint-aggregate (records &key (top 5))
  "纯函数：把（基线行 当前行）记录折叠为按次数降序的（指纹 . 次数）列表。"
  (let ((counts (make-hash-table :test #'equal))
        (rows '()))
    (dolist (rec records)
      (incf (gethash (ui-diff-fingerprint (first rec) (second rec)) counts 0)))
    (maphash (lambda (fp n) (push (cons fp n) rows)) counts)
    (setf rows (sort rows (lambda (a b)
                            (if (= (cdr a) (cdr b))
                                (string< (car a) (car b))
                                (> (cdr a) (cdr b))))))
    (if (and top (> (length rows) top)) (subseq rows 0 top) rows)))

(defun ui-diff-fingerprint-record (expected actual)
  "记录一次差异并返回指纹；只保留最近 200 条，避免长期运行无界增长。"
  (push (list expected actual) *ui-diff-fingerprint-log*)
  (when (> (length *ui-diff-fingerprint-log*) 200)
    (setf *ui-diff-fingerprint-log* (subseq *ui-diff-fingerprint-log* 0 200)))
  (ui-diff-fingerprint expected actual))

(defun ui-diff-fingerprint-report (&optional (top 5) (stream *standard-output*))
  "只读报表：打印基线差异指纹 Top 频次并返回（指纹 . 次数）列表。"
  (let ((rows (ui-diff-fingerprint-aggregate *ui-diff-fingerprint-log* :top top)))
    (format stream "  ~A 基线差异指纹 Top~D~%" (ui-tag-info "指纹") (length rows))
    (dolist (row rows)
      (format stream "    ~D 次 ~A~%" (cdr row) (car row)))
    (finish-output stream)
    rows))

(defun ui-render-baseline-text ()
  "构造当前视觉层的基线文本：能力矩阵 + 配色样例，不含动态耗时。"
  (format nil "~A~%~A~%"
          (ui-capability-summary)
          (ui-palette-preview)))

(defun ui-read-file-text (path)
  "读取 path 的全部字符；读失败时向上传递错误，由调用方兜底。"
  (with-open-file (in path :direction :input)
    (let ((out (make-string-output-stream)))
      (loop for ch = (read-char in nil nil)
            while ch do (write-char ch out))
      (get-output-stream-string out))))

(defun ui-baseline-sync (path &optional (stream *standard-output*))
  "基线同步入口：path 为空返回 :disabled；文件不存在时静默写入基线并返回
:created；存在时比对当前渲染，一致返回 :same，不一致打印首个差异行并返回
:diff；读写异常打印原因并返回 :error。"
  (cond
    ((null path) :disabled)
    ((not (probe-file path))
     (handler-case
         (progn
           (with-open-file (out path :direction :output
                                     :if-exists :supersede
                                     :if-does-not-exist :create)
             (write-string (ui-render-baseline-text) out))
           :created)
       (error (e)
         (format stream "  ~A 基线写入失败: ~A~%"
                 (ui-tag-err "基线") e)
         :error)))
    (t
     (handler-case
         (multiple-value-bind (line expected actual)
             (ui-first-diff-line (ui-read-file-text path)
                                 (ui-render-baseline-text))
           (if line
               (progn
                 (format stream "  ~A 首个差异在第 ~D 行 基线:~S 当前:~S~%"
                         (ui-tag-err "基线差异") line expected actual)
                 (ui-diff-fingerprint-record expected actual)
                 :diff)
               :same))
       (error (e)
         (format stream "  ~A 基线读取失败: ~A~%"
                 (ui-tag-err "基线") e)
         :error)))))

(defun ui-capability-report ()
  "打印并返回终端能力矩阵；/color 与 Markdown 降级共用同一份判定。"
  (let* ((line (ui-capability-summary))
         (bad (handler-case (ui-capability-samples-check)
                (error (e)
                  (format t "  ~A 降级样例自检异常: ~A~%"
                          (ui-tag-err "自检") e)
                  (list (list "自检异常" "无异常" (princ-to-string e)))))))
    (format t "  ~A ~A~%" (ui-tag-info "能力") line)
    (when bad
      (format t "  ~A 降级样例失败 ~D 组~%" (ui-tag-err "自检") (length bad)))
    (let ((render-bad (handler-case (ui-render-check-samples)
                        (error (e)
                          (format t "  ~A 渲染断言异常: ~A~%"
                                  (ui-tag-err "自检") e)
                          (list (list "渲染断言异常" (princ-to-string e)))))))
      (when render-bad
        (format t "  ~A 渲染断言失败 ~D 组~%"
                (ui-tag-err "自检") (length render-bad))))
    (when *ui-render-baseline-file*
      (ui-baseline-sync *ui-render-baseline-file*))
    (when *ui-diff-fingerprint-log*
      (ui-diff-fingerprint-report))
    (finish-output)
    line))
