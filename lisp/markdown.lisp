;;;; lisp/markdown.lisp
;;;; 轻量级 Markdown → ANSI 终端渲染器（纯 Common Lisp，零依赖）
;;;;
;;;; 特性：
;;;;   1. 标题 / 列表 / 引用 / 代码块 / 行内样式
;;;;   2. 表格：按【显示宽度】对齐（中文=2 列、emoji=2 列），带边框
;;;;   3. CMD / GBK 等不支持 emoji 的终端：键帽数字、变体选择符、emoji 统一转成彩色文本标签

(in-package :cl-user)

(defparameter *md-color-mode* :auto
  "Markdown 颜色模式：:auto 自动检测终端 / t 强制开启 / nil 关闭。")

(defparameter *md-emoji-mode* :auto
  "emoji 处理：:auto 与 t 一律转成彩色文本标签（默认不显示 emoji）；nil 保留原样。")

(defparameter *md-code-inline-style* "33"
  "行内代码的 ANSI 样式：默认黄色前景、不填充背景，避免整段代码块变蓝。")

(defparameter *md-esc* (string (code-char 27))
  "ANSI 转义字符 ESC。")

;;; ── ANSI 基础 ──────────────────────────────────────────────

(defun md-color-on-p ()
  "判断是否启用 ANSI 颜色（复用 ui.lisp 的终端检测，支持 Windows CMD 自动开启 VT）。"
  (cond
    ((null *md-color-mode*) nil)
    ((eq *md-color-mode* t) t)
    ((fboundp 'ui-color-on-p) (funcall 'ui-color-on-p))
    (t (and (null (uiop:getenv "NO_COLOR"))
            (or (uiop:getenv "WT_SESSION")
                (uiop:getenv "TERM")
                (uiop:getenv "COLORTERM")
                (uiop:getenv "ConEmuANSI"))))))

(defun md-ascii-word-p (c)
  "ASCII 字母/数字判定（中文等宽字符不算词内字符）。"
  (let ((code (char-code c)))
    (or (<= 48 code 57) (<= 65 code 90) (<= 97 code 122))))

(defun md-lisp-symbol-p (s)
  "判断文本是否像 Lisp 标识符（earmuff 变量、my-func-name 等）。
  此类文本在 * 或 _ 强调解析时保持字面量，避免星号被当作斜体标记吞掉。"
  (and (plusp (length s))
       (<= (length s) 64)
       (let ((has-sep nil) (ok t))
         (loop for c across s
               do (cond ((or (md-ascii-word-p c) (char= c #\*)) nil)
                        ((find c "-_+/=<>!?.") (when (or (char= c #\-) (char= c #\_))
                                                  (setf has-sep t)))
                        (t (setf ok nil) (return))))
         (and ok has-sep))))

(defun md-wrap (code text)
  (if (md-color-on-p)
      (concatenate 'string *md-esc* "[" code "m" text *md-esc* "[0m")
      text))

(defun md-bold (s) (md-wrap "1" s))
(defun md-italic (s) (md-wrap "3" s))
(defun md-underline (s) (md-wrap "4" s))
(defun md-gray (s) (md-wrap "90" s))
(defun md-red (s) (md-wrap "31" s))
(defun md-green (s) (md-wrap "32" s))
(defun md-yellow (s) (md-wrap "33" s))
(defun md-blue (s) (md-wrap "34" s))
(defun md-cyan (s) (md-wrap "36" s))

;;; ── 纯文本降级：emoji / 键帽数字 / 变体选择符 ─────────────

(defparameter *md-emoji-tags*
  '(("✅" "成功" "1;32") ("✔" "成功" "1;32") ("☑" "成功" "1;32") ("✓" "成功" "1;32")
    ("❌" "失败" "1;31") ("✘" "失败" "1;31") ("❎" "失败" "1;31")
    ("⚠" "警告" "1;33") ("❗" "警告" "1;33")
    ("❓" "问" "36") ("❔" "问" "36") ("ℹ" "提示" "36") ("💡" "提示" "1;36")
    ("🔥" "要点" "1;35") ("⭐" "*" "33") ("✨" "*" "33") ("🌟" "*" "33")
    ("🔁" "重载" "1;35") ("🔄" "重载" "1;35") ("🔃" "重载" "1;35")
    ("🔧" "工具" "1;34") ("🛠" "工具" "1;34") ("⚙" "配置" "34")
    ("🧪" "测试" "34") ("🔍" "搜索" "36")
    ("📄" "文件" "34") ("📝" "笔记" "36") ("📌" "备注" "36") ("📖" "文档" "36")
    ("📁" "目录" "34") ("📂" "目录" "34") ("🗂" "目录" "34")
    ("🗑" "删除" "1;31") ("🧹" "清理" "31")
    ("🚀" "启动" "1;36") ("👉" "->" "36") ("⏳" "等待" "2")
    ("🎉" "完成" "1;32") ("👋" "再见" "36") ("📦" "包" "34")
    ("🧠" "思考" "1;35") ("🎨" "样式" "35")
    ("🔒" "锁定" "33") ("🔓" "解锁" "32") ("📊" "统计" "36") ("🛡" "安全" "33"))
  "常见 emoji → 彩色文本标签映射（默认不再输出任何 emoji）。")

(defun md-emoji-clean-p ()
  "是否需要把 emoji 转成彩色文本标签（:auto 与 t 均转换；nil 保留原样）。"
  (not (null *md-emoji-mode*)))

(defun md-tag (label style)
  "输出彩色方括号标签；ui.lisp 缺失时退化为纯文本。"
  (if (fboundp 'ui-tag)
      (funcall 'ui-tag label style)
      (format nil "[~A]" label)))

(defun md-emoji-code-p (code)
  (or (<= #x1F000 code #x1FAFF)
      (<= #x2600 code #x27BF)
      (<= #x2B00 code #x2BFF)))

(defun md-clean-text (text)
  "把 emoji / 键帽数字 / 变体选择符统一转成彩色文本标签（不输出 emoji）。"
  (let ((n (length text))
        (clean-p (md-emoji-clean-p)))
    (with-output-to-string (out)
      (loop with i = 0
            while (< i n)
            do (let* ((ch (char text i))
                      (code (char-code ch))
                      (rep (and clean-p
                                (assoc (string ch) *md-emoji-tags* :test #'string=))))
                 (cond
                   ;; 键帽数字：'5' + 可选 U+FE0F + U+20E3 → "5."
                   ((and clean-p (or (digit-char-p ch) (char= ch #\#) (char= ch #\*))
                         (let ((j (1+ i)))
                           (when (and (< j n) (= (char-code (char text j)) #xFE0F))
                             (incf j))
                           (and (< j n) (= (char-code (char text j)) #x20E3))))
                    (write-string (if (digit-char-p ch)
                                      (format nil "~C." ch)
                                      (format nil "[~C]" ch))
                                  out)
                    (setf i (+ i (if (and (< (1+ i) n)
                                          (= (char-code (char text (1+ i))) #xFE0F))
                                     3 2))))
                   ;; 变体选择符 / ZWJ / 孤立键帽 → 丢弃
                   ((and clean-p (or (= code #xFE0F) (= code #xFE0E) (= code #x200D) (= code #x20E3)))
                    (incf i))
                   ;; 已知 emoji → ASCII
                   (rep (write-string (md-tag (second rep) (third rep)) out) (incf i))
                   ;; 未知 emoji（CMD 下必乱码）→ 丢弃
                   ((and clean-p (md-emoji-code-p code)) (incf i))
                   ;; 终端控制字符（ESC / BEL / 退格等）一律丢弃：模型输出里的裸 ESC
                   ;; 会在 md-wrap 之外直接改写终端状态，也会让显示宽度计算失真；
                   ;; 保留 Tab / 换行 / 回车，避免破坏缩进与后续按行切分
                   ((and (< code #x20)
                         (/= code #x09) (/= code #x0A) (/= code #x0D))
                    (incf i))
                   (t (write-char ch out) (incf i))))))))

;;; ── 显示宽度（中文 / emoji 记 2 列） ───────────────────────

(defun md-wide-code-p (code)
  (or (<= #x1100 code #x115F)
      (<= #x2E80 code #xA4CF)
      (<= #xAC00 code #xD7A3)
      (<= #xF900 code #xFAFF)
      (<= #xFE30 code #xFE4F)
      (<= #xFF00 code #xFF60)
      (<= #xFFE0 code #xFFE6)
      (<= #x2600 code #x27BF)
      (<= #x2B00 code #x2BFF)
      (<= #x1F000 code #x1FAFF)))

(defun md-zero-code-p (code)
  (or (<= #x0300 code #x036F)
      (<= #x200B code #x200F)
      (<= #xFE00 code #xFE0F)
      (= code #x20E3)))

(defun md-display-width (s)
  "计算终端显示宽度（ANSI 序列记 0 列，中文/emoji 记 2 列）。"
  (let ((n (length s))
        (w 0))
    (loop with i = 0
          while (< i n)
          do (let ((ch (char s i)))
               (if (char= ch (code-char 27))
                   (let ((end (position #\m s :start i)))
                     (setf i (if end (1+ end) (1+ i))))
                   (let ((code (char-code ch)))
                     (cond ((md-zero-code-p code))
                           ((md-wide-code-p code) (incf w 2))
                           (t (incf w)))
                     (incf i)))))
    w))

;;; ── 行内解析 ──────────────────────────────────────────────

(defun md-inline (text)
  "渲染行内 Markdown：`代码`、**粗体**、*斜体*、~~删除线~~、[链接](url)。"
  (with-output-to-string (out)
    (let ((i 0)
          (n (length text)))
      (labels ((emit (s) (write-string s out))
               (has-at-p (prefix pos)
                 (and (<= (+ pos (length prefix)) n)
                      (string= prefix text :start2 pos
                                      :end2 (+ pos (length prefix))))))
        (loop while (< i n)
              do (let ((ch (char text i)))
                   (cond
                     ((char= ch #\`)
                      (let ((end (position #\` text :start (1+ i))))
                        (if end
                            (progn (emit (md-wrap *md-code-inline-style* (subseq text (1+ i) end)))
                                   (setf i (1+ end)))
                            (progn (emit (string ch)) (incf i)))))
                     ((has-at-p "**" i)
                      (let ((end (search "**" text :start2 (+ i 2))))
                        (if end
                            (progn (emit (md-bold (md-inline (subseq text (+ i 2) end))))
                                   (setf i (+ end 2)))
                            (progn (emit "**") (incf i 2)))))
                     ((has-at-p "~~" i)
                      (let ((end (search "~~" text :start2 (+ i 2))))
                        (if end
                            (progn (emit (md-gray (md-inline (subseq text (+ i 2) end))))
                                   (setf i (+ end 2)))
                            (progn (emit "~~") (incf i 2)))))
                     ((or (char= ch #\*) (char= ch #\_))
                      (let* ((marker (string ch))
                             (end (search marker text :start2 (1+ i)))
                             (prev-ok (or (= i 0)
                                          (not (md-ascii-word-p (char text (1- i))))))
                             (next-ok (and end
                                           (or (>= (1+ end) n)
                                               (not (md-ascii-word-p (char text (1+ end))))))))
                        (if (and end (> end (1+ i)) prev-ok next-ok
                                 (let ((inner (subseq text (1+ i) end)))
                                   (and (plusp (length inner))
                                        (not (member (char inner 0) '(#\Space #\Tab #\Newline #\Return)))
                                        (not (member (char inner (1- (length inner)))
                                                     '(#\Space #\Tab #\Newline #\Return))))))
                            (if (md-lisp-symbol-p (subseq text (1+ i) end))
                                ;; Lisp 标识符：原样保留 *星号*，不渲染成斜体
                                (progn (emit (subseq text i (1+ end)))
                                       (setf i (1+ end)))
                                (progn (emit (md-italic (md-inline (subseq text (1+ i) end))))
                                       (setf i (1+ end))))
                            (progn (emit (string ch)) (incf i)))))
                     ((char= ch #\[)
                      ;; 链接目标必须紧跟右方括号：否则 ] 与 ( 之间的正文会被静默丢弃
                      ;; （emoji 标签 "[成功]" 后接括号时也会被误判成链接）
                      (let* ((close (position #\] text :start (1+ i)))
                             (open (and close (< (1+ close) n)
                                        (char= (char text (1+ close)) #\()
                                        (1+ close)))
                             (fin (and open (position #\) text :start (1+ open)))))
                        (if fin
                            (progn
                              (emit (md-underline
                                     (md-blue (md-inline (subseq text (1+ i) close)))))
                              (emit (md-gray (format nil " (~A)" (subseq text (1+ open) fin))))
                              (setf i (1+ fin)))
                            (progn (emit "[") (incf i)))))
                     (t (emit (string ch)) (incf i)))))))))

;;; ── 行结构识别 ────────────────────────────────────────────

(defun md-split-lines (text)
  (let ((lines '())
        (start 0)
        (len (length text)))
    (loop
      (let ((nl (position #\Newline text :start start)))
        (if nl
            (progn (push (subseq text start nl) lines)
                   (setf start (1+ nl)))
            (progn (push (subseq text start len) lines)
                   (return)))))
    (nreverse lines)))

(defun md-prefix-p (prefix str)
  (let ((pl (length prefix)))
    (and (<= pl (length str))
         (string= prefix str :start2 0 :end2 pl))))

(defun md-leading-spaces (line)
  (let ((i 0)
        (n (length line)))
    (loop while (and (< i n) (member (char line i) '(#\Space #\Tab)))
          do (incf i))
    i))

(defun md-heading (line)
  "返回 (values 级别 文本)；非标题时级别为 0。"
  (let ((i 0)
        (n (length line)))
    (loop while (and (< i n) (char= (char line i) #\#)) do (incf i))
    (if (and (> i 0)
             (or (= i n) (char= (char line i) #\Space)))
        (values (min i 4) (string-left-trim '(#\Space #\Tab) (subseq line i)))
        (values 0 line))))

(defun md-hr-p (trimmed)
  (and (>= (length trimmed) 3)
       (let ((c (char trimmed 0)))
         (and (member c '(#\- #\* #\_))
              (every (lambda (ch) (or (char= ch c) (char= ch #\Space))) trimmed)))))

(defun md-quote-p (trimmed)
  (and (> (length trimmed) 0) (char= (char trimmed 0) #\>)))

(defun md-ulist-p (trimmed)
  (and (>= (length trimmed) 2)
       (member (char trimmed 0) '(#\- #\* #\+))
       (char= (char trimmed 1) #\Space)))

(defun md-olist (trimmed)
  (let ((dot (position #\. trimmed)))
    (when (and dot (> dot 0) (<= dot 3)
               (every #'digit-char-p (subseq trimmed 0 dot))
               (> (length trimmed) (1+ dot))
               (char= (char trimmed (1+ dot)) #\Space))
      dot)))

(defun md-table-p (trimmed)
  (and (> (length trimmed) 1) (char= (char trimmed 0) #\|)))

;;; ── 表格渲染（按显示宽度对齐） ────────────────────────────

(defun md-split-cells (line)
  "按 | 拆分单元格，去掉首尾空单元格。"
  (let ((cells '())
        (start 0)
        (n (length line)))
    (loop
      (let ((p (position #\| line :start start)))
        (push (string-trim '(#\Space #\Tab) (subseq line start (or p n))) cells)
        (if p (setf start (1+ p)) (return))))
    (let ((res (nreverse cells)))
      (when (and res (string= (first res) "")) (pop res))
      (when (and res (string= (car (last res)) "")) (setf res (butlast res)))
      res)))

(defun md-separator-cell-p (cell)
  (and (> (length cell) 0)
       (find #\- cell)
       (every (lambda (ch) (member ch '(#\- #\: #\Space))) cell)))

(defun md-separator-row-p (cells)
  (and cells (every #'md-separator-cell-p cells)))

(defun md-pad-to (s width)
  "右侧补空格到指定显示宽度。"
  (let ((delta (- width (md-display-width s))))
    (if (> delta 0)
        (concatenate 'string s (make-string delta :initial-element #\Space))
        s)))

(defun md-border-line (widths left mid right)
  (with-output-to-string (o)
    (write-string left o)
    (loop for w in widths
          for k from 0
          do (when (> k 0) (write-string mid o))
             (write-string (make-string (+ w 2) :initial-element #\─) o))
    (write-string right o)))

(defparameter *md-table-max-col-width* 36
  "单列最大显示宽度（超出则自动折行）。")

(defparameter *md-table-max-width* 92
  "整表最大显示宽度（含边框与内边距；超出时压缩最宽的列）。")

(defun md-split-words (s)
  "按空格切词（连续空格视为一个分隔）。"
  (let ((words '())
        (start nil)
        (n (length s)))
    (loop for i from 0 below n
          do (let ((ch (char s i)))
               (if (char= ch #\Space)
                   (when start
                     (push (subseq s start i) words)
                     (setf start nil))
                   (unless start (setf start i)))))
    (when start (push (subseq s start n) words))
    (nreverse words)))

(defun md-hard-split (s width)
  "按显示宽度逐字符硬折（不拆开中文 / emoji）。"
  (let ((lines '())
        (cur '())
        (cur-w 0))
    (flet ((flush ()
             (push (coerce (nreverse cur) 'string) lines)
             (setf cur nil cur-w 0)))
      (loop for ch across s
            do (let* ((code (char-code ch))
                      (w (cond ((md-zero-code-p code) 0)
                               ((md-wide-code-p code) 2)
                               (t 1))))
                 (when (and (> (+ cur-w w) width) (> cur-w 0))
                   (flush))
                 (push ch cur)
                 (incf cur-w w)))
      (flush))
    (nreverse lines)))

(defun md-wrap-text (s width)
  "按显示宽度折行：优先在空格处断行，只有超长单词才逐字符硬折。"
  (cond
    ((zerop (length s)) (list ""))
    ((<= (md-display-width s) width) (list s))
    (t
     (let ((lines '())
           (cur ""))
       (dolist (w (md-split-words s))
         (let ((cand (if (zerop (length cur))
                         w
                         (concatenate 'string cur " " w))))
           (cond
             ((<= (md-display-width cand) width)
              (setf cur cand))
             (t
              (when (> (length cur) 0) (push cur lines))
              (setf cur "")
              (dolist (piece (md-hard-split w width))
                (push piece lines))
              (when lines
                (setf cur (pop lines)))))))
       (when (> (length cur) 0) (push cur lines))
       (or (nreverse lines) (list ""))))))

(defun md-fit-widths (widths)
  "整表过宽时逐格压缩最宽的列（含边框与内边距一起计算，最低保留 6）。"
  (let* ((ws (copy-list widths))
         (n (length ws)))
    (flet ((total () (+ (reduce #'+ ws) (* 3 n) 1)))
      (loop while (and (> (total) *md-table-max-width*)
                       (> (reduce #'max ws) 6))
            do (let* ((maxw (reduce #'max ws))
                      (pos (position maxw ws)))
                 (setf (nth pos ws) (1- maxw)))))
    ws))

(defun md-render-table (lines)
  "把连续的表格行渲染成等宽对齐、可自动折行的表格。"
  (let* ((rows (mapcar #'md-split-cells lines))
         (sep (position-if #'md-separator-row-p rows))
         (head (when (and sep (> sep 0)) (subseq rows 0 sep)))
         (body (if sep (subseq rows (1+ sep)) rows))
         (all (append head body)))
    (if (or (null all)
            (zerop (reduce #'max all :key #'length :initial-value 0)))
        ""
        (let* ((ncols (apply #'max (mapcar #'length all)))
               (plain (mapcar (lambda (r)
                                (loop for k from 0 below ncols
                                      collect (or (nth k r) "")))
                              all))
               (widths (make-list ncols :initial-element 1)))
          (dolist (r plain)
            (loop for cell in r
                  for k from 0 below ncols
                  do (setf (nth k widths)
                           (max (nth k widths)
                                (min *md-table-max-col-width*
                                     (md-display-width cell))))))
          (setf widths (md-fit-widths widths))
          (with-output-to-string (out)
            (format out "~A~%" (md-border-line widths "┌" "┬" "┐"))
            (loop for r in plain
                  for idx from 0
                  do (progn
                       (let* ((chunks (loop for cell in r
                                            for k from 0 below ncols
                                            collect (md-wrap-text cell (nth k widths))))
                              (height (reduce #'max chunks :key #'length :initial-value 0)))
                         (loop for li from 0 below height
                               do (progn
                                    (write-string "│" out)
                                    (loop for k from 0 below ncols
                                          do (let ((rendered (md-inline (or (nth li (nth k chunks)) ""))))
                                               (write-string " " out)
                                               (write-string (md-pad-to rendered (nth k widths)) out)
                                               (write-string " │" out)))
                                    (terpri out))))
                       (when (and head (> (length head) 0)
                                  (= idx (1- (length head))))
                         (format out "~A~%" (md-border-line widths "├" "┼" "┤")))))
            (format out "~A" (md-border-line widths "└" "┴" "┘")))))))
;;; ── 主渲染入口 ────────────────────────────────────────────

(defun markdown-to-ansi (text)
  "把 Markdown 文本转换为适合终端显示的字符串。"
  (let ((lines (mapcar (lambda (l) (string-right-trim '(#\Return) l))
                       (md-split-lines (md-clean-text (or text "")))))
        (in-code nil)
        (lang ""))
    (with-output-to-string (out)
      (loop with rest = lines
            while rest
            do (let ((raw (pop rest)))
                 (let* ((trimmed (string-left-trim '(#\Space #\Tab) raw))
                        (hmv (multiple-value-list (md-heading raw)))
                        (hlevel (first hmv))
                        (htext (second hmv))
                        (pad (make-string (md-leading-spaces raw) :initial-element #\Space)))
                   (cond
                     ;; 1. 代码围栏
                     ((md-prefix-p "```" trimmed)
                      (if in-code
                          (if (md-fence-closes-p trimmed)
                              (progn (format out "~A~%" (md-gray "  └────────"))
                                     (setf in-code nil))
                              (format out "~A~%" (md-wrap "37" (format nil "  │ ~A" raw))))
                          (progn
                            (setf in-code t
                                  lang (string-trim '(#\Space #\Tab) (subseq trimmed 3)))
                            (format out "~A~%"
                                    (md-gray (format nil "  ┌── ~A"
                                                     (if (zerop (length lang)) "code" lang)))))))
                     ;; 2. 代码块内容
                     (in-code
                      (format out "~A~%" (md-wrap "37" (format nil "  │ ~A" raw))))
                     ;; 3. 空行
                     ((zerop (length trimmed))
                      (format out "~%"))
                     ;; 4. 标题
                     ((> hlevel 0)
                      (let ((body (md-inline htext)))
                        (format out "~A~%"
                                (cond ((= hlevel 1) (md-wrap "1;4;36" (format nil "◆ ~A" body)))
                                      ((= hlevel 2) (md-wrap "1;36" (format nil "◇ ~A" body)))
                                      ((= hlevel 3) (md-wrap "36" (format nil "● ~A" body)))
                                      (t (md-wrap "36" (format nil "· ~A" body)))))))
                     ;; 5. 分割线
                     ((md-hr-p trimmed)
                      (format out "~A~%" (md-gray (make-string 52 :initial-element #\─))))
                     ;; 6. 引用
                     ((md-quote-p trimmed)
                      (let ((body (md-inline (string-left-trim '(#\Space #\Tab #\>) (subseq trimmed 1)))))
                        (format out "~A~%" (md-gray (format nil "  │ ~A" body)))))
                     ;; 7. 无序列表
                     ((md-ulist-p trimmed)
                      (format out "~A~%" (format nil "~A~A ~A"
                                                 pad (md-gray "•")
                                                 (md-inline (subseq trimmed 2)))))
                     ;; 8. 有序列表
                     ((md-olist trimmed)
                      (let* ((dot (md-olist trimmed))
                             (num (subseq trimmed 0 (1+ dot)))
                             (body (subseq trimmed (+ dot 2))))
                        (format out "~A~%" (format nil "~A~A ~A"
                                                   pad (md-cyan num) (md-inline body)))))
                     ;; 9. 表格：连续以 | 开头的行作为整体对齐
                     ((md-table-p trimmed)
                      (let ((block (list raw)))
                        (loop while (and rest
                                         (md-table-p (string-left-trim '(#\Space #\Tab) (first rest))))
                              do (push (pop rest) block))
                        (format out "~A~%" (md-render-table (nreverse block)))))
                     ;; 10. 普通段落
                     (t (format out "~A~%" (md-inline raw))))))))))

(defun render-markdown (text)
  "CLI 统一入口：渲染 Markdown；任何异常都降级为原文。"
  (handler-case (markdown-to-ansi (or text ""))
    (error () (or text ""))))

;;; ── 流式渲染（SSE 正文增量逐行渲染） ─────────────────────
;;;
;;; 背景：llm-client 的流式输出原先直接把 text_delta 原样写到终端，
;;; 屏幕上出现的永远是未渲染的 Markdown（**粗体**、``` 围栏、| 表格）。
;;; 这里提供一个按行累积的流式渲染器：
;;;   - 普通行（标题 / 列表 / 引用 / 段落 / 分割线）立即渲染输出；
;;;   - 代码围栏按状态逐行渲染；
;;;   - 表格必须整块对齐，先缓存，遇到非表格行或流结束时统一输出。

(defun md-render-plain-line (raw &optional (out *standard-output*))
  "渲染一行非代码、非表格的 Markdown（空行 / 标题 / 分割线 / 引用 / 列表 / 段落）。"
  (let* ((trimmed (string-left-trim '(#\Space #\Tab) raw))
         (hmv (multiple-value-list (md-heading raw)))
         (hlevel (first hmv))
         (htext (second hmv))
         (pad (make-string (md-leading-spaces raw) :initial-element #\Space)))
    (cond
      ((zerop (length trimmed))
       (terpri out))
      ((> hlevel 0)
       (let ((body (md-inline htext)))
         (format out "~A~%"
                 (cond ((= hlevel 1) (md-wrap "1;4;36" (format nil "◆ ~A" body)))
                       ((= hlevel 2) (md-wrap "1;36" (format nil "◇ ~A" body)))
                       ((= hlevel 3) (md-wrap "36" (format nil "● ~A" body)))
                       (t (md-wrap "36" (format nil "· ~A" body)))))))
      ((md-hr-p trimmed)
       (format out "~A~%" (md-gray (make-string 52 :initial-element #\─))))
      ((md-quote-p trimmed)
       (let ((body (md-inline (string-left-trim '(#\Space #\Tab #\>) (subseq trimmed 1)))))
         (format out "~A~%" (md-gray (format nil "  │ ~A" body)))))
      ((md-ulist-p trimmed)
       (format out "~A~%" (format nil "~A~A ~A"
                                  pad (md-gray "•")
                                  (md-inline (subseq trimmed 2)))))
      ((md-olist trimmed)
       (let* ((dot (md-olist trimmed))
              (num (subseq trimmed 0 (1+ dot)))
              (body (subseq trimmed (+ dot 2))))
         (format out "~A~%" (format nil "~A~A ~A"
                                    pad (md-cyan num) (md-inline body)))))
      (t (format out "~A~%" (md-inline raw))))))

(defparameter *md-stream-max-line-length* 4096
  "流式渲染中单行未结束内容的强制输出阈值（字符数），防止超长无换行正文长时间不显示。")

(defparameter *md-stream-max-table-rows* 200
  "流式渲染中表格块的最大缓存行数；超出即分段渲染输出，防止无界缓存与长时间无显示。")

(defstruct (md-stream (:constructor md-stream-start))
  "流式 Markdown 渲染状态：跨增量保留未完成行、代码围栏与待输出表格。"
  (pending "" :type string)
  (in-code nil)
  (table nil))

(defvar *md-stream-out* *standard-output*
  "流式渲染输出流；默认绑定 *standard-output*，入口函数可按需动态重定向以便只读自测。")

(defun md-redirect-case-run (text max-line)
  "只读执行一类流式样例：分别捕获目标流与标准输出，返回目标字节数、标准输出字节数与渲染变量稳定性。"
  (let* ((target (make-string-output-stream))
         (stdout (make-string-output-stream))
         (st (md-stream-start))
         (before (list *md-stream-max-line-length* *md-color-mode* *md-stream-max-table-rows*)))
    (let ((*standard-output* stdout)
          (*md-stream-max-line-length* max-line))
      (md-stream-feed st text target)
      (md-stream-finish st target))
    (list :target-bytes (length (get-output-stream-string target))
          :stdout-bytes (length (get-output-stream-string stdout))
          :vars-stable (equal before
                              (list *md-stream-max-line-length* *md-color-mode* *md-stream-max-table-rows*)))))

(defun md-redirect-fingerprint (rows)
  "对流式重定向逐类回执做确定性折叠哈希，供连续两次一致性比对。"
  (let ((h 2166136261))
    (dolist (row rows)
      (loop for c across row
            do (setf h (mod (+ (* h 16777619) (char-code c)) 4294967296))))
    h))

(defun md-stream-redirect-selftest ()
  "流式渲染输出流重定向完整性门禁：段落、标题、列表、引用、围栏、表格与超长表行七类样例在自定义输出流下运行，断言目标流有字节、标准输出零写入、渲染变量不变，输出逐类回执与稳定指纹；纯只读自测。"
  (let ((cases (list (list "段落" (format nil "纯文本段落~%") 4096)
                     (list "标题" (format nil "# 标题~%") 4096)
                     (list "列表" (format nil "- 项目~%") 4096)
                     (list "引用" (format nil "> 引用~%") 4096)
                     (list "围栏" (format nil "```~%代码块~%```~%") 4096)
                     (list "表格" (format nil "| a | b |~%|---|---|~%| 1 | 2 |~%") 4096)
                     (list "超长表行" "| 超长表格行内容需要强制输出 |" 8))))
    (flet ((run-once ()
             (mapcar (lambda (item)
                       (destructuring-bind (name text max-line) item
                         (let ((r (md-redirect-case-run text max-line)))
                           (list :name name
                                 :target (getf r :target-bytes)
                                 :stdout (getf r :stdout-bytes)
                                 :vars (getf r :vars-stable)))))
                     cases))
           (receipt (x)
             (format nil "~A:t=~D:s=~D:v=~A"
                     (getf x :name) (getf x :target) (getf x :stdout)
                     (if (getf x :vars) "ok" "drift"))))
      (let* ((r1 (run-once))
             (r2 (run-once))
             (receipts (mapcar #'receipt r1))
             (fp1 (md-redirect-fingerprint receipts))
             (fp2 (md-redirect-fingerprint (mapcar #'receipt r2)))
             (pass (every (lambda (x)
                            (and (plusp (getf x :target))
                                 (zerop (getf x :stdout))
                                 (getf x :vars)))
                          r1)))
        (list :all-pass-p pass
              :stable-p (= fp1 fp2)
              :fingerprint fp1
              :cases receipts)))))

(defun md-stream-flush-table (st)
  "把缓存的表格块整体渲染输出（表格必须整块对齐，不能逐行输出）。
   渲染异常（如畸形单元格导致对齐计算失败）时降级为原文逐行输出，
   避免流式正文在中途整体中断。"
  (let ((rows (md-stream-table st)))
    (when rows
      (setf (md-stream-table st) nil)
      (let* ((table (nreverse rows))
             (rendered (handler-case (md-render-table table)
                         (error () nil))))
        ;; 渲染结果为空（例如只有 | 或 || 的空表格行）时降级输出原文，
        ;; 否则这些行会在流式输出中被静默丢弃
        (if (and rendered (plusp (length rendered)))
            (write-string rendered *md-stream-out*)
            (dolist (r table)
              (format *md-stream-out* "~A~%" (md-wrap "37" r))))
        (terpri *md-stream-out*)))))

(defun md-fence-closes-p (trimmed)
  "判断代码块内的围栏行是否真正闭合：只允许不少于 3 个反引号与空白。
   代码块内以 ``` 开头的示例文本（如 ```python）不应提前闭合围栏。"
  (let* ((n (length trimmed))
         (rest (and (>= n 3) (string-left-trim (list (code-char 96)) trimmed))))
    (and rest
         (>= (- n (length rest)) 3)
         (zerop (length (string-trim '(#\Space #\Tab) rest))))))

(defun md-stream-emit-line (raw st)
  "渲染一个完整行；表格行先入缓存，其余立即输出。\n   普通行（标题 / 列表 / 引用 / 行内样式）渲染异常时降级为原文输出，\n   避免单行解析失败中断整个 SSE 流。"
  (let ((trimmed (string-left-trim '(#\Space #\Tab) raw)))
    (cond
      ((md-prefix-p "```" trimmed)
       (md-stream-flush-table st)
       (if (md-stream-in-code st)
           (if (md-fence-closes-p trimmed)
               (progn (format *md-stream-out* "~A~%" (md-gray "  └────────"))
                      (setf (md-stream-in-code st) nil))
               (format *md-stream-out* "~A~%" (md-wrap "37" (format nil "  │ ~A" raw))))
           (let ((lang (string-trim '(#\Space #\Tab) (subseq trimmed 3))))
             (setf (md-stream-in-code st) t)
             (format *md-stream-out* "~A~%"
                     (md-gray (format nil "  ┌── ~A"
                                      (if (zerop (length lang)) "code" lang)))))))
      ((md-stream-in-code st)
       (format *md-stream-out* "~A~%" (md-wrap "37" (format nil "  │ ~A" raw))))
      ((md-table-p trimmed)
       (push raw (md-stream-table st))
       ;; 表格缓存有上限：超长表格或模型持续输出表格时立即分段输出，
       ;; 避免缓存无界增长、以及整块表格迟迟不显示
       (let ((limit (let ((v *md-stream-max-table-rows*))
                      (if (and (integerp v) (not (minusp v))) v 200))))
         (when (> (length (md-stream-table st)) limit)
           (md-stream-flush-table st))))
      (t
       (md-stream-flush-table st)
       (handler-case (md-render-plain-line raw *md-stream-out*)
         (error () (format *md-stream-out* "~A~%" raw)))))))

(defun md-stream-feed (st text &optional (out *standard-output*))
  "喂入一段正文增量：已完整的行立即渲染，半行留在缓冲里等待后续增量。"
  (let ((*md-stream-out* out))
  (let* ((chunk (cond ((null text) "")
                      ((stringp text) text)
                      (t (princ-to-string text))))
         (buf (concatenate 'string (md-stream-pending st) chunk))
         (start 0))
    (loop
      (let ((nl (position #\Newline buf :start start)))
        (if nl
            (progn
              (md-stream-emit-line
               (string-right-trim '(#\Return) (md-clean-text (subseq buf start nl))) st)
              (setf start (1+ nl)))
            (return))))
    (let ((rest (subseq buf start)))
      ;; 超长无换行内容（如单行长 URL / JSON）：强制输出，避免屏幕长时间空白与缓冲无界增长
      ;; 代码块内的超长行同样强制输出：md-stream-emit-line 的 in-code 分支会
      ;; 保持围栏状态，不会破坏代码块边界，可避免 pending 无界增长与长时间空白
      ;; 表格行同样强制输出：md-stream-emit-line 会把表格行收进表格缓存，
      ;; 否则超长表格行会滞留在 pending 里无界增长且迟迟不显示
      (if (> (length rest)
             (let ((limit (if (and (integerp *md-stream-max-line-length*)
                      (plusp *md-stream-max-line-length*))
                 *md-stream-max-line-length*
                 4096)))
               (if (and (integerp limit) (plusp limit)) limit 4096)))
          (progn
            ;; 超长行若截断在表格行中间，直接按表格行入缓存会把一行拆成多行、
            ;; 破坏整表对齐；此时先冲出已缓存表格，再把该截断行按普通行渲染。
            (if (and (not (md-stream-in-code st))
                     (md-table-p (string-left-trim '(#\Space #\Tab) rest)))
                (let ((partial (md-clean-text (string-right-trim '(#\Return) rest))))
                  (md-stream-flush-table st)
                  (handler-case (md-render-plain-line partial *md-stream-out*)
                    (error () (format *md-stream-out* "~A~%" partial))))
                (md-stream-emit-line (md-clean-text (string-right-trim '(#\Return) rest)) st))
            (setf (md-stream-pending st) ""))
          (setf (md-stream-pending st) rest)))
    (finish-output *md-stream-out*))
  st))

(defun md-stream-finish (st &optional (out *standard-output*))
  "流结束：输出剩余半行、未输出的表格，并补齐未闭合的代码围栏。"
  (let ((*md-stream-out* out))
  (let ((rest (md-stream-pending st)))
    (when (plusp (length rest))
      (setf (md-stream-pending st) "")
      (md-stream-emit-line (string-right-trim '(#\Return) (md-clean-text rest)) st)))
  (md-stream-flush-table st)
  (when (md-stream-in-code st)
    (setf (md-stream-in-code st) nil)
    (format *md-stream-out* "~A~%" (md-gray "  └────────")))
  (finish-output *md-stream-out*)
  st))

;;; ── 渲染黄金快照基线与差异门禁（只读自测） ─────────────

(defun md-strip-ansi (text)
  "去掉 CSI/OSC 转义序列并返回纯文本；非字符串输入按空串处理，纯函数只读。"
  (let ((s (cond ((stringp text) text) ((null text) "") (t (princ-to-string text))))
        (out (make-string-output-stream))
        (n 0) (len 0))
    (setf len (length s))
    (loop while (< n len)
          do (let ((c (char s n)))
               (cond
                 ((and (char= c #\Esc) (< (1+ n) len) (char= (char s (1+ n)) #\[))
                  (let ((m (+ n 2)))
                    (loop while (and (< m len)
                                     (let ((code (char-code (char s m))))
                                       (or (and (>= code 48) (<= code 57))
                                           (find (char s m) ";:?<=>"))))
                          do (incf m))
                    (setf n (min len (1+ m)))))
                 ((char= c #\Esc) (setf n (min len (+ n 2))))
                 (t (write-char c out) (incf n)))))
    (get-output-stream-string out)))

(defun md-first-char-offset (lhs rhs)
  "返回两侧字符串首个不同字符的 1 基偏移；完全相同返回 0，一方为前缀时返回较短长度加一。"
  (let* ((a (or lhs "")) (b (or rhs ""))
         (n (min (length a) (length b))))
    (cond
      ((equal a b) 0)
      (t (dotimes (i n)
           (unless (char= (char a i) (char b i))
             (return (1+ i))))
         (1+ n)))))

(defun md-golden-normalize (text)
  "把渲染输出规范化为稳定快照：去掉行尾空白并把连续空行折叠为一行。"
  (let ((out '()) (blank nil))
    (dolist (line (uiop:split-string (or text "") :separator '(#\Newline)))
      (let ((trimmed (string-right-trim '(#\Space #\Tab #\Return) line)))
        (if (zerop (length trimmed))
            (unless blank (push "" out) (setf blank t))
            (progn (push trimmed out) (setf blank nil)))))
    (format nil "~{~A~^~%~}" (nreverse out))))

(defun md-golden-snapshot-stream (text)
  "用流式渲染路径生成规范化快照；只写字符串流，不碰标准输出与全局渲染变量。"
  (let ((st (md-stream-start)))
    (md-golden-normalize
     (with-output-to-string (out)
       (md-stream-feed st text out)
       (md-stream-finish st out)))))

(defun md-golden-diff (expected actual)
  "逐行比较两份快照，返回差异行数、首个差异行号（1 起）与两侧原文。"
  (let* ((la (uiop:split-string (or expected "") :separator '(#\Newline)))
         (lb (uiop:split-string (or actual "") :separator '(#\Newline)))
         (n (max (length la) (length lb)))
         (count 0) (first-line nil) (lhs nil) (rhs nil))
    (dotimes (i n)
      (let ((x (nth i la)) (y (nth i lb)))
        (unless (equal x y)
          (incf count)
          (unless first-line
            (setf first-line (1+ i) lhs x rhs y)))))
    (list :diff-count count :first-line first-line
          :expected lhs :actual rhs :same-p (zerop count))))

(defun md-diff-minimize (expected actual)
  "只读差异最小化器：裁掉两侧公共首尾行，返回覆盖全部差异的最小行窗口、两侧片段与稳定指纹。"
  (let* ((a (coerce (uiop:split-string (or expected "") :separator '(#\Newline)) 'vector))
         (b (coerce (uiop:split-string (or actual "") :separator '(#\Newline)) 'vector))
         (n (max (length a) (length b)))
         (lo 0)
         (hi (1- n)))
    (loop while (and (< lo hi)
                     (equal (if (< lo (length a)) (aref a lo) :missing)
                            (if (< lo (length b)) (aref b lo) :missing)))
          do (incf lo))
    (loop while (and (< lo hi)
                     (equal (if (< hi (length a)) (aref a hi) :missing)
                            (if (< hi (length b)) (aref b hi) :missing)))
          do (decf hi))
    (let* ((same (equal expected actual))
           (lhs (if (and (not same) (< lo (length a))) (aref a lo) ""))
           (rhs (if (and (not same) (< lo (length b))) (aref b lo) ""))
           (fingerprint (sxhash (format nil "min=~D|~D|~A|~A" lo hi lhs rhs))))
      (list :same-p same
            :start-line (if same nil (1+ lo))
            :end-line (if same nil (1+ hi))
            :line-count (if same 0 (1+ (- hi lo)))
            :expected lhs
            :actual rhs
            :fingerprint fingerprint))))

(defun md-diff-minimize-selftest ()
  "只读自测：混合样例最小化后仅保留触发差异的行，两次指纹一致且渲染变量不变。"
  (let* ((before (list *md-color-mode* *md-stream-max-line-length*))
         (expected (format nil "# 标题~%前文~%| a | b |~%|---|---|~%| 1 | 2 |~%**粗体**~%```lisp~%(defun f () 1)~%```~%结尾"))
         (actual (format nil "# 标题~%前文~%| a | b |~%|---|---|~%| 1 | 9 |~%**粗体**~%```lisp~%(defun f () 1)~%```~%结尾"))
         (r1 (md-diff-minimize expected actual))
         (r2 (md-diff-minimize expected actual))
         (after (list *md-color-mode* *md-stream-max-line-length*)))
    (list :all-pass-p (and (not (getf r1 :same-p))
                           (= 1 (getf r1 :line-count))
                           (= 5 (getf r1 :start-line))
                           (equal (getf r1 :expected) "| 1 | 2 |")
                           (equal (getf r1 :actual) "| 1 | 9 |"))
          :stable-p (= (getf r1 :fingerprint) (getf r2 :fingerprint))
          :vars-stable (equal before after)
          :receipt r1
          :fingerprint (getf r1 :fingerprint))))

(defun md-diff-ledger-entry (receipt &optional (turn 0))
  "把 md-diff-minimize 回执规约为只读台账条目：窗口、两侧原文与指纹。"
  (when (and (listp receipt) (getf receipt :fingerprint))
    (list :turn turn
          :fingerprint (getf receipt :fingerprint)
          :start-line (getf receipt :start-line)
          :end-line (getf receipt :end-line)
          :line-count (getf receipt :line-count)
          :expected (getf receipt :expected)
          :actual (getf receipt :actual))))

(defun md-diff-replay (entries fingerprint)
  "按指纹在只读台账中重放最小化：命中原样重算窗口并断言指纹不变，缺失返回 :stale。"
  (let ((entry (find fingerprint entries
                     :key (lambda (e) (and (listp e) (getf e :fingerprint)))
                     :test #'eql)))
    (if (null entry)
        (list :status :stale
              :fingerprint fingerprint
              :window-same nil
              :fingerprint-same nil
              :receipt nil
              :reason "台账中无该指纹条目")
        (let* ((replay (md-diff-minimize (getf entry :expected)
                                         (getf entry :actual)))
               (window-same (and (eql (getf entry :start-line) (getf replay :start-line))
                                 (eql (getf entry :end-line) (getf replay :end-line))
                                 (eql (getf entry :line-count) (getf replay :line-count))))
               (fingerprint-same (eql (getf entry :fingerprint) (getf replay :fingerprint))))
          (list :status (if (and window-same fingerprint-same) :ok :drift)
                :fingerprint (getf replay :fingerprint)
                :window-same window-same
                :fingerprint-same fingerprint-same
                :receipt replay
                :reason (cond ((and window-same fingerprint-same) nil)
                              ((not window-same) "最小窗口漂移")
                              (t "指纹漂移")))))))

(defun md-diff-replay-pick (receipts &optional (limit 3))
  "只读选轮信号：把 md-diff-replay 回执按 drift > stale > ok 排序，输出前 LIMIT 条候选、原因与稳定指纹，不改入参。"
  (let* ((rows (loop for r in (and (listp receipts) receipts)
                     when (and (listp r)
                               (member (getf r :status) '(:ok :drift :stale)))
                       collect (list :turn (getf r :turn)
                                     :status (getf r :status)
                                     :fingerprint (getf r :fingerprint)
                                     :reason (or (getf r :reason)
                                                 (unless (eq (getf r :status) :ok)
                                                   "状态缺失原因")))))
         (rank (lambda (s) (cond ((eq s :drift) 0)
                                 ((eq s :stale) 1)
                                 (t 2))))
         (sorted (stable-sort (copy-list rows)
                              (lambda (x y)
                                (< (funcall rank (getf x :status))
                                   (funcall rank (getf y :status))))))
         (candidates (remove-if (lambda (r) (eq (getf r :status) :ok)) sorted))
         (picked (if (and (integerp limit) (plusp limit))
                     (subseq sorted 0 (min limit (length sorted)))
                     sorted))
         (fingerprint (sxhash
                       (format nil "pick=~{~A~^|~}"
                               (mapcar (lambda (r)
                                         (format nil "~A/~A/~A"
                                                 (getf r :turn)
                                                 (getf r :status)
                                                 (getf r :fingerprint)))
                                       sorted)))))
    (list :picked picked
          :candidates candidates
          :drift-count (count :drift sorted :key (lambda (r) (getf r :status)))
          :stale-count (count :stale sorted :key (lambda (r) (getf r :status)))
          :ok-count (count :ok sorted :key (lambda (r) (getf r :status)))
          :fingerprint fingerprint)))

(defun md-diff-replay-selftest ()
  "只读自测：两条回执入台账后按指纹重放一致，缺失指纹返回 :stale 且两次指纹稳定。"
  (let* ((e1 (md-diff-minimize (format nil "a~%b~%c") (format nil "a~%B~%c")))
         (e2 (md-diff-minimize (format nil "x~%y") (format nil "x~%z")))
         (entries (list (md-diff-ledger-entry e1 1)
                        (md-diff-ledger-entry e2 2)))
         (r1 (md-diff-replay entries (getf e1 :fingerprint)))
         (r2 (md-diff-replay entries (getf e1 :fingerprint)))
         (miss (md-diff-replay entries -1))
         (fold (lambda (r m)
                 (format nil "~A|~A|~A|~A"
                         (getf r :status) (getf r :window-same)
                         (getf r :fingerprint-same) (getf m :status))))
         (pick-input (list (append (list :turn 1) r1)
                           (append (list :turn 2 :status :drift
                                         :reason "最小窗口漂移") r1)
                           (append (list :turn 3) miss)))
         (pick (md-diff-replay-pick pick-input))
         (pick2 (md-diff-replay-pick pick-input))
         (fp1 (md-chunk-fuzz-fingerprint (list (funcall fold r1 miss))))
         (fp2 (md-chunk-fuzz-fingerprint (list (funcall fold r2 miss)))))
    (list :ledger-count (length entries)
          :replay-status (getf r1 :status)
          :missing-status (getf miss :status)
          :all-pass-p (and (= 2 (length entries))
                           (eq :ok (getf r1 :status))
                           (eq :ok (getf r2 :status))
                           (eq :stale (getf miss :status)))
          :stable-p (equal fp1 fp2)
          :pick-pass-p (and (= 1 (getf pick :drift-count))
                            (= 1 (getf pick :stale-count))
                            (eq :drift (getf (first (getf pick :candidates)) :status))
                            (eq :stale (getf (second (getf pick :candidates)) :status))
                            (every (lambda (r) (getf r :reason)) (getf pick :candidates))
                            (eql (getf pick :fingerprint) (getf pick2 :fingerprint)))
          :pick pick
          :fingerprint fp1)))

(defun md-golden-selftest ()
  "只读黄金基线自测：连续两次快照应零差异且指纹一致，并验证一处人为改动只报 1 行差异。"
  (let* ((text (format nil "| a | b |~%|---|---|~%| 1 | 2 |~%"))
         (s1 (md-golden-snapshot-stream text))
         (s2 (md-golden-snapshot-stream text))
         (same (md-golden-diff s1 s2))
         (changed (md-golden-diff s1 (concatenate 'string s1 "  ")))
         (all-pass-p (and (equal s1 s2)
                          (zerop (getf same :diff-count))
                          (= 1 (getf changed :diff-count))))
         (fingerprint (sxhash (format nil "golden=~A|~A|~A"
                                      all-pass-p (getf same :diff-count) s1))))
    (list :all-pass-p all-pass-p
          :stable-p (equal s1 s2)
          :baseline-diff (getf same :diff-count)
          :mutation-diff (getf changed :diff-count)
          :mutation-first-line (getf changed :first-line)
          :fingerprint fingerprint)))

(defun md-chunk-fuzz-fingerprint (rows)
  "对流式分块等价性回执做确定性折叠哈希，供连续两次一致性比对。"
  (let ((h 2166136261))
    (dolist (row rows)
      (loop for c across row
            do (setf h (mod (+ (* h 16777619) (char-code c)) 4294967296))))
    h))

(defun md-stream-chunked-render (text cuts)
  "按升序切分点把 TEXT 分块喂入流式渲染并返回规范化文本；只写字符串流，不改全局渲染变量。"
  (let ((st (md-stream-start))
        (start 0)
        (n (length text)))
    (with-output-to-string (out)
      (dolist (cut (append cuts (list n)))
        (let ((end (min (max cut start) n)))
          (when (> end start)
            (md-stream-feed st (subseq text start end) out))
          (setf start end)))
      (md-stream-finish st out))))

(defun md-stream-chunk-fuzz-selftest ()
  "流式分块等价性只读自测：对固定样例按多组切分点喂入，规范化后与单块喂入逐行比对，输出首个差异块、切分点数与稳定指纹；不改全局渲染变量。"
  (let* ((text (format nil "# 标题~%~%- 项目一~%- 项目二~%~%> 引用行~%~%| a | b |~%|---|---|~%| 1 | 2 |~%~%```lisp~%(defun f (x)~%  (* x 2))~%```~%~%结尾段落~%"))
         (cases (list nil
                      (list 1 5 12 30)
                      (list 3 4 8 20 21 50)
                      (loop for i from 7 below (length text) by 7 collect i))))
    (flet ((run-all ()
             (let ((baseline (md-golden-normalize (md-stream-chunked-render text nil))))
               (mapcar (lambda (cuts)
                         (let* ((valid (remove-if-not (lambda (c) (and (plusp c) (< c (length text)))) cuts))
                                (actual (md-golden-normalize (md-stream-chunked-render text valid))))
                           (list :cuts (length valid)
                                 :diff (md-golden-diff baseline actual))))
                       cases)))
           (receipt (r)
             (format nil "cuts=~D:diff=~D:first=~A"
                     (getf r :cuts)
                     (getf (getf r :diff) :diff-count)
                     (or (getf (getf r :diff) :first-line) "-"))))
      (let* ((r1 (run-all))
             (r2 (run-all))
             (receipts (mapcar #'receipt r1))
             (fp1 (md-chunk-fuzz-fingerprint receipts))
             (fp2 (md-chunk-fuzz-fingerprint (mapcar #'receipt r2)))
             (bad (find-if-not (lambda (r) (zerop (getf (getf r :diff) :diff-count))) r1))
             (before (list *md-stream-max-line-length* *md-color-mode* *md-stream-max-table-rows* *md-stream-out*)))
        (list :all-pass-p (null bad)
              :first-bad (and bad (list :cuts (getf bad :cuts)
                                        :first-line (getf (getf bad :diff) :first-line)))
              :stable-p (= fp1 fp2)
              :vars-stable (equal before (list *md-stream-max-line-length* *md-color-mode* *md-stream-max-table-rows* *md-stream-out*))
              :fingerprint fp1
              :receipts receipts)))))

(defun md-diff-attribution (lhs rhs)
  "按首个差异行两侧原文归因：围栏装饰 / 表格边框 / 行内样式；两侧一致返回 :none。"
  (flet ((has (needles s)
           (and (stringp s) (some (lambda (n) (search n s)) needles))))
    (cond
      ((equal lhs rhs) :none)
      ((or (has '("```" "┌── " "└────────") lhs)
           (has '("```" "┌── " "└────────") rhs))
       :fence)
      ((or (has '("│" "┬" "┼" "┴" "┐" "┘") lhs)
           (has '("│" "┬" "┼" "┴" "┐" "┘") rhs))
       :table-border)
      ((or (has '("**" "__" "`" "~~") lhs)
           (has '("**" "__" "`" "~~") rhs)
           (and (stringp lhs) (find (code-char 27) lhs))
           (and (stringp rhs) (find (code-char 27) rhs)))
       :inline)
      (t :other))))

(defun md-once-stream-diff (text)
  "一次性渲染与单块流式渲染的对拍：先去 ANSI、折叠空行，返回差异行数、行号、字符偏移、两侧原文与四类归因。"
  (let* ((once (md-golden-normalize
                (md-strip-ansi (or (markdown-to-ansi text) ""))))
         (stream (md-golden-normalize
                  (md-strip-ansi (md-stream-chunked-render (or text "") nil))))
         (diff (md-golden-diff once stream))
         (n (getf diff :diff-count))
         (lhs (getf diff :expected))
         (rhs (getf diff :actual)))
    (list :diff-count n
          :first-line (getf diff :first-line)
          :char-offset (if (zerop n) 0 (md-first-char-offset lhs rhs))
          :expected lhs
          :actual rhs
          :minimal (if (zerop n) nil (md-diff-minimize once stream))
          :attribution (if (zerop n) :none (md-diff-attribution lhs rhs)))))

(defun md-once-stream-selftest ()
  "只读自测：四类归因样例全部命中、真实样例一次性与单块流式零差异、连续两次指纹一致。"
  (flet ((run-once ()
           (let* ((samples (list (list "围栏装饰" "  ┌── lisp" "  ┌── python")
                                 (list "表格边框" "│ a │ b │" "│ a │ c │")
                                 (list "行内样式" "普通 **粗体** 文本" "普通 粗体 文本")
                                 (list "其他差异" "终止段落" "收尾段落")
                                 (list "无差异" "纯文本" "纯文本")))
                  (observed (loop for (name lhs rhs) in samples
                                  collect (list name (md-diff-attribution lhs rhs))))
                  (text (format nil "# 标题~%~%- 项目一~%- 项目二~%~%> 引用行~%~%| a | b |~%|---|---|~%| 1 | 2 |~%~%```lisp~%(defun f (x)~%  (* x 2))~%```~%~%结尾段落~%"))
                  (cmp (md-once-stream-diff text)))
             (list :observed observed
                   :diff-count (getf cmp :diff-count)
                   :attribution (getf cmp :attribution)
                   :receipts (loop for (name kind) in observed
                                   collect (format nil "~A=~A" name kind))))))
    (let* ((r1 (run-once))
           (r2 (run-once))
           (fp1 (md-chunk-fuzz-fingerprint (getf r1 :receipts)))
           (fp2 (md-chunk-fuzz-fingerprint (getf r2 :receipts)))
           (expected (list :fence :table-border :inline :other :none))
           (offset-probe (md-first-char-offset "abc" "abd"))
           (hits (loop for row in (getf r1 :observed)
                       for want in expected
                       count (eq (second row) want))))
      (list :attribution-hits hits
            :expected-hits 5
            :char-offset-probe offset-probe
            :diff-count (getf r1 :diff-count)
            :all-pass-p (and (= hits 5) (= offset-probe 3)
                             (zerop (getf r1 :diff-count)))
            :stable-p (= fp1 fp2)
            :fingerprint fp1
            :receipts (getf r1 :receipts)))))

