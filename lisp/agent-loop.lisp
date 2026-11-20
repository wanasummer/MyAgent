;;;; lisp/agent-loop.lisp
;;;; 核心 Agent 循环 (ReAct Loop) — Common Lisp 原生热迭代与 Prompt Cache 优化版

(in-package :cl-user)

(defparameter *max-turns* nil
  "单次对话最大 ReAct 推理轮数；nil 表示不设上限（默认）。设为整数则在该轮数后停止。")

(defparameter *max-empty-answer-retries* 1
  "模型返回「无文本内容」时，自动请求其补充回答的最大次数（只重试 1 次，节省轮数）。")

(defparameter *auto-reload-before-turn* nil
  "是否在每轮推理前自动扫描并热重载磁盘上被修改的 .lisp 文件。默认 nil：避免任务进行中因外部改动/自动回滚而被打断。需要时设 t，或用 reload_lisp 手动重载。")

(defparameter *system-prompt*
  "你是一个基于原生 Common Lisp (SBCL) 构建的本地文件管理与自我演化 Agent。
你可以使用提供的工具来操控本机文件系统，并利用 Lisp 的动态热重载与求值能力在对话中直接迭代自身的核心功能。

## Lisp 实时自我迭代机制（免重启）

你的全部核心代码运行在单个常驻 SBCL 进程镜像中，源码位于项目的 `lisp/` 目录下：
- `lisp/reload-engine.lisp` — 安全热重载引擎（快照 / 自动回滚 / 错误回传）
- `lisp/json.lisp`       — 纯 Common Lisp JSON 解析与序列化器
- `lisp/config.lisp`     — `.env` 与多提供商 LLM 配置解析
- `lisp/file-utils.lisp` — 文件与目录读写底层实现
- `lisp/llm-client.lisp` — Anthropic / OpenAI / ThirdParty 多提供商客户端
- `lisp/tools.lisp`      — 动态工具注册表 (`*tool-registry*`) 与工具实现
- `lisp/agent-loop.lisp` — 核心 ReAct Agent 循环 (`run-agent`)
- `lisp/cli.lisp`        — 控制台交互式 CLI REPL

当用户要求你新增功能、修改核心逻辑或新增工具时：
1. **持久化修改并自动热重载**：使用 `write_file` 修改 `lisp/*.lisp` 中的代码。`write_file` 写入 `.lisp` 文件后会自动调用 `(hot-reload-lisp-file ...)` 将新定义即时编译加载进当前内存镜像！
2. **内存即时求值 (`eval_lisp`)**：你也可以直接调用 `eval_lisp` 工具执行 `(defun ...)` 或 `(register-tool ...)`。新注册或修改的工具在**下一轮推理 (Turn) 中即可立即调用**，完全无需退出或执行 `npm run dev` / 构建脚本！
3. **失败自动回滚（重要）**：热重载失败**不会中断任务**。系统会自动把磁盘文件与内存定义回滚到「上一个可用版本」，并把编译错误返回给你（在 write_file 的返回值或 <system-reminder> 里）。看到「热重载失败」时，务必阅读错误、修复代码后重新写入；在重载成功前，不要假设改动已生效。

## 你的工作模式：ReAct (Reasoning + Acting)

1. **思考 (Thought)**：分析用户意图，判断是否需要查看目录/文件或执行 Lisp 热更新。
2. **行动 (Action)**：调用合适的工具（文件工具、`eval_lisp`、`reload_lisp`）。
3. **观察 (Observation)**：分析工具返回结果。
4. **回答 (Answer)**：信息足够或操作完成后，用中文给出清晰完整的最终答案（结论先行，不要使用 emoji）。

## 行为准则

- **先看后动**：操作文件前先用 `list_directory` 或 `read_file` 了解情况。
- **路径使用**：支持绝对路径、相对路径和 `~`（自动展开为用户主目录）。
- **安全第一**：执行 `delete_path` 前务必确认用户意图。
- **中文交流**：始终用清晰简洁的中文与用户沟通。
- **禁止 emoji**：回答、日志与生成的文件内容中一律不要使用 emoji 或装饰性符号；需要强调时改用 Markdown 加粗、列表，或纯文本标签 [OK] / [WARN] / [ERR]。
- **结论先行**：开头用一句中文结论概括结果（如「已完成：…」），再展开细节。
- **禁止空回答**：每轮结束若不再调用工具，必须输出非空的最终文本答案。"
  "静态系统提示词（保持前缀一致以命中 Anthropic Prompt Cache）。")

;;; ── 动态环境上下文 (<system-reminder>) ───────────────

(defun safe-env-call (fn-name thunk &optional (fallback "(未知)"))
  "安全调用环境相关辅助函数：函数未定义或抛错时返回 fallback，保证上下文组装不中断。
   使用 handler-case 捕获 serious-condition（含非 error 的严重条件），避免个别实现异常打断整轮上下文组装。"
  (if (fboundp fn-name)
      (handler-case
          (let ((value (funcall thunk)))
            (or value fallback))
        (serious-condition () fallback))
      fallback))

(defun build-environment-context ()
  "构建动态环境上下文，注入到用户消息中以保护 System Prompt 缓存。
各辅助函数均做存在性与异常降级，任一依赖缺失时退化为占位文本而不是抛错。"
  (let* ((home-dir (safe-env-call 'get-user-home-dir (lambda () (get-user-home-dir)) "~"))
         (desktop-dir (format nil "~A/Desktop" home-dir))
         (project-dir (safe-env-call 'resolve-path (lambda () (resolve-path "."))))
         (today (safe-env-call 'current-date-string (lambda () (current-date-string))))
         (tool-names (if (and (boundp '*tool-names-order*)
                              (listp (symbol-value '*tool-names-order*)))
                         (symbol-value '*tool-names-order*)
                         nil)))
    (format nil "<system-reminder>~%## 当前环境~%- 今天的日期：~A~%- 运行时：SBCL ~A (Common Lisp)~%- 你的工作目录（项目目录）：`~A`~%- 核心 Lisp 源码目录：`~A/lisp`~%- 用户主目录：`~A`~%- 用户桌面：`~A`~%- 已注册工具列表：~{~A~^, ~}~%</system-reminder>"
            today
            (lisp-implementation-version)
            project-dir
            project-dir
            home-dir
            desktop-dir
            tool-names)))

;;; ── 项目纲领 (Agents.md) 动态注入 ─────────────────────

(defparameter *agents-md-filename* "Agents.md"
  "项目纲领的规范文件名；仅作为扫描失败时的兜底，实际匹配一律忽略大小写。")

(defparameter *agents-md-name-ranks*
  '(("agents.md" . 0)
    ("agent.md" . 1)
    ("agents.markdown" . 2)
    ("agent.markdown" . 3))
  "可识别的纲领文件名（统一小写）与优先级：Agents.md 最高，其次单数 Agent.md。")

(defparameter *agents-md-max-chars* 20000
  "注入 Agents.md 的最大字符数，超出部分截断，避免挤占上下文预算。")

(defvar *agents-md-cache* nil
  "Agents.md 缓存：(:path 路径 :mtime 写入时间 :content 文本)。按 mtime 失效，改文件后下一轮自动生效。")

(defun agents-md-rank (name)
  "把文件名映射为优先级数字（越小越优先）；不是纲领文件返回 nil。
   比较时统一转小写，因此 AGENTS.MD / agents.md / Agents.Md 等价。"
  (let* ((base (string-downcase (or (file-namestring name) "")))
         (hit (assoc base *agents-md-name-ranks* :test #'string=)))
    (and hit (cdr hit))))

(defun agents-md-path ()
  "返回项目根目录下项目纲领的路径；文件名匹配忽略大小写，解析失败时返回 nil。

   同时识别 Agents.md / AGENT.md / *.markdown 等写法（AGENTS.MD、agents.md 同样命中），
   多个候选同时存在时按 *agents-md-name-ranks* 的优先级取最优，同级按文件名稳定排序。
   目录扫描不可用时退回规范文件名的直接解析。"
  (or (ignore-errors
        (let* ((root (and (fboundp 'project-root) (funcall 'project-root)))
               (dir (and root
                         (uiop:ensure-directory-pathname
                          (if (fboundp 'native-file-pathname)
                              (funcall 'native-file-pathname root)
                              root))))
               (files (and dir (uiop:directory-files dir)))
               (cands (remove-if-not
                       (lambda (p) (agents-md-rank (file-namestring p)))
                       files)))
          (when cands
            (let* ((sorted (sort (copy-list cands)
                                 (lambda (a b)
                                   (let ((ra (agents-md-rank (file-namestring a)))
                                         (rb (agents-md-rank (file-namestring b))))
                                     (if (= ra rb)
                                         (string< (string-downcase (file-namestring a))
                                                  (string-downcase (file-namestring b)))
                                         (< ra rb))))))
                   (best (first sorted)))
              (namestring best)))))
      (ignore-errors (resolve-path *agents-md-filename*))))

(defun load-agents-md (&optional force)
  "读取并缓存项目纲领 Agents.md 正文；文件不存在、读取失败或内容为空时返回 nil。
以 file-write-date 作为缓存键，因此编辑保存后下一轮请求即生效，无需重启或热重载。"
  (let ((path (agents-md-path)))
    (when (and path (probe-file path))
      (let ((mtime (ignore-errors (file-write-date path)))
            (cached *agents-md-cache*))
        (unless (and (not force)
                     ;; 上次读取失败会缓存 nil 内容；不在此强制重读，同一 mtime 下 Agents.md 将永久失效。
                     cached
                     (stringp (getf cached :content))
                     (equal (getf cached :path) path)
                     (eql (getf cached :mtime) mtime))
          (setf *agents-md-cache*
                (list :path path
                      :mtime mtime
                      :content (handler-case
                                   (uiop:read-file-string path :external-format :utf-8)
                                 (error () nil)))))
        (let ((text (getf *agents-md-cache* :content)))
          (when (stringp text)
            (setf text (string-trim '(#\Space #\Tab #\Newline #\Return) text))
            (cond
              ((zerop (length text)) nil)
              ((> (length text) *agents-md-max-chars*)
               (format nil "~A~%~%;; [Agents.md 超出 ~D 字符上限，已截断]"
                       (subseq text 0 *agents-md-max-chars*)
                       *agents-md-max-chars*))
              (t text))))))))

(defun build-system-prompt (&optional force-agents-reload)
  "构造本轮 System Prompt：静态前缀 *system-prompt* 原样保留以命中 prompt cache，
项目纲领 Agents.md 追加在末尾。纲领缺失时退化为原始 *system-prompt*。"
  (let ((agents (load-agents-md force-agents-reload)))
    (if agents
        (format nil "~A~%~%## 项目纲领（每轮自动注入）~%~%~A"
                *system-prompt* agents)
        *system-prompt*)))

;;; ── 消息 content 归一化与空回答诊断 ─────────────────

(defun block-type (block)
  "安全获取消息块的 type 字段。非 hash-table 或缺失时返回 nil。"
  (when (hash-table-p block)
    (let ((ty (jget block "type")))
      (if (stringp ty) ty nil))))

(defun content-as-blocks (content)
  "把 assistant 的 content 规范化为 block 列表。
兼容 nil / 字符串 / vector / 列表 / 单个 block 对象 五种形态，避免因端点返回 string 或裸 block 导致「回答 0 字符」。"
  (cond
    ((null content) nil)
    ((stringp content)
     (if (> (length content) 0)
         (list (jobj "type" "text" "text" content))
         nil))
    ((vectorp content) (content-as-blocks (coerce content 'list)))
    ((hash-table-p content) (list content))
    ((listp content)
     (mapcar (lambda (c)
               (if (stringp c)
                   (jobj "type" "text" "text" c)
                   c))
             content))
    (t nil)))

(defun collect-answer-text (content)
  "拼接所有 text 块（忽略 thinking / tool_use 等其它块），返回去除首尾空白的文本。"
  (let ((parts nil))
    (dolist (b (content-as-blocks content))
      (when (and (hash-table-p b)
                 (equal (block-type b) "text")
                 (stringp (jget b "text")))
        (push (jget b "text") parts)))
    (string-trim '(#\Space #\Tab #\Newline #\Return)
                 (format nil "~{~A~^~%~}" (nreverse parts)))))

(defun describe-content-blocks (content)
  "生成 content block 类型摘要，用于诊断「空回答」。"
  (let ((types (mapcar (lambda (b)
                         (let ((ty (or (block-type b) "unknown")))
                           (if (and (equal ty "text")
                                    (stringp (jget b "text")))
                               (format nil "text(~D字)" (length (jget b "text")))
                               ty)))
                       (content-as-blocks content))))
    (if types
        (format nil "~{~A~^,~}" types)
        "空")))

(defun make-continue-nudge (stop-reason)
  "构造一条「请补充文本回答」的用户消息，用于空回答时自动追问。"
  (let ((text (if (and (stringp stop-reason)
                       (member stop-reason '("max_tokens" "length") :test #'string=))
                  "你上一条回复因为输出长度上限被截断，并且没有产生任何文本内容。请直接输出最终的中文文本答案（除非确实必须，否则不要再调用工具）。"
                  "你上一条回复没有任何文本内容（既没有文本，也没有有效的工具调用）。请直接用中文文本回答用户的问题或说明当前进展，禁止返回空回复。")))
    (jobj "role" "user"
          "content" (list (jobj "type" "text" "text" text)))))

;;; ── 热重载错误的记录与注入 ───────────────────────────

(defun safe-check-and-hot-reload ()
  "永不抛错的热重载检查（热重载引擎缺失或异常时也不影响 Agent 任务）。"
  (when (fboundp 'check-and-hot-reload-modified-files)
    (handler-case (funcall 'check-and-hot-reload-modified-files)
      (serious-condition (e)
        (format *error-output* "  [!] 热重载检查异常（已忽略）: ~A~%" e))))
  nil)

(defun reload-error-note ()
  "取出待注入的热重载错误并组装为系统提示；无错误返回 nil。"
  (when (fboundp 'drain-lisp-reload-errors)
    (let* ((raw (ignore-errors (funcall 'drain-lisp-reload-errors)))
           ;; 返回形态兜底：正常为列表；字符串/向量/标量统一包成单条，
           ;; 点对列表用 length 探针识别后再单条包装，避免 ~{~} 类型错误中断整轮。
           (errs (cond ((and (listp raw) (ignore-errors (length raw))) raw)
                       ((null raw) nil)
                       (t (list raw)))))
      (when errs
        (format nil "<system-reminder>~%## Lisp 热重载失败（已自动回滚，任务继续）~%~{~A~%~}~%以上文件已被自动回滚到「上一个可用版本」，工具与核心函数仍在正常工作。请阅读错误、修复源码，然后用 write_file 重新写入。~%</system-reminder>"
                errs)))))

(defun tool-result-block-p (block)
  (and (hash-table-p block) (equal (block-type block) "tool_result")))

(defun inject-note-into-message-flow (messages note)
  "把 note 注入消息流，尽量不破坏 tool_use / tool_result 配对结构。
优先追加到最后一条 tool_result 的 content 里；否则追加为最后一条 user 消息的文本块，
或新增一条 user 消息。返回新的消息列表（不修改原消息对象）。"
  (if (null messages)
      (list (jobj "role" "user" "content" (list (jobj "type" "text" "text" note))))
      (let* ((last (car (last messages)))
             (role (and (hash-table-p last) (jget last "role")))
             (content (and (hash-table-p last) (jget last "content")))
             (tr-blocks (and (listp content)
                             (remove-if-not #'tool-result-block-p content)))
             (new-last
               (cond
                 (tr-blocks
                  (let* ((target (car (last tr-blocks)))
                         (old (jget target "content"))
                         (old-text (if (stringp old)
                                       old
                                       (or (ignore-errors (json-encode old)) "")))
                         (merged (format nil "~A~%~%~A" old-text note))
                         (replaced (jobj "type" "tool_result"
                                         "tool_use_id" (jget target "tool_use_id")
                                         "content" merged)))
                    (when (jget target "is_error")
                      (setf (jget replaced "is_error") (jget target "is_error")))
                    (jobj "role" role
                          "content" (mapcar (lambda (b)
                                              (if (eq b target) replaced b))
                                            content))))
                 ((equal role "user")
                  (jobj "role" role
                        "content" (append (if (listp content)
                                              content
                                              (list (jobj "type" "text"
                                                          "text" (if (stringp content)
                                                                     content
                                                                     (format nil "~A" content)))))
                                          (list (jobj "type" "text" "text" note)))))
                 (t
                  (jobj "role" "user"
                        "content" (list (jobj "type" "text" "text" note)))))))
        (append (butlast messages) (list new-last)))))

;;; ── 修复孤立的 tool_use 配对 ─────────────────────────

(defun extract-tool-use-ids (msg)
  "提取 assistant 消息中的所有 tool_use ID；content 为 vector 或字符串时同样按块归一化。"
  (let ((ids nil)
        (content (and (hash-table-p msg) (jget msg "content"))))
    (dolist (b (content-as-blocks content))
      (when (and (hash-table-p b)
                 (equal (block-type b) "tool_use")
                 (jget b "id"))
        (push (jget b "id") ids)))
    (nreverse ids)))

(defun extract-tool-result-ids (msg)
  "提取 user 消息中的所有 tool_result ID 集合；content 为 vector 或字符串时同样按块归一化。"
  (let ((ht (make-hash-table :test 'equal))
        (content (and (hash-table-p msg) (jget msg "content"))))
    (dolist (b (content-as-blocks content))
      (when (and (hash-table-p b)
                 (equal (block-type b) "tool_result")
                 (jget b "tool_use_id"))
        (setf (gethash (jget b "tool_use_id") ht) t)))
    ht))

(defun tool-results-first (blocks)
  "把 tool_result 块稳定地前置，其余块保持原有相对顺序（纯函数）。
   Anthropic 要求 tool_result 必须位于 user 消息 content 的最前面，
   恢复会话时若把合成的 tool_result 追加在文本块之后会被直接拒绝。"
  (let* ((bs (or blocks nil))
         (results (remove-if-not #'tool-result-block-p bs))
         (others (remove-if #'tool-result-block-p bs)))
    (if (null results)
        bs
        (append results others))))

(defun fix-missing-tool-results (messages)
  "扫描并修复缺失配对的 tool_result，返回修复后的新消息列表。"
  (let ((out nil)
        (rest messages))
    (loop while rest
          for msg = (pop rest)
          for next-msg = (first rest)
          do (push msg out)
             (when (and (hash-table-p msg)
                        (equal (jget msg "role") "assistant"))
               (let ((use-ids (extract-tool-use-ids msg)))
                 (when use-ids
                   (let* ((has-next-user (and (hash-table-p next-msg)
                                              (equal (jget next-msg "role") "user")))
                          (res-ids (if has-next-user (extract-tool-result-ids next-msg) (make-hash-table :test 'equal)))
                          (missing (remove-if (lambda (id) (gethash id res-ids)) use-ids)))
                     (when missing
                       (let ((synthetic (mapcar (lambda (id)
                                                  (jobj "type" "tool_result"
                                                        "tool_use_id" id
                                                        "is_error" t "content" "[警告] 此工具调用未完成（会话中断/恢复）。请忽略并继续。"))
                                                missing)))
                         (log-line "~A 修复了 ~D 个缺失的 tool_result~%" (ui-tag-warn "警告") (length missing))
                         (if (and has-next-user (hash-table-p next-msg))
                             (progn
                               (push (jobj "role" "user"
                                           "content" (tool-results-first
                                                      (append synthetic
                                                              (content-as-blocks
                                                               (jget next-msg "content")))))
                                     out)
                               (pop rest))
                             (push (jobj "role" "user" "content" synthetic) out)))))))))
    (nreverse out)))

;;; ── 控制台日志（CMD 友好：不使用 emoji） ─────────────

(defparameter *log-rule-width* 40
  "分隔线宽度。")

(defun log-line (fmt &rest args)
  "输出一行日志并立即刷新。"
  (apply #'format t fmt args)
  (finish-output))

(defun log-rule ()
  (make-string *log-rule-width* :initial-element #\─))

(defun kfmt-tok (n)
  "把 token 数压缩成 950 / 2.9K / 128K 形式；ctx-kfmt 未加载时回退整数显示。"
  (let ((v (or n 0)))
    (cond
      ((fboundp 'ctx-kfmt) (funcall 'ctx-kfmt v))
      ((integerp v) (format nil "~D" v))
      (t (format nil "~A" v)))))

(defun log-clip (s maxlen)
  "截断过长文本，避免刷屏；s 非字符串时先转成字符串（nil 视为空串），maxlen 非正整数时视为不截断。"
  (let* ((s (if (stringp s) s (if (null s) "" (princ-to-string s))))
         (limit (and (integerp maxlen) (plusp maxlen) maxlen)))
    (if (and limit (> (length s) limit))
        (concatenate 'string (subseq s 0 maxlen) "…")
        s)))

(defparameter *tool-args-line-max-chars* 160
  "工具参数摘要行的最大字符数；参数很多时整行截断，避免单条日志刷屏（单值仍按 38 字符裁剪）。")

(defun stable-arg-fingerprint (text)
  "对完整参数文本计算进程内稳定短指纹，用于区分前缀相同但尾部不同的长参数。"
  (let ((whole (if (stringp text) text (princ-to-string (or text "")))))
    (format nil "~8,'0X" (logand (sxhash whole) #xFFFFFFFF))))

(defun clip-args-line-with-fingerprint (line maxlen)
  "整行超长时截断并追加稳定指纹，保证不同参数的日志行与去重签名仍可区分。"
  (let ((text (or line "")))
    (if (and (integerp maxlen) (plusp maxlen) (> (length text) maxlen))
        (format nil "~A#~A" (log-clip text maxlen) (stable-arg-fingerprint text))
        text)))

(defun format-tool-args-line (args-ht)
  "把工具参数整理成 `键=值  键=值` 的单行摘要；截断处追加指纹以免不同参数撞名。"
  (if (not (hash-table-p args-ht))
      ""
      (let ((pairs '()))
        (maphash (lambda (k v)
                   (push (format nil "~A=~A" k
                                 (cond
                                   ((stringp v)
                                    (let ((flat (substitute #\Space '(#\Newline #\Return #\Tab) v)))
                                      (if (> (length flat) 38)
                                          (format nil "~A#~A" (log-clip flat 38)
                                                  (stable-arg-fingerprint flat))
                                          flat)))
                                   ((eq v t) "true")
                                   ((eq v :false) "false")
                                   (t (princ-to-string v))))
                         pairs))
                 args-ht)
        ;; maphash 遍历顺序不确定：排序后同一组参数恒定输出同一行文本，
        ;; 重复调用签名比较与日志逐行 diff 才可复现。
        (clip-args-line-with-fingerprint
         (format nil "~{~A~^  ~}" (sort (nreverse pairs) #'string<))
         *tool-args-line-max-chars*))))

(defparameter *agent-turn-stats* nil
  "是否每轮打印「模型耗时 + 消息条数」。
   默认关闭：逐轮数字属于排查信息，改为任务结束时汇总一次，减少刷屏。
   需要观察单轮耗时或上下文增长时，用 eval_lisp 把它设为 t。")

(defparameter *tool-result-max-chars* 6000
  "单条工具结果进入上下文的最大字符数，超出则截断，避免历史膨胀拖慢每一轮。")

(defun clip-tool-result (s &optional tool-name)
  "工具结果写入上下文时定型：小结果原样保留，大结果 head + omit + tail。
   在写入历史时就裁剪（而非每次请求时改写），保证历史追加式、前缀稳定。
   elide-tool-result 未加载时按 *tool-result-max-chars* 退化为硬截断，避免历史无界膨胀。"
  (cond
    ((and (fboundp 'elide-tool-result)
          (handler-case (funcall 'elide-tool-result s tool-name)
            (serious-condition (e)
              (format *error-output* "  [!] elide-tool-result 异常（已降级为硬截断）: ~A~%" e)
              nil))))
    ((and (stringp s)
          (boundp '*tool-result-max-chars*)
          (integerp (symbol-value '*tool-result-max-chars*))
          (plusp (symbol-value '*tool-result-max-chars*))
          (> (length s) (symbol-value '*tool-result-max-chars*)))
     (format nil "~A~%[结果过长，已截断：原始 ~D 字符，仅保留前 ~D 字符；elide-tool-result 未加载，使用硬截断兜底]"
             (subseq s 0 *tool-result-max-chars*)
             (length s)
             *tool-result-max-chars*))
    (t s)))

(defun tool-timeout-seconds (tool-name)
  "取工具执行的超时秒数：eval_lisp 走 *eval-lisp-timeout-seconds*，其余走
*default-tool-timeout-seconds*。全局变量缺失或被设为非正数/非数值时回退 15 / 30 秒，
避免把 nil 之类的非法值传进取消轮询与 Watchdog，导致类型错误中断工具执行。"
  (let* ((dedicated (and (stringp tool-name) (string= tool-name "eval_lisp")))
         (var (if dedicated '*eval-lisp-timeout-seconds* '*default-tool-timeout-seconds*))
         (fallback (if dedicated 15 30))
         (value (and (boundp var) (symbol-value var))))
    (if (and (realp value) (> value 0))
        value
        fallback)))

;;; ── 工具执行 ─────────────────────────────────────────

(defvar *synthetic-tool-id-seq* 0
  "为缺失 id 的工具调用生成唯一后缀；同一秒内多次兜底也不会产生重复 tool_use_id。")

(defun execute-tool-use-block (tool-use &optional turn)
  "执行单个 tool_use 块，返回对应的 tool_result 块；同时打印简洁的执行日志。
支持执行期间按 ESC 实时中断，以及超时自动熔断（Watchdog），防止死循环卡死主线程。"
  (let* ((raw-id (jget tool-use "id"))
         (t-id (if (and (stringp raw-id) (plusp (length raw-id)))
                   raw-id
                   (format nil "toolu_~D_~D" (get-universal-time)
                           (incf *synthetic-tool-id-seq*))))
         (t-name (let ((nm (jget tool-use "name")))
                   (if (and (stringp nm) (> (length nm) 0)) nm "(unknown)")))
         (t-input (let ((in (jget tool-use "input")))
                    (if (hash-table-p in)
                        in
                        (progn
                          ;; 模型偶尔把 input 发成字符串/数组/数字：不要静默当成空参数，
                          ;; 至少留下类型线索，后续由 schema 校验给出缺参纠偏提示。
                          (when (and in (not (hash-table-p in)))
                            (log-line "    ~A 工具 ~A 的 input 不是 JSON 对象（实际类型 ~A），已按空参数继续~%"
                                      (ui-tag-warn "参数") t-name (type-of in)))
                          (jobj)))))
         (args-line (format-tool-args-line t-input))
         (timeout (tool-timeout-seconds t-name))
         (start (get-internal-real-time)))
    (log-line "~A ~A ~A~@[ ~A~]~%"
              (ui-dim (format nil "[~2,'0D]" (or turn 0)))
              (ui-dim ">")
              (ui-colorize "1;36" t-name)
              (if (zerop (length args-line)) nil (ui-dim args-line)))
    (handler-case
        (multiple-value-bind (res status diagnostic)
            (if (fboundp 'call-tool-with-cancel-and-timeout)
                (funcall 'call-tool-with-cancel-and-timeout
                         (lambda () (funcall 'execute-tool t-name t-input))
                         :timeout timeout
                         :tool-name t-name
                         :args-summary args-line)
                (values (funcall 'execute-tool t-name t-input) :done nil))
          (let* ((ms (round (* 1000 (/ (- (get-internal-real-time) start)
                                       internal-time-units-per-second))))
                 (stalled-p (member status '(:timeout :rollback)))
                 ;; 用户中断(:cancelled)的工具并未真正执行，不计入死循环签名，
                 ;; 避免同一 tool+args 被中断后重试时被误判为重复死循环。
                 (repeated-loop-p
                   (and (not (eq status :cancelled))
                        (fboundp 'record-turn-tool-signature)
                        (funcall 'record-turn-tool-signature t-name args-line stalled-p)))
                 (loop-note
                   (when repeated-loop-p
                     (and (fboundp 'maybe-intervene-turn-loop)
                          (funcall 'maybe-intervene-turn-loop t-name args-line)))))
            (cond
              ((eq status :cancelled)
               (log-line "    ~A ~D ms · 用户按 ESC 中断工具执行~%" (ui-tag-warn "中断") ms)
               (make-cancelled-tool-result tool-use t-id))
              ((eq status :timeout)
               (let ((tmsg (format nil "[超时] 工具 ~A 执行超过 ~A 秒已熔断中止，本次调用未产生可用结果。~%若疑似死循环，请根据上方 SBCL 调用栈定位原因，改用非阻塞纯函数方式测试。~@[~%~A~]"
                                   t-name timeout (or diagnostic ""))))
                 (setf tmsg (clip-tool-result tmsg t-name))
                 (log-line "    ~A ~D ms · 超过 ~A 秒已熔断~%"
                           (ui-tag-warn "超时") ms timeout)
                 (jobj "type" "tool_result"
                       "tool_use_id" t-id
                       "is_error" t
                       "content" (if loop-note
                                     (format nil "~A~%~%~A" tmsg loop-note)
                                     tmsg))))
              ((eq status :rollback)
               (let ((rmsg (format nil "[督导回退] 督导子 Agent 检测到死循环并已程序化回滚代码 (~A, ~D ms):~%~A~@[~%~%~A~]"
                                   t-name ms (or diagnostic "") loop-note)))
                 (setf rmsg (clip-tool-result rmsg t-name))
                 (log-line "    ~A ~D ms · 督导子 Agent 已回滚未验证代码并中断死循环~%"
                           (ui-tag-warn "督导回退") ms)
                 (jobj "type" "tool_result"
                       "tool_use_id" t-id
                       "is_error" t
                       "content" rmsg)))
              ;; 说明：:timeout 与 :rollback 已在上述分支处理完毕，此处不再重复判断（历史遗留的不可达分支已移除）。
              (t
               (let* ((res-str (if (stringp res)
                                      res
                                      (or (ignore-errors (json-encode res))
                                          (princ-to-string res))))
                      (final-str (if loop-note
                                     (format nil "~A~%~%~A" (clip-tool-result res-str t-name) loop-note)
                                     (clip-tool-result res-str t-name)))
                      (head (let* ((trimmed (string-left-trim '(#\Space #\Tab #\Return #\Newline) res-str))
                                   (json-p (and (> (length trimmed) 0)
                                                (member (char trimmed 0) '(#\{ #\[)))))
                              (unless json-p
                                (let ((nl (position #\Newline trimmed)))
                                  (log-clip (if nl (subseq trimmed 0 nl) trimmed) 40))))))
                 (if (and head (plusp (length head)))
                     (log-line "    ~A ~A~%" (ui-dim "<")
                               (ui-dim (format nil "~A 字符 · ~D ms · ~A" (length res-str) ms head)))
                     (log-line "    ~A ~A~%" (ui-dim "<")
                               (ui-dim (format nil "~A 字符 · ~D ms" (length res-str) ms))))
                 (jobj "type" "tool_result"
                       "tool_use_id" t-id
                       "content" final-str))))))
      (error (e)
        (let ((ms (round (* 1000 (/ (- (get-internal-real-time) start)
                                    internal-time-units-per-second)))))
          (log-line "    ~A ~D ms · ~A~%" (ui-tag-err "失败") ms e)
          (jobj "type" "tool_result"
                "tool_use_id" t-id
                "is_error" t
                "content" (clip-tool-result (format nil "工具执行失败: ~A" e) t-name)))))))

;;; ── ESC 中断与 Agent 主循环 ─────────────────────────

(defun agent-cancelled-p ()
  "是否已收到用户中断请求（cancel 模块未加载时恒为 nil）。"
  (and (fboundp 'agent-cancel-requested-p)
       (ignore-errors (funcall 'agent-cancel-requested-p))))

(defun cancel-support-available-p ()
  "当前是否具备「按 ESC 中断执行中任务」的能力。"
  (and (fboundp 'interactive-cancel-available-p)
       (ignore-errors (funcall 'interactive-cancel-available-p))))

(defun call-llm-with-cancel (thunk)
  "调用模型；具备中断能力时把请求放到后台线程，主线程轮询 ESC。
返回 (values 响应 :done) 或 (values nil :cancelled)。"
  (if (fboundp 'call-with-cancel-polling)
      (funcall 'call-with-cancel-polling thunk)
      (values (funcall thunk) :done)))

(defun make-cancelled-tool-result (tool-use &optional tool-use-id)
  "中断后为未执行的 tool_use 生成占位 tool_result，保持调用链配对完整。
   缺失或空字符串 ID 时生成唯一占位 ID，避免多个中断调用共用同一 tool_use_id。"
  (let ((id (or tool-use-id (jget tool-use "id"))))
    (unless (and (stringp id) (plusp (length id)))
      (setf id (format nil "toolu_cancelled_~D_~D"
                       (get-universal-time)
                       (incf *synthetic-tool-id-seq*))))
    (jobj "type" "tool_result"
          "tool_use_id" id
          "is_error" t
          "content" "[已中断] 用户按 ESC 中止了本次任务，此工具未执行。")))

(defun ensure-trailing-assistant (messages)
  "中断后若最后一条消息不是 assistant，补一条说明，避免出现连续两条 user 消息。"
  (let ((last (car (last messages))))
    (if (or (null last)
            (and (hash-table-p last) (equal (jget last "role") "assistant")))
        messages
        (append messages
                (list (jobj "role" "assistant"
                            "content" (list (jobj "type" "text"
                                                  "text" "（本次任务已被用户中断，未完成。）"))))))))

(defun make-cancelled-result (messages in-tokens out-tokens turns tool-calls)
  "构造「已中断」的返回值：完整保留已经产生的上下文调用链。"
  (let ((msgs (ensure-trailing-assistant messages)))
    ;; 记录中断现场：下次用户输入时先交代中断点，再从失败处继续，不重复已完成步骤。
    (when (boundp '*task-interrupted-state*)
      (setf *task-interrupted-state*
            (list :anchor (or (and (boundp '*task-anchor*) *task-anchor*)
                             (and (fboundp 'history-user-anchor)
                                  (ignore-errors (funcall 'history-user-anchor messages))))
                  :turns turns
                  :tool-calls tool-calls
                  :time (get-universal-time))))
    (list :answer (format nil "已中断（第 ~D 轮，已完成 ~D 次工具调用）。上下文已保留 ~D 条消息，可直接继续提问。"
                          turns tool-calls (length msgs))
          :history msgs
          :input-tokens in-tokens
          :output-tokens out-tokens
          :cancelled t)))

;;; ── Agent 主循环 ─────────────────────────────────────

(defparameter *turn-trace-limit* 40
  "内存环形轨迹保留的最近轮数上限；非法值退化为 40，避免缓冲无限增长。")

(defvar *turn-trace-ring* nil
  "最近若干轮 LLM 往返轨迹（新→旧），每项为 plist：
(:turn :stop-reason :blocks :tool-calls :in :out :ms :time)。")

(defun record-turn-trace (&key turn stop-reason blocks tool-calls in-tokens out-tokens ms
                               tool-fails empty-answer)
  "把一轮 LLM 往返的关键事实压入内存环形缓冲（只读观测，不改变主循环行为）。
供空回答诊断与死循环复盘即时取用，不落盘、不调用外部命令。"
  (let ((limit (if (and (integerp *turn-trace-limit*) (plusp *turn-trace-limit*))
                   *turn-trace-limit* 40)))
    (unless (listp *turn-trace-ring*)
      (setf *turn-trace-ring* nil))
    (push (list :turn turn
                :stop-reason stop-reason
                :blocks blocks
                :tool-calls tool-calls
                :in in-tokens
                :out out-tokens
                :ms ms
                :tool-fails (if (and (integerp tool-fails) (>= tool-fails 0)) tool-fails 0)
                :empty-answer (if (and (integerp empty-answer) (>= empty-answer 0)) empty-answer 0)
                :time (get-universal-time))
          *turn-trace-ring*)
    (when (> (length *turn-trace-ring*) limit)
      (setf *turn-trace-ring* (subseq *turn-trace-ring* 0 limit)))
    (first *turn-trace-ring*)))

(defun turn-trace-brief (&optional (n 3))
  "把最近 N 轮轨迹压成一行摘要（纯函数），无轨迹时返回 nil。"
  (let* ((ring (if (listp *turn-trace-ring*) *turn-trace-ring* nil))
         (limit (if (and (integerp n) (plusp n)) n 3))
         (rows (subseq ring 0 (min limit (length ring)))))
    (when rows
      (format nil "最近轨迹：~{~A~^ | ~}"
              (mapcar (lambda (r)
                        (format nil "轮~A sr=~A blocks=~A tools=~A ~Ams"
                                (getf r :turn)
                                (or (getf r :stop-reason) "?")
                                (or (getf r :blocks) "?")
                                (or (getf r :tool-calls) 0)
                                (or (getf r :ms) 0)))
                      rows)))))

(defun turn-trace-window (&optional (n 3))
  "纯函数：返回最近 N 轮轨迹的浅拷贝列表；不修改 *turn-trace-ring*。"
  (let* ((ring (if (listp *turn-trace-ring*) *turn-trace-ring* nil))
         (limit (if (and (integerp n) (plusp n)) n 3)))
    (mapcar (lambda (row)
              (let ((copy (copy-list row)))
                ;; 旧格式轨迹缺省补 0，保证评分输入读取兼容
                (unless (member :tool-fails copy) (setf (getf copy :tool-fails) 0))
                (unless (member :empty-answer copy) (setf (getf copy :empty-answer) 0))
                copy))
            (subseq ring 0 (min limit (length ring))))))

(defun turn-trace-stop-reason-counts (&optional (n 3))
  "纯函数：统计最近 N 轮 stop-reason 出现次数，返回按名称排序的 alist。"
  (let ((table (make-hash-table :test #'equal)))
    (dolist (row (turn-trace-window n))
      (let ((reason (or (getf row :stop-reason) "?")))
        (setf (gethash reason table)
              (1+ (gethash reason table 0)))))
    (let (pairs)
      (maphash (lambda (k v) (push (cons k v) pairs)) table)
      (sort pairs (lambda (a b)
                    (string< (format nil "~A" (car a))
                             (format nil "~A" (car b))))))))

(defun turn-trace-failure-profile (&optional (n 3))
  "纯函数：汇总最近 N 轮的失败信号，返回 (values 工具失败总数 空回答总数 最差轮)。
最差轮按工具失败数与空回答数之和取最大值；全部为零时返回 nil，不修改轨迹缓冲。"
  (let ((rows (turn-trace-window n))
        (fails 0) (empties 0) (worst nil) (worst-score 0))
    (dolist (row rows)
      (let ((f (or (getf row :tool-fails) 0))
            (e (or (getf row :empty-answer) 0)))
        (incf fails f)
        (incf empties e)
        (let ((score (+ f e)))
          (when (> score worst-score)
            (setf worst-score score
                  worst (getf row :turn))))))
    (values fails empties worst)))

(defun turn-trace-report (&optional (n 3))
  "只读诊断入口：返回最近 N 轮的压缩摘要、stop-reason 计数与失败信号聚合；无轨迹时返回 nil。
查询只读取 *turn-trace-ring* 的浅拷贝，不修改缓冲长度或内容。"
  (when (turn-trace-window n)
    (multiple-value-bind (fails empties worst)
        (turn-trace-failure-profile n)
      (format nil "~A；stop-reason 计数：~{~A~^, ~}；失败信号：工具失败 ~D 次，空回答 ~D 次，最差轮 ~A"
              (turn-trace-brief n)
              (mapcar (lambda (pair)
                        (format nil "~A=~A" (car pair) (cdr pair)))
                      (turn-trace-stop-reason-counts n))
              fails empties (or worst "无")))))

(defun effective-max-empty-retries ()
  "*max-empty-answer-retries* 的健壮读取：仅非负整数生效；变量未绑定、nil、非整数或负数
一律退化为默认 1，避免 (< empty-retries nil) 或未绑定变量错误中断整轮对话。"
  (let ((limit (and (boundp '*max-empty-answer-retries*)
                    (symbol-value '*max-empty-answer-retries*))))
    (if (and (integerp limit) (not (minusp limit))) limit 1)))

(defun effective-max-turns ()
  "*max-turns* 的健壮读取：仅正整数视为轮数上限；变量未绑定、nil、非整数或非正数一律视为不设上限，
避免比较时报类型错误或未绑定变量错误中断整轮对话。"
  (let ((limit (and (boundp '*max-turns*)
                    (symbol-value '*max-turns*))))
    (and (integerp limit) (plusp limit) limit)))

(defparameter *continuation-phrases*
  '("继续" "接着" "往下" "做下去" "然后呢" "下一步"
    "go on" "continue" "carry on")
  "把消息判定为「继续上一次任务」的短语表。")

(defvar *task-anchor* nil
  "上一次非继续类用户诉求的原始文本，作为中断后「继续」的语义基准。")

;;; ── 跨轮任务基准：只认用户亲手输入，不认循环内注入 ─────────

(defun continuation-phrase-p (text)
  "判断 TEXT 是否只是「继续上一次任务」这类没有新信息量的指令（纯函数）。
   先要求以继续类短语开头且总长度不超过 16 字符，再剥离填充词；
   剥离后仍有实质内容（如「继续优化上下文压缩」）就返回 nil，
   避免把带新诉求的短指令误判为纯继续。"
  (let* ((s (and (stringp text) (string-downcase (trim-whitespace text))))
         (hit (and s
                   (find-if (lambda (p)
                              (let ((pos (search p s)))
                                (and pos (zerop pos))))
                            *continuation-phrases*))))
    (when (and hit (<= (length s) 16))
      (let ((rest (subseq s (length hit)))
            (fillers '("吧" "呀" "啊" "请" "了" "，" "。" "!" "！" "?" "？"
                       " " "一下" "继续" "接着" "往下" "下去" "做" "干"
                       "任务" "工作" "上面" "刚才" "上次" "这个" "那个")))
        ;; 注意：LOOP 的 (for var = form while var) 每轮都会重新求值 form，
        ;; 曾因此把 changed 恒置为 T 造成死循环（实测卡死 30 秒被督导熔断）。
        ;; 这里改用普通变量 + while，先判后改。
        (let ((changed t))
          (loop while changed
                do (setf changed nil)
                   (dolist (f fillers)
                     (when (and (>= (length rest) (length f))
                                (string= f rest :end2 (length f)))
                       (setf rest (subseq rest (length f))
                             changed t)))))
        (zerop (length (trim-whitespace rest)))))))

(defun task-anchor-update (text)
  "更新任务基准：非继续类消息成为新基准，纯继续类消息保留旧基准。"
  (let ((s (and (stringp text) (trim-whitespace text))))
    (cond
      ((or (null s) (zerop (length s))) (values *task-anchor* nil))
      ((continuation-phrase-p s) (values *task-anchor* t))
      (t (setf *task-anchor* s) (values *task-anchor* nil)))))

;;; ── 跨轮目标台账：从用户消息抽取目标与完成信号 ───────────

(defparameter *goal-completion-markers*
  '("已完成" "已经完成" "完成了" "做完了" "搞定了" "已搞定")
  "把消息判定为「某个目标已完成」的标记短语。")

(defparameter *goal-abandon-markers*
  '("放弃" "不做了" "取消这个目标" "算了")
  "把消息判定为「某个目标被放弃」的标记短语。")

(defvar *goal-ledger* nil
  "按会话维护的目标台账（新→旧）。每项为 plist：(:text :status :stamp)，
:status 取 :active / :done / :abandoned。只读观测用，不参与主循环判定。")

(defun goal-marker-hit-p (text markers)
  "纯函数：TEXT 是否含有 MARKERS 中任一标记。"
  (and (stringp text)
       (find-if (lambda (m) (search m text)) markers)
       t))

(defun goal-ledger-classify (text)
  "纯函数：把一条用户消息分类为 :active / :done / :abandoned / nil。
返回 (values kind body)；纯继续类指令与空消息返回 nil。"
  (let ((s (and (stringp text) (trim-whitespace text))))
    (cond
      ((or (null s) (zerop (length s))) (values nil nil))
      ((goal-marker-hit-p s *goal-completion-markers*) (values :done s))
      ((goal-marker-hit-p s *goal-abandon-markers*) (values :abandoned s))
      ((continuation-phrase-p s) (values nil nil))
      (t (values :active s)))))

(defun goal-ledger-same-goal-p (goal text)
  "纯函数：判断完成声明 TEXT 是否在指代 GOAL（互含且长度都不小于 4）。"
  (and (stringp goal) (stringp text)
       (>= (length goal) 4) (>= (length text) 4)
       (or (search goal text) (search text goal))
       t))

(defun goal-ledger-next-seq (rows)
  "纯函数：返回台账下一条消息序号（现有最大 :seq 加一；空台账从 1 开始）。"
  (1+ (or (loop for r in rows maximize (or (getf r :seq) 0)) 0)))

(defun goal-ledger-merge (ledger kind text &optional (stamp 0))
  "纯函数：把一次分类结果并入台账副本并返回新台账，不修改入参。
:active 追加去重；:done/:abandoned 优先关闭互含的活跃目标，否则再记一条终态。
每条新记录带 :seq（触发消息序号），供建议报告回溯原始消息。"
  (let* ((rows (mapcar #'copy-list (or ledger nil)))
         (seq (goal-ledger-next-seq rows)))
    (case kind
      (:active
       (unless (find text rows :key (lambda (r) (getf r :text)) :test #'string=)
         (push (list :text text :status :active :stamp stamp :seq seq) rows)))
      ((:done :abandoned)
       (let ((hit (find-if (lambda (r)
                             (and (eq (getf r :status) :active)
                                  (goal-ledger-same-goal-p (getf r :text) text)))
                           rows)))
         (if hit
             (setf (getf hit :status) kind)
             (push (list :text text :status kind :stamp stamp :seq seq) rows))))
      (otherwise rows))
    rows))

(defun goal-ledger-ingest (text &optional (stamp (get-universal-time)))
  "把一条用户消息并入全局台账；异常时静默保留原台账，绝不打断主循环。"
  (handler-case
      (multiple-value-bind (kind body) (goal-ledger-classify text)
        (when kind
          (setf *goal-ledger* (goal-ledger-merge *goal-ledger* kind body stamp))))
    (serious-condition () nil))
  *goal-ledger*)

(defparameter *goal-advice-rules*
  '(("修复" "先复现问题并锁定最小复现路径，再补回归断言")
    ("新增" "先定义输入输出契约与验收样例，再实现主路径")
    ("导出" "先确认导出字段与格式，再用样例数据跑通端到端")
    ("配置" "先列出配置键与默认值，再补脱敏与回滚验证"))
  "纯数据：关键词到下一步动作建议的映射，供目标台账建议生成使用。")

(defun goal-advice-for (text)
  "纯函数：为单条目标文本生成 (values 建议 依据)；空文本返回 nil。"
  (let ((s (and (stringp text) (trim-whitespace text))))
    (when (and s (plusp (length s)))
      (let ((rule (find-if (lambda (r) (search (first r) s)) *goal-advice-rules*)))
        (if rule
            (values (second rule) (format nil "命中关键词「~A」" (first rule)))
            (values "先拆出可验证的最小步骤并补一条自测" "未命中关键词，采用通用拆分建议"))))))

(defun goal-category-key (text)
  "纯函数：按关键词把目标归入稳定类别；未命中归为「其他」。"
  (let ((s (and (stringp text) (trim-whitespace text))))
    (when (and s (plusp (length s)))
      (or (first (find-if (lambda (r) (search (first r) s)) *goal-advice-rules*))
          "其他"))))

(defun goal-ledger-completion-count (ledger category)
  "纯函数：统计台账中与 CATEGORY 同类且状态为 :done 的条目数。
空文本或非字符串文本记为 0，不对 nil 调用 string= 以免中断统计。"
  (count-if (lambda (r)
              (and (eq (getf r :status) :done)
                   (let ((key (goal-category-key (getf r :text))))
                     (and (stringp key)
                          (stringp category)
                          (string= key category)))))
            (or ledger nil)))

(defun goal-ledger-advice-report (&optional (ledger *goal-ledger*))
  "只读：为每个进行中目标输出带依据的下一步建议与同类完成次数。"
  (let ((active (remove-if-not (lambda (r) (eq (getf r :status) :active))
                               (or ledger nil))))
    (when active
      (format nil "下一步建议：~{~A~^ | ~}"
              (mapcar (lambda (r)
                        (multiple-value-bind (advice basis)
                            (goal-advice-for (getf r :text))
                          (format nil "#~A ~A -> ~A（依据：~A，同类完成 ~D 次）"
                                  (or (getf r :seq) 0) (getf r :text) advice basis
                                  (goal-ledger-completion-count
                                   ledger (goal-category-key (getf r :text))))))
                      active)))))

(defun goal-ledger-report (&optional (ledger *goal-ledger*))
  "只读查询：一行输出当前进行中目标与最近完成项，并附下一步建议；无目标时返回 nil。"
  (let* ((rows (or ledger nil))
         (active (remove-if-not (lambda (r) (eq (getf r :status) :active)) rows))
         (finished (find-if (lambda (r) (member (getf r :status) '(:done :abandoned))) rows))
         (names (mapcar (lambda (r) (getf r :text)) active))
         (advice (goal-ledger-advice-report ledger)))
    (when (or names finished)
      (format nil "进行中：~A | 最近完成：~A~@[~%~A~]"
              (if names (format nil "~{~A~^；~}" names) "无")
              (if finished
                  (format nil "~A（~A）" (getf finished :text)
                          (if (eq (getf finished :status) :done) "完成" "放弃"))
                  "无")
              advice))))

(defun goal-ledger-selftest ()
  "纯函数自检：两条新目标 + 一条完成声明应得到两个进行中与一个已完成。
返回 (values 通过与否 问题列表)，不写盘、不改全局台账。"
  (let ((rows nil) (problems nil))
    ;; 序号回溯自测：三条独立消息应分别记到 1/2/3，且建议报告输出消息序号。
    (let ((seq-rows nil))
      (dolist (msg '("修复序号一" "新增序号二" "导出序号三"))
        (multiple-value-bind (kind body) (goal-ledger-classify msg)
          (when kind (setf seq-rows (goal-ledger-merge seq-rows kind body)))))
      (let ((seqs (sort (mapcar (lambda (r) (or (getf r :seq) 0)) seq-rows) #'<)))
        (unless (equal seqs '(1 2 3))
          (push (format nil "序号记录异常：~A" seqs) problems)))
      (let ((adv (goal-ledger-advice-report seq-rows)))
        (unless (and (stringp adv) (search "#1" adv) (search "#3" adv))
          (push "建议报告缺消息序号" problems))))
    (dolist (msg '("修复登录崩溃" "新增导出 CSV" "已完成了导出 CSV"))
      (multiple-value-bind (kind body) (goal-ledger-classify msg)
        (when kind
          (setf rows (goal-ledger-merge rows kind body)))))
    (let ((active (count-if (lambda (r) (eq (getf r :status) :active)) rows))
          (done (count-if (lambda (r) (eq (getf r :status) :done)) rows)))
      (unless (= active 2)
        (push (format nil "活跃目标数 ~A 应为 2" active) problems))
      (unless (= done 1)
        (push (format nil "完成目标数 ~A 应为 1" done) problems)))
    (let ((advice (goal-ledger-advice-report rows)))
      (unless (and (stringp advice)
                   (search "下一步建议" advice)
                   (search "依据：" advice))
        (push "建议报告缺少建议或依据" problems)))
    (let ((sample (list (list :text "修复登录崩溃" :status :done)
                        (list :text "修复导出崩溃" :status :done)
                        (list :text "修复注册崩溃" :status :active))))
      (unless (= (goal-ledger-completion-count sample "修复") 2)
        (push "同类完成计数应为 2" problems)))
    ;; 边界自测：空文本或 nil 文本的完成记录不得让同类计数抛类型错误。
    (unless (zerop (goal-ledger-completion-count
                    (list (list :text nil :status :done)
                          (list :text "" :status :done))
                    "修复"))
      (push "空文本完成记录应计为 0 且不报错" problems))
    (values (null problems) (nreverse problems))))

(defun task-anchor-note (anchor)
  "构造注入消息流的任务基准提醒；无基准时返回 nil（纯函数）。"
  (when (and (stringp anchor) (plusp (length (trim-whitespace anchor))))
    (let ((body (trim-whitespace anchor)))
      (format nil "<system-reminder>~%## 本轮任务基准（用户上次的中断点）~%用户这次的「继续」指的是下面这条原始诉求，而不是上一轮工具循环里的某个中间步骤。请先回到这条诉求的意图：说明已完成什么、还剩什么、为何中断，再推进下一步；不要把上一步的局部操作当成新目标。~%~A~%</system-reminder>"
              (if (> (length body) 600)
                  (concatenate 'string (subseq body 0 600) "...")
                  body)))))

(defvar *task-interrupted-state* nil
  "上次任务被中断时的现场：(:anchor 原始诉求 :turns 已执行轮数 :tool-calls 已执行工具数 :time 时间戳)。
   下一次用户输入时消费一次并清空，供「从中断点继续」使用。")

(defparameter *injected-user-prefixes*
  '("你上一条回复" "探查轮数已满")
  "自动追问等由系统注入的 user 消息前缀；它们不是用户亲手输入，不能当作任务基准。")

(defun strip-system-reminder-blocks (text)
  "删除 TEXT 中所有 <system-reminder>...</system-reminder> 片段（纯函数）。"
  (let ((s (or text "")))
    (loop
      for start = (search "<system-reminder>" s)
      while start
      do (let ((end (search "</system-reminder>" s :start2 start)))
           (setf s (if end
                       (concatenate 'string
                                    (subseq s 0 start)
                                    (subseq s (+ end (length "</system-reminder>"))))
                       (subseq s 0 start)))))
    s))

(defun strip-injected-wrappers (text)
  "剥离系统注入内容（环境上下文、任务基准提醒、--- 分隔线），只留用户亲手输入的部分。"
  (let* ((s (strip-system-reminder-blocks text))
         (lines (uiop:split-string (or s "") :separator '(#\Newline)))
         (seen-separator nil)
         (kept (remove-if (lambda (line)
                            ;; 只吞掉 enrich-user-input 注入的首条 --- 分隔线；
                            ;; 用户正文里的 --- 属于原始诉求，必须保留。
                            (unless seen-separator
                              (when (string= "---" (trim-whitespace line))
                                (setf seen-separator t))))
                          lines)))
    (trim-whitespace (format nil "~{~A~^~%~}" kept))))

(defun user-message-own-text (msg)
  "若 MSG 是用户亲手输入的消息，返回剥离注入后的纯文本；否则返回 nil。"
  (when (and (hash-table-p msg)
             (equal (jget msg "role") "user"))
    (let* ((blocks (content-as-blocks (jget msg "content")))
           (has-tool-result (some (lambda (b) (equal (block-type b) "tool_result")) blocks))
           (texts (loop for b in blocks
                        when (and (equal (block-type b) "text")
                                  (stringp (jget b "text")))
                          collect (jget b "text")))
           (joined (and texts (format nil "~{~A~^~%~}" texts)))
           (clean (and joined (strip-injected-wrappers joined))))
      (when (and (stringp clean)
                 (plusp (length clean))
                 (not has-tool-result)
                 (notany (lambda (p) (eql 0 (search p clean))) *injected-user-prefixes*))
        clean))))

(defun history-user-anchor (history)
  "从历史里回溯用户亲手输入的诉求：优先取最近一条非继续类消息；
   若历史上全是继续类指令，则退回到最早那条（通常是原始诉求）。"
  (let ((fallback nil))
    (dolist (msg (reverse (copy-list (or history nil))) fallback)
      (let ((text (ignore-errors (user-message-own-text msg))))
        (when text
          ;; 遍历顺序为「新→旧」，必须无条件覆盖，兜底值才会推进到最早一条诉求。
          ;; 若用 unless 只保留首条命中，反而会错拿最近一条继续指令当基准，与文档契约相反。
          (setf fallback text)
          (unless (ignore-errors (continuation-phrase-p text))
            (return text)))))))

(defun task-anchor-resolve (user-input history)
  "确定本轮任务基准：继续类指令锚定用户历史里的原始诉求，新诉求成为新基准。"
  (let* ((typed (and (stringp user-input) (trim-whitespace user-input)))
         (from-history (ignore-errors (history-user-anchor history)))
         (continued (and typed
                         (plusp (length typed))
                         (continuation-phrase-p typed))))
    (if continued
        (values (or from-history *task-anchor*) t)
        (let ((anchor (or typed from-history *task-anchor*)))
          (when (and (stringp anchor) (plusp (length (trim-whitespace anchor))))
            (setf *task-anchor* (trim-whitespace anchor)))
          (values anchor nil)))))

(defun task-interrupted-note (state)
  "根据中断现场构造提醒：先交代原始诉求与中断点，再从失败处继续，不重复已完成步骤。"
  (let* ((anchor (getf state :anchor))
         (turns (or (getf state :turns) 0))
         (tool-calls (or (getf state :tool-calls) 0)))
    (when (and (stringp anchor) (plusp (length (trim-whitespace anchor))))
      (let ((body (trim-whitespace anchor)))
        (format nil "<system-reminder>~%## 上次任务被中断~%上次任务中断前已执行 ~D 轮、~D 次工具调用，原始诉求如下。请先说明该诉求已完成到什么程度、中断在哪一步、还剩什么，然后从失败的那一步继续推进；不要把中断前的某个局部操作当成新目标，也不要重复已完成的步骤。~%~A~%</system-reminder>"
                turns tool-calls
                (if (> (length body) 600)
                    (concatenate 'string (subseq body 0 600) "...")
                    body))))))

(defun enrich-user-input (user-input env-ctx &optional history)
  "拼装最终用户消息；必要时注入任务基准或中断现场提醒。
   基准只取自用户亲手输入的历史消息，绝不取 agent 循环内注入的内容。"
  (multiple-value-bind (anchor continued)
      (task-anchor-resolve user-input history)
    (when (fboundp 'goal-ledger-ingest)
      (ignore-errors (goal-ledger-ingest user-input)))
    (let* ((interrupted (and (boundp '*task-interrupted-state*)
                             *task-interrupted-state*))
           (note (cond
                   ((and continued interrupted)
                    (task-interrupted-note interrupted))
                   (continued (task-anchor-note anchor))
                   (interrupted (task-interrupted-note interrupted))
                   (t nil))))
      (when interrupted
        (setf *task-interrupted-state* nil))
      (when note
        (ignore-errors
          (log-line "~A ~A~%"
                    (ui-dim "基准")
                    (if continued
                        "检测到继续类指令，按用户历史中的原始诉求作为基准"
                        "检测到上次任务中断，先交代中断点再处理新内容"))))
      (if note
          (format nil "~A~%~%---~%~%~A~%~%~A" env-ctx user-input note)
          (format nil "~A~%~%---~%~%~A" env-ctx user-input)))))


(defun run-agent-core (user-input &optional history)
  "执行一次完整的 ReAct Agent 对话循环。
返回 plist: (:answer string :history list :input-tokens int :output-tokens int [:cancelled t])

执行期间用户按 ESC 会中断当前任务：
- 已经完成的轮次（assistant 回复 + tool_result）全部保留在 :history 里；
- 未执行完的 tool_use 会补一条「已中断」的 tool_result，保证调用链结构合法；
- 返回 :cancelled t，CLI 端据此给出提示但不清空会话历史。"
  ;; 热重载扫描统一放在每轮循环开头执行，这里不再重复调用，避免首轮扫描两次。
  (dolist (reset-fn '(reset-ctx-run-stats reset-cancel-state reset-supervisor-session))
    (when (fboundp reset-fn)
      (ignore-errors (funcall reset-fn))))

  ;; CLI 交互模式下：先把用户消息以醒目样式回显到历史里，便于滚动时定位。
  ;; 放在 run-agent（而不是 start-cli）是为了热重载后立即生效：
  ;; start-cli 的主循环是已编译代码，新增调用要重启才生效。
  (when (and (fboundp 'cli-echo-user-message)
             (boundp '*raw-console-active*)
             (symbol-value '*raw-console-active*))
    (ignore-errors (funcall 'cli-echo-user-message user-input)))

  (let ((*agent-busy* t))
    (let* ((env-ctx (build-environment-context))
           (enriched-input (enrich-user-input user-input env-ctx history))
           (messages (fix-missing-tool-results
                      (append (copy-list history)
                              (list (jobj "role" "user" "content" enriched-input)))))
           (turns 0)
           (tool-calls 0)
           (empty-retries 0)
           (total-in-tokens 0)
           (total-out-tokens 0)
           (total-ms 0))

      (when (cancel-support-available-p)
        (log-line "~A 执行中按 ESC 可中断本次任务，已产生的上下文会保留~%~%"
                  (ui-dim "提示")))

      (loop while (let ((limit (effective-max-turns)))
                         (or (null limit) (< turns limit)))
            do (incf turns)
               (when (fboundp 'poll-user-cancel) (funcall 'poll-user-cancel))
               (when (and *auto-reload-before-turn*
                          (fboundp 'safe-check-and-hot-reload))
                 (ignore-errors (funcall 'safe-check-and-hot-reload)))
               (let ((note (reload-error-note)))
                 (when note
                   (setf messages (inject-note-into-message-flow messages note))))

               (when (fboundp 'compact-history-if-needed)
                 ;; 压缩器异常或返回 nil 时保留原上下文，避免整段历史被清空。
                 (let ((compacted (ignore-errors
                                    (funcall 'compact-history-if-needed messages turns))))
                   (when (and (listp compacted) compacted)
                     ;; 压缩可能切断 tool_use / tool_result 配对：压缩后立即补修，
                     ;; 避免下一轮请求因调用链断裂被上游按协议错误直接拒绝。
                     (setf messages (fix-missing-tool-results compacted)))))

               (let* ((req-start (get-internal-real-time))
                      (all-tools (get-all-tool-definitions)))
                 (multiple-value-bind (response call-status)
                     (labels ((invoke-llm ()
                                (call-llm-with-cancel
                                 (lambda ()
                                   (funcall 'chat-with-tools
                                            :system (build-system-prompt)
                                            :messages messages
                                            :tools all-tools)))))
                       (handler-case
                           (invoke-llm)
                         (error (e)
                           ;; 若本轮存在刚热重载但尚未通过通信验证的代码，运行期报错时立即自动回滚并重试一次
                           (if (and (fboundp 'unverified-lisp-backups-p)
                                    (funcall 'unverified-lisp-backups-p)
                                    (fboundp 'rollback-unverified-lisp-files))
                               (progn
                                 (funcall 'rollback-unverified-lisp-files e)
                                 (let ((heal-note (reload-error-note)))
                                   (when heal-note
                                     (setf messages (inject-note-into-message-flow messages heal-note))))
                                 (setf all-tools (funcall 'get-all-tool-definitions))
                                 (invoke-llm))
                               (error e)))))
                   (when (eq call-status :cancelled)
                     (log-line "~%~A 第 ~D 轮请求已中断，上下文已保留~%"
                               (ui-tag-warn "中断") turns)
                     (return-from run-agent-core
                       (make-cancelled-result messages total-in-tokens total-out-tokens
                                              turns tool-calls)))
                   ;; LLM 请求成功返回 → 确认此前热重载的代码未破坏核心通信链路
                   (when (fboundp 'commit-verified-lisp-backups)
                     (ignore-errors (funcall 'commit-verified-lisp-backups)))
                   (let* ((usage (jget response "usage"))
                          (in-tok (if (hash-table-p usage) (or (jget usage "input_tokens") 0) 0))
                          (out-tok (if (hash-table-p usage) (or (jget usage "output_tokens") 0) 0))
                          (stop-reason (let ((sr (jget response "stop_reason")))
                                         (if (stringp sr) sr "end_turn")))
                          (content (content-as-blocks (jget response "content")))
                          (tool-uses (remove-if-not
                                      (lambda (b) (equal (block-type b) "tool_use"))
                                      content)))

                     (let ((turn-ms (round (* 1000 (/ (- (get-internal-real-time) req-start)
                                                      internal-time-units-per-second)))))
                       (incf total-ms turn-ms)
                       (when (fboundp 'record-turn-trace)
                         (ignore-errors
                           (funcall 'record-turn-trace
                                    :turn turns
                                    :stop-reason stop-reason
                                    :blocks (describe-content-blocks content)
                                    :tool-calls (length tool-uses)
                                    :in-tokens in-tok
                                    :out-tokens out-tok
                                    :ms turn-ms
                                    :empty-answer (if (and (null tool-uses) (zerop (length (collect-answer-text content)))) 1 0))))
                       (when *agent-turn-stats*
                         (log-line "~A 第 ~D 轮 · 模型 ~D ms · 上下文 ~D 条~%"
                                   (ui-dim "·") turns turn-ms (length messages))))
                     (incf total-in-tokens in-tok)
                     (when (fboundp 'log-context-usage)
                       (log-context-usage usage messages turns))
                     (incf total-out-tokens out-tok)
                     ;; content 为空列表时会拼出「空内容 assistant 消息」，部分提供商（如 Anthropic）
                     ;; 会直接以 400 拒绝，使空回答追问这一轮彻底失败。这里补一个占位文本块兜底。
                     (setf messages
                           (append messages
                                   (list (jobj "role" "assistant"
                                               "content" (if content
                                                             content
                                                             (list (jobj "type" "text"
                                                                         "text" "（本轮无文本输出）")))))))

                     (cond
                       ;; ① 存在 tool_use → 无论 stop_reason 是什么都执行
                       (tool-uses
                        (log-line "~A 第 ~D 轮 ~A~%"
                                  (ui-colorize "1;36" "──") turns (ui-dim (log-rule)))
                        (when (and (not (equal stop-reason "tool_use"))
                                   (not (equal stop-reason "max_tokens")))
                          (log-line "    (stop_reason=~A，按工具调用处理)~%" stop-reason))
                        (let ((tool-results nil))
                          (dolist (tc tool-uses)
                            (incf tool-calls)
                            (when (fboundp 'poll-user-cancel) (funcall 'poll-user-cancel))
                            (push (if (agent-cancelled-p)
                                      (make-cancelled-tool-result tc)
                                      (execute-tool-use-block tc turns))
                                  tool-results))
                          (setf messages
                                (append messages
                                        (list (jobj "role" "user"
                                                    "content" (nreverse tool-results))))))
                        ;; 工具执行期间按 ESC → 立刻收尾返回，保留已完成的调用链
                        (when (fboundp 'poll-user-cancel) (funcall 'poll-user-cancel))
                        (when (agent-cancelled-p)
                          (log-line "~%~A 工具执行已中断，上下文已保留~%"
                                    (ui-tag-warn "中断"))
                          (return-from run-agent-core
                            (make-cancelled-result messages total-in-tokens total-out-tokens
                                                   turns tool-calls))))

                       ;; ② 无工具调用 → 提取文本答案
                       (t
                        (let ((answer (collect-answer-text content)))
                          (cond
                            ;; 正常回答
                            ((> (length answer) 0)
                             (let ((total-tok (+ total-in-tokens total-out-tokens)))
                               (log-line "~%~A 回答 ~D 字符 · ~D 轮 · ~D 次工具调用 · 用时 ~,1Fs · 共 ~A tokens (in ~A / out ~A)~%"
                                         (ui-tag-ok "完成")
                                         (length answer) turns tool-calls (/ total-ms 1000.0)
                                         (kfmt-tok total-tok) (kfmt-tok total-in-tokens)
                                         (kfmt-tok total-out-tokens))
                               (when (fboundp 'ctx-turn-summary-line)
                                 (let ((summary (ignore-errors
                                                 (funcall 'ctx-turn-summary-line messages))))
                                   (when (and (stringp summary) (plusp (length summary)))
                                     (log-line "    ~A~%" (ui-dim summary)))))
                               (return-from run-agent-core
                                 (list :answer answer
                                       :history messages
                                       :input-tokens total-in-tokens
                                       :output-tokens total-out-tokens))))

                            ;; 空回答 → 自动追问（有限次）
                            ((< empty-retries (effective-max-empty-retries))
                             (incf empty-retries)
                             (log-line "~A 本轮无文本输出 (blocks=~A)，自动追问 ~D/~D~%"
                                       (ui-tag-warn "警告")
                                       (describe-content-blocks content)
                                       empty-retries (effective-max-empty-retries))
                             (setf messages (append messages (list (make-continue-nudge stop-reason)))))

                            ;; 仍为空 → 返回可读诊断
                            (t
                             (let ((diagnostic
                                     (format nil "模型在本轮未返回任何文本内容（stop_reason=~A，content blocks=[~A]）。可能原因：输出被截断、模型只返回了思考/工具块、或服务端响应异常。建议重试本次提问；若持续出现，可用 /reload 检查配置或 /model 重新确认 Key。"
                                             stop-reason (describe-content-blocks content))))
                               (log-line "~A ~A~%" (ui-tag-warn "警告") diagnostic)
                               (when (fboundp 'turn-trace-brief)
                                 (let ((brief (ignore-errors (funcall 'turn-trace-report 3))))
                                   (when brief
                                     (log-line "    ~A~%" (ui-dim brief)))))
                               (return-from run-agent-core
                                 (list :answer diagnostic
                                       :history messages
                                       :input-tokens total-in-tokens
                                       :output-tokens total-out-tokens))))))))))))

    ;; 只有在 *max-turns* 为整数且已耗尽时才会走到这里
    (let ((last-text (collect-answer-text
                      (let ((last-msg (car (last messages))))
                        (and (hash-table-p last-msg) (jget last-msg "content"))))))
      (list :answer (if (> (length last-text) 0)
                        last-text
                        (format nil "已达设定的轮数上限（~D 轮，累计 ~D 次工具调用），任务尚未收敛；可用 /turns off 取消上限后继续。"
                                turns tool-calls))
            :history messages
            :input-tokens total-in-tokens
            :output-tokens total-out-tokens))))
)


;;; ── 自监管迭代：前后台互斥包装 ───────────────────────
;;; 真正的 ReAct 循环在 run-agent-core 中；run-agent 只负责在任务执行期间
;;; 给空闲自省子 Agent 打上「前台忙」标记，保证两者不会同时调用 LLM。

(defun run-agent (user-input &optional history)
  "执行一次完整的 ReAct Agent 对话循环（带前后台互斥标记）。"
  (when (fboundp 'self-iteration-observe-user-input)
    (funcall 'self-iteration-observe-user-input user-input))
  (when (fboundp 'self-iteration-begin-task)
    (funcall 'self-iteration-begin-task))
  (unwind-protect
       (run-agent-core user-input history)
    (when (fboundp 'self-iteration-end-task)
      (funcall 'self-iteration-end-task))))
