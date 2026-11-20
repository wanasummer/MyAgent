;;;; lisp/reload-engine.lisp
;;;; 安全热重载引擎：失败自动回滚到「上一步」+ 错误回传给 Agent，任务不中断。
;;;;
;;;; 设计目标：
;;;;   1. 任何 .lisp 热重载失败都不会抛异常打断 Agent Loop；
;;;;   2. 失败时自动回滚「磁盘文件」与「内存定义」到上一个可用版本（上一步）；
;;;;   3. 失败信息通过工具返回值 / 待注入队列交还给 LLM，Agent 继续思考并修复。
;;;;
;;;; 本文件刻意与 tools.lisp 分离：即使 tools.lisp 自身被改坏，回滚引擎依然可用。

(in-package :cl-user)

;;; ── 全局状态（defvar 保证热重载时不丢失） ────────────

(defvar *loaded-file-mtimes* (make-hash-table :test 'equal)
  "已加载 .lisp 文件的最后修改时间 (universal-time)。")

(defvar *lisp-file-backups* (make-hash-table :test 'equal)
  "resolved path -> 上一次验证可用的源码文本，用于失败回滚（上一步快照）。")

(defvar *lisp-baseline-backups* (make-hash-table :test 'equal)
  "resolved path -> 进程启动时的初始黄金快照（永不覆盖，作为终极兜底）。")

(defvar *lisp-unverified-backups* (make-hash-table :test 'equal)
  "resolved path -> 本轮热重载前已验证通过的快照。
只有当下一轮 LLM 请求真正成功返回后，才调用 commit-verified-lisp-backups 确认；
若下一轮 LLM 请求在运行期直接崩溃（如 curl 参数错误），自动回滚此表中的所有文件。")

(defvar *pending-lisp-reload-errors* nil
  "待注入给 LLM 的热重载失败信息队列（外部修改触发的自动重载失败时写入）。")

(defparameter *max-pending-reload-errors* 10
  "待注入错误队列的最大长度。")

(defparameter *core-lisp-files*
  '("lisp/reload-engine.lisp"
    "lisp/json.lisp"
    "lisp/config.lisp"
    "lisp/ui.lisp"
    "lisp/file-utils.lisp"
    "lisp/markdown.lisp"
    "lisp/llm-client.lisp"
     "lisp/cancel.lisp"
    "lisp/supervisor.lisp"
    "lisp/tools.lisp"
    "lisp/self-iteration.lisp"
    "lisp/self-iteration-shadow.lisp"
    "lisp/agent-loop.lisp"
    "lisp/context-manager.lisp"
    "lisp/cli.lisp")
  "核心 Lisp 模块加载顺序（含安全重载引擎自身）。")

;;; ── 错误队列 ─────────────────────────────────────────

(defvar *hot-reload-timeline* nil
  "最近热重载事件（新到旧）：(时间 文件 结果 摘要)。")

(defparameter *hot-reload-timeline-limit* 50
  "热重载事件环形缓冲的固定上限。")

(defun record-hot-reload-event (file result &optional detail)
  "登记一次热重载事件；任何异常都被吞掉，绝不打断回滚路径。"
  (ignore-errors
    ;; *hot-reload-timeline* 可能被 eval_lisp 改成非列表：push 会构造点对列表，
    ;; 后续 length / subseq 全部抛错，时间线从此永久失效。入口先自愈为 nil。
    (unless (and (listp *hot-reload-timeline*)
                 (ignore-errors (length *hot-reload-timeline*) t))
      (setf *hot-reload-timeline* nil))
    (let ((limit (if (and (integerp *hot-reload-timeline-limit*)
                          (plusp *hot-reload-timeline-limit*))
                     *hot-reload-timeline-limit*
                     50))
          (file-str (if (stringp file) file (princ-to-string file))))
      (push (list (get-universal-time) file-str result
                  (if (stringp detail) detail (and detail (princ-to-string detail))))
            *hot-reload-timeline*)
      (when (> (length *hot-reload-timeline*) limit)
        (setf *hot-reload-timeline* (subseq *hot-reload-timeline* 0 limit)))))
  t)

(defun hot-reload-timeline-report (&optional (n 10))
  "只读：返回最近 N 条热重载事件（新到旧），不修改任何状态。"
  (let* ((limit (if (and (integerp n) (plusp n)) n 10))
         (events (if (and (listp *hot-reload-timeline*)
                          (ignore-errors (length *hot-reload-timeline*) t))
                     *hot-reload-timeline*
                     nil)))
    (subseq events 0 (min limit (length events)))))

(defun lisp-backup-snapshot-report ()
  "只读：盘点主快照/基线快照/待验证快照三张表，返回各表的条目数、与磁盘一致的条目数与漂移条目数。
只读取文本做等值比对，不写盘、不修改任何全局状态；表被 eval_lisp 改坏时按空表处理、绝不抛异常。"
  (flet ((table-stats (table)
           (let ((count 0) (in-sync 0) (drift 0))
             (when (hash-table-p table)
               (maphash
                (lambda (resolved snapshot)
                  (incf count)
                  ;; 读取或比对抛错时也必须计入 drift：若整体 ignore-errors 跳过，
                  ;; count 会增加而 in-sync / drift 都不增，破坏只读不变量
                  ;; count = in-sync + drift，回滚就绪度被静默低估。
                  (let ((matched
                          (handler-case
                              (let ((disk (safe-read-file-content
                                           (safe-native-lisp-pathname resolved))))
                                (and (stringp disk) (stringp snapshot)
                                     (string= disk snapshot)))
                            (serious-condition () nil))))
                    (if matched
                        (incf in-sync)
                        (incf drift))))
                table))
             (list :count count :in-sync in-sync :drift drift))))
    (list :main (table-stats *lisp-file-backups*)
          :baseline (table-stats *lisp-baseline-backups*)
          :unverified (table-stats *lisp-unverified-backups*))))

(defun record-lisp-reload-error (msg &optional file)
  "把一次热重载失败登记到待注入队列（只保留最近 N 条）。
可选 FILE 用于时间线归因；缺省记为 unknown，保持既有单参调用兼容。"
  (record-hot-reload-event (if (stringp file) file "unknown") "reload-failed" msg)
  ;; 失败路径可能收到条件对象或 NIL：队列只保存可注入字符串，
  ;; 否则 drain 后拼接提示词会再次抛错，违背「绝不打断 Agent Loop」。
  ;; 队列可能被 eval_lisp 改成非表或残留点对：先自愈为 nil，否则 push 之后
  ;; 的 length 裁剪会抛 type-error，直接逃逸出失败处理路径打断 Agent Loop。
  (unless (and (listp *pending-lisp-reload-errors*)
               (ignore-errors (length *pending-lisp-reload-errors*) t))
    (setf *pending-lisp-reload-errors* nil))
  (push (if (stringp msg) msg (princ-to-string msg)) *pending-lisp-reload-errors*)
  ;; *max-pending-reload-errors* 可能被 eval_lisp 改成 nil 或非数值：直接比较会抛
  ;; type-error，而本函数处于失败处理路径（handler 执行期），异常会逃逸出重载引擎，
  ;; 违背「绝不打断 Agent Loop」的契约，因此先做类型兜底再裁剪。
  (let ((limit (if (and (integerp *max-pending-reload-errors*)
                        (plusp *max-pending-reload-errors*))
                   *max-pending-reload-errors*
                   10)))
    (when (> (length *pending-lisp-reload-errors*) limit)
      (setf *pending-lisp-reload-errors*
            (subseq *pending-lisp-reload-errors* 0 limit))))
  msg)

(defun drain-lisp-reload-errors ()
  "取出并清空待注入的热重载错误（按发生顺序返回列表）。"
  ;; drain 在每轮请求前调用：全局队列被 eval_lisp 改坏时 nreverse 会抛
  ;; type-error 打断主循环；非合法列表一律视为空队列并清空。
  (let ((pending (if (and (listp *pending-lisp-reload-errors*)
                          (ignore-errors (length *pending-lisp-reload-errors*) t))
                     *pending-lisp-reload-errors*
                     nil)))
    (prog1 (nreverse pending)
      (setf *pending-lisp-reload-errors* nil))))

;;; ── 基础读写与静默加载 ───────────────────────────────

(defun safe-read-file-content (pathname)
  "读取文件文本内容，失败返回 nil。"
  (ignore-errors (uiop:read-file-string pathname :external-format :utf-8)))

(defun safe-resolve-lisp-path (filepath)
  "在不信任 file-utils 的前提下解析路径：resolve-path 缺失或报错时退化为原始路径字符串。
本函数保证永不抛异常，用于热重载入口，避免路径工具坏掉时整个回滚引擎失效。"
  (let ((raw (if (stringp filepath) filepath (ignore-errors (princ-to-string filepath)))))
    (or (and (stringp raw)
             (fboundp 'resolve-path)
             (ignore-errors (funcall 'resolve-path raw)))
        raw
        ".")))

(defun safe-native-lisp-pathname (resolved)
  "在不信任 file-utils 的前提下把已解析路径转成 pathname：native-file-pathname 缺失或报错时退化为原值。
回滚与自愈路径必须绝对可靠，不能因 file-utils 半加载抛错而打断 Agent Loop。"
  (or (and (stringp resolved)
           (fboundp 'native-file-pathname)
           (ignore-errors (funcall 'native-file-pathname resolved)))
      resolved))

(defun safe-write-file-content (pathname content)
  "把字符串安全写入文件（自动创建父目录），成功返回 t。
若 file-utils 已加载，则走「校验 + 备份 + 原子替换 + 恢复日志」的安全路径。"
  (when (fboundp 'myagent-atomic-write)
    ;; file-utils 自身也可能正被热重载：原子写入抛错时必须退化为下方直接写入，
    ;; 否则回滚引擎会在最后一步把异常抛给 Agent Loop。
    (let ((result (handler-case (funcall 'myagent-atomic-write pathname content)
                    (serious-condition (e)
                      (format *error-output* "  [警告] 原子写入失败，退化为直接写入: ~A~%" e)
                      :atomic-write-error))))
      (unless (eq result :atomic-write-error)
        (return-from safe-write-file-content result))))
  (handler-case
      (progn
        (ensure-directories-exist pathname)
        (with-open-file (out pathname :direction :output
                                      :if-exists :supersede
                                      :if-does-not-exist :create
                                      :external-format :utf-8)
          (write-string (or content "") out))
        t)
    (serious-condition (e)
      (format *error-output* "  [失败] 写入失败 (~A): ~A~%"
              (ignore-errors (uiop:native-namestring pathname)) e)
      nil)))

(defun safe-ui-tag (tag style)
  "热重载引擎专用的标签渲染：ui.lisp 被改坏（函数缺失或运行期报错）时退化为纯文本 TAG。
失败处理路径必须绝对可靠，否则回滚引擎自身会崩掉并打断 Agent Loop。"
  (or (ignore-errors
        (case style
          (:ok (funcall 'ui-tag-ok tag))
          (:warn (funcall 'ui-tag-warn tag))
          (:err (funcall 'ui-tag-err tag))
          (t tag)))
      tag))

(defun undefined-reference-problem-p (message)
  "若 MESSAGE 是「未定义函数 / 未定义变量」类编译期警告，且对应符号在加载完成后仍未定义，
返回问题描述字符串；否则返回 NIL。这类警告意味着代码运行到该分支时必然崩溃（典型例子：
flet 内互相调用，实际解析成了全局函数名）。"
  (unless (stringp message)
    (return-from undefined-reference-problem-p nil))
  (let* ((fn-pos (search "undefined function:" message :test #'char-equal))
         (var-pos (search "undefined variable:" message :test #'char-equal))
         (pos (or fn-pos var-pos)))
    (when pos
      (let* ((is-fn (not (null fn-pos)))
             (prefix (if is-fn "undefined function:" "undefined variable:"))
             (raw (string-trim '(#\Space #\Tab #\Return)
                               (subseq message (+ pos (length prefix)))))
             ;; 告警文本源自被加载源码，绑定 *read-eval* NIL 防止 #. 在读入阶段被求值。
             (sym (let ((*read-eval* nil))
                    (ignore-errors (read-from-string raw)))))
        (when (and sym (symbolp sym)
                   (if is-fn (not (fboundp sym)) (not (boundp sym))))
          (format nil "~A: ~A"
                  (if is-fn "未定义函数" "未定义变量")
                  raw))))))

(defun load-lisp-file-quietly (pathname)
  "静默加载一个 .lisp 文件；出错则抛出条件交由调用方处理。
加载完成后检查「未定义函数 / 未定义变量」告警：若加载结束后符号仍未定义，
说明运行期必崩（如 flet 内互相调用被解析成全局函数），直接抛错触发自动回滚。"
  (let ((*load-verbose* nil)
        (*load-print* nil)
        (suspects '())
        #+sbcl (sb-ext:*muffled-warnings* 'style-warning))
    (handler-bind
        ((warning (lambda (w)
                    (let ((s (princ-to-string w)))
                      (when (or (search "undefined function:" s :test #'char-equal)
                                (search "undefined variable:" s :test #'char-equal))
                        (push s suspects)))
                    (muffle-warning w))))
      (load pathname :external-format :utf-8))
    (let ((bad (remove-duplicates
                (remove nil (mapcar #'undefined-reference-problem-p suspects))
                :test #'equal)))
      (when bad
        (error "加载后发现未定义引用（运行到该分支必崩）: ~{~A~^；~}" bad))))
  t)

(defun hot-reload-health-report (&optional (n 20))
  "纯函数：聚合最近 N 条热重载事件，返回只读健康摘要。
字段：:total 总事件数、:failed 重载失败数、:failure-rate 失败率（0..1）、
:rollback-success 回滚成功数、:rollback-failed 回滚失败数、:top-files 失败文件 Top3。
只读 *hot-reload-timeline*，不写盘、不修改任何全局状态；时间线被改坏时不抛异常，退化为空摘要。"
  (let ((limit (if (and (integerp n) (plusp n)) n 20))
        (total 0) (failed 0) (rb-ok 0) (rb-fail 0)
        (counts (make-hash-table :test 'equal)))
    (dolist (e (hot-reload-timeline-report limit))
      ;; 事件可能被 eval_lisp 改成点对：length 抛错时该条直接跳过。
      (when (and (listp e) (ignore-errors (>= (length e) 3)))
        (let ((file (second e)) (result (third e)))
          (incf total)
          (when (and (stringp result) (string-equal result "reload-failed"))
            (incf failed)
            (when (stringp file)
              (setf (gethash file counts) (1+ (gethash file counts 0)))))
          (when (and (stringp result) (string-equal result "rollback-success"))
            (incf rb-ok))
          (when (and (stringp result) (string-equal result "rollback-failed"))
            (incf rb-fail)))))
    (let ((top nil))
      (maphash (lambda (k v) (when (>= v 1) (push (cons k v) top))) counts)
      ;; 次数相同时按文件名升序作平局裁决：哈希表遍历顺序不稳定，缺少平局规则时
      ;; 同一批事件多次聚合出的 Top3 顺序会漂移，影响离线对比与人工核对。
      (setf top (subseq (sort top
                              (lambda (a b)
                                (if (/= (cdr a) (cdr b))
                                    (> (cdr a) (cdr b))
                                    (string< (car a) (car b)))))
                        0 (min 3 (length top))))
      (list :total total
            :failed failed
            :failure-rate (if (plusp total) (/ failed total 1.0) 0.0)
            :rollback-success rb-ok
            :rollback-failed rb-fail
            :top-files top))))

;;; ── 快照、失败转储与回滚 ─────────────────────────────

(defun snapshot-lisp-source! (resolved pathname)
  "把磁盘上的当前版本登记为「上一个可用版本」快照。"
  (let ((content (safe-read-file-content pathname)))
    (when (stringp content)
      ;; 备份表可能被 eval_lisp 改成非哈希表：此处自愈重建而不是让 gethash 抛错，
      ;; 否则 seed-lisp-backups 的 ignore-errors 会静默吞掉，导致后续完全无快照可回滚。
      (unless (hash-table-p *lisp-file-backups*)
        (setf *lisp-file-backups* (make-hash-table :test 'equal)))
      (unless (hash-table-p *lisp-baseline-backups*)
        (setf *lisp-baseline-backups* (make-hash-table :test 'equal)))
      (setf (gethash resolved *lisp-file-backups*) content)
      (unless (gethash resolved *lisp-baseline-backups*)
        (setf (gethash resolved *lisp-baseline-backups*) content))))
  t)

(defun seed-lisp-backups ()
  "为尚未建立快照的核心模块从磁盘补一份初始快照（只补空缺，不覆盖已有）。"
  ;; 两张备份表可能被 eval_lisp 改成非哈希表：入口先自愈重建，
  ;; 否则下方 gethash 抛 type-error 会被 ignore-errors 静默吞掉，
  ;; 表现为「磁盘上有文件却一个快照都没建立」，回滚能力整体失效。
  (unless (hash-table-p *lisp-file-backups*)
    (setf *lisp-file-backups* (make-hash-table :test 'equal)))
  (unless (hash-table-p *lisp-baseline-backups*)
    (setf *lisp-baseline-backups* (make-hash-table :test 'equal)))
  (dolist (rel *core-lisp-files*)
    (ignore-errors
      (let* ((resolved (safe-resolve-lisp-path rel))
             (pathname (safe-native-lisp-pathname resolved)))
        (when (uiop:file-exists-p pathname)
          (when (null (gethash resolved *lisp-file-backups*))
            (snapshot-lisp-source! resolved pathname))
          (when (null (gethash resolved *lisp-baseline-backups*))
            (let ((c (safe-read-file-content pathname)))
              (when (stringp c)
                (setf (gethash resolved *lisp-baseline-backups*) c))))))))
  t)

;;; ── 核心模块冒烟自检（拦截 Load 成功但运行期必崩的修改） ──

(defvar *curl-compressed-support-cache* :unknown
  "缓存当前系统的 curl 是否支持 --compressed（编译了 libz/brotli/zstd）。")

(defun curl-supports-compressed-p ()
  "检测当前 curl 可执行文件是否支持 --compressed 参数。
返回 (values 支持-p 已确诊-p)：探测过程失败时返回 (values nil nil) 且缓存保持 :unknown 以便下次重试；
只有 curl --version 正常退出并给出明确结果时才视为确诊，避免把探测异常当成「确定不支持」而误回滚正确改动。"
  (when (eq *curl-compressed-support-cache* :unknown)
    (setf *curl-compressed-support-cache*
          (handler-case
              (let ((exe (if (fboundp 'curl-executable)
                             (funcall 'curl-executable)
                             #+win32 "curl.exe" #-win32 "curl")))
                (multiple-value-bind (stdout stderr code)
                    (uiop:run-program (list exe "--version")
                                      :output :string
                                      :error-output :string
                                      :ignore-error-status t)
                  (declare (ignore stderr))
                  (if (eql code 0)
                      (and (stringp stdout)
                           (or (search "libz" stdout :test #'char-equal)
                               (search "brotli" stdout :test #'char-equal)
                               (search "zstd" stdout :test #'char-equal))
                           t)
                      :unknown)))
            (error () :unknown))))
  (if (eq *curl-compressed-support-cache* :unknown)
      (values nil nil)
      (values *curl-compressed-support-cache* t)))

(defun smoke-test-reloaded-file (resolved disk-content)
  "在 load 成功后对关键模块执行轻量级运行期冒烟自检。
若发现会引起大脑失联（LLM 无法通信 / JSON 损坏 / 主循环符号丢失）的缺陷，直接抛错触发自动回滚。"
  (let ((norm (if (fboundp 'normalize-slashes) (normalize-slashes resolved) resolved)))
    (cond
      ;; 0. 回滚引擎自检：整个自愈机制的地基。重载后的 reload-engine.lisp 若缺失
      ;;    回滚/记录核心函数，或纯粹的未定义引用判定被改坏，后续任何热重载失败
      ;;    都无法自愈，因此加载通过后必须立即自检，失败则回滚到旧引擎。
      ((search "reload-engine.lisp" norm :test #'char-equal)
       (dolist (sym '(hot-reload-lisp-file load-lisp-file-quietly
                      rollback-lisp-file rollback-unverified-lisp-files
                      rollback-all-to-baseline handle-reload-failure
                      record-lisp-reload-error drain-lisp-reload-errors
                      unverified-lisp-backups-p commit-verified-lisp-backups
                      save-failed-lisp-source
                      check-and-hot-reload-modified-files
                      hot-reload-timeline-report
                      safe-resolve-lisp-path safe-native-lisp-pathname
                      safe-write-file-content safe-read-file-content
                      record-hot-reload-event snapshot-lisp-source!
                      seed-lisp-backups rollback-attribution-card
                      rollback-attribution-board rollback-attribution-board-report
                      rollback-attribution-board-selftest rollback-drill-sandbox
                      rollback-drill-sandbox-selftest
                      lisp-source-parses-p preview-reload-impact
                      safe-ui-tag smoke-test-reloaded-file
                      undefined-reference-problem-p))
         (unless (fboundp sym)
           (error "冒烟自检失败: reload-engine.lisp 重载后缺失核心函数 ~A" sym)))
       ;; 未定义引用判定自检：它是「加载成功但运行必崩」的唯一拦截器，也是自动回滚的
       ;; 触发地基。判定被改成恒返回 NIL 时，坏改动会被静默放行，因此这里做三项取样：
       ;; 缺失函数必报、缺失变量必报、无关告警不得误报。
       (let ((fn-miss (funcall 'undefined-reference-problem-p
                               "undefined function: myagent-reload-selftest-absent-fn"))
             (var-miss (funcall 'undefined-reference-problem-p
                                "undefined variable: myagent-reload-selftest-absent-var"))
             (unrelated (funcall 'undefined-reference-problem-p
                                 "just a style warning about redefinition")))
         (unless (and (stringp fn-miss) (stringp var-miss) (null unrelated))
           (error "冒烟自检失败: 未定义引用判定失效（函数/变量缺失未报错，或无关告警被误报）")))

       ;; 健康摘要自检：只读聚合必须可用，且同一时间线连续两次调用结果一致（纯函数、不改状态）。
       (let ((h1 (funcall 'hot-reload-health-report 5))
             (h2 (funcall 'hot-reload-health-report 5)))
         (unless (and (listp h1)
                      (eql (getf h1 :total) (getf h2 :total))
                      (numberp (getf h1 :failure-rate)))
           (error "冒烟自检失败: 热重载健康摘要不可用或两次调用不一致")))
       ;; 快照盘点自检：只读报告必须可用且同一状态两次调用一致，防止回滚就绪度观测被静默改坏。
       (let ((s1 (funcall 'lisp-backup-snapshot-report))
             (s2 (funcall 'lisp-backup-snapshot-report)))
         (unless (and (listp s1)
                      (equal (getf s1 :main) (getf s2 :main))
                      (integerp (getf (getf s1 :unverified) :count)))
           (error "冒烟自检失败: 备份快照盘点报告不可用或两次调用不一致"))
         ;; 盘点不变量自检：每张表必须满足 count = in-sync + drift。若比对异常被整体
         ;; 跳过，count 会增加而 in-sync/drift 都不增，回滚就绪度被静默低估，
         ;; 因而在此逐表断言，避免观测能力被改坏后仍放行。
         (dolist (key '(:main :baseline :unverified))
           (let* ((tbl (getf s1 key))
                  (count (and (listp tbl) (getf tbl :count)))
                  (in-sync (and (listp tbl) (getf tbl :in-sync)))
                  (drift (and (listp tbl) (getf tbl :drift))))
             (unless (and (integerp count) (integerp in-sync) (integerp drift)
                          (= count (+ in-sync drift)))
               (error "冒烟自检失败: 备份快照盘点不变量被破坏（~A 表 count 不等于 in-sync+drift）" key)))))
       ;; 回滚归因看板自测：回滚是否成功完全依赖回读哈希比对与首个差异行取证，
       ;; 聚合逻辑被改坏会静默给出误导性成功率，因此在重载时强制跑一次只读自测。
       (unless (ignore-errors (funcall 'rollback-attribution-board-selftest))
         (error "冒烟自检失败: 回滚归因看板自测未通过（成功率/差异行统计不可信）"))
       ;; 回滚演练沙盘自测：回滚前必须在内存中预演磁盘回读哈希与内存占位，
       ;; 若沙盘被改坏会静默给出错误的风险点，因此在重载时强制跑一次只读自测。
       (unless (ignore-errors (funcall 'rollback-drill-sandbox-selftest))
         (error "冒烟自检失败: 回滚演练沙盘自测未通过（磁盘回读/内存占位预演不可信）"))
       ;; 只读影响面分析自检：符号级 diff 是「改动前预演」的唯一观测手段，
       ;; 缺失或被改坏会静默返回空报告，误导后续改动决策，必须可自测。
       (dolist (sym '(lisp-source-defined-symbols lisp-source-impact-report
                      scan-symbol-references))
         (unless (fboundp sym)
           (error "冒烟自检失败: reload-engine.lisp 重载后缺失影响面分析函数 ~A" sym)))
       (let ((report (ignore-errors
                       (funcall 'lisp-source-impact-report
                                "(defun keep-me () nil) (defun drop-me () nil)"
                                "(defun keep-me () nil) (defun add-me () nil)"))))
         (unless (and (listp report)
                      (equal (getf report :added) '("ADD-ME"))
                      (equal (getf report :removed) '("DROP-ME"))
                      (equal (getf report :kept) '("KEEP-ME")))
           (error "冒烟自检失败: 影响面 diff 结果异常（~A）" report)))
       (when (funcall 'lisp-source-defined-symbols nil)
         (error "冒烟自检失败: 影响面分析对非字符串输入未返回 NIL"))
       ;; 解析状态探针：括号不完整的半成品源码必须被标记为不可解析，
       ;; 否则影响面 diff 会把「读不出来的文件」误报成「删除了全部定义」。
       (let ((broken (ignore-errors
                       (funcall 'lisp-source-impact-report
                                "(defun keep-me () nil)"
                                "(defun keep-me () nil"))))
         (unless (and (listp broken)
                      (equal (getf broken :parsed) '(t nil)))
           (error "冒烟自检失败: 影响面分析未标记不可解析源码（~A）" broken)))
       ;; 纯函数探针：不触碰全局状态，避免自检本身制造副作用。
       (when (funcall 'undefined-reference-problem-p "干净的消息不含引用告警")
         (error "冒烟自检失败: 无告警消息被误判为未定义引用"))
       (when (funcall 'undefined-reference-problem-p nil)
         (error "冒烟自检失败: 非字符串输入未被安全忽略"))
       ;; 假阳性探针：告警里提到的符号若其实已定义（如内置 CAR），不应判为未定义引用；
       ;; 否则任何含 "undefined function:" 字样但符号已存在的提示都会触发误回滚。
       (when (funcall 'undefined-reference-problem-p "undefined function: CAR")
         (error "冒烟自检失败: 已定义符号被误判为未定义引用（会触发误回滚）"))
       (unless (ignore-errors
                 (stringp (funcall 'undefined-reference-problem-p
                                   (format nil "undefined function: ~A" (gensym)))))
         (error "冒烟自检失败: 未定义函数告警未被识别（自愈判定已失效）")))

      ;; 1. LLM 客户端自检：符号完整性 + curl 参数兼容性
      ((search "llm-client.lisp" norm :test #'char-equal)
       ;; 每次重载 llm-client 都重新探测 curl 特性，避免首次探测失败（nil）被永久缓存，
       ;; 导致用户升级 curl 后仍被误判为不支持 --compressed。
       (setf *curl-compressed-support-cache* :unknown)
       (dolist (sym '(chat-with-tools http-post-json send-deepseek-request send-deepseek-request-stream))
         (unless (fboundp sym)
           (error "冒烟自检失败: llm-client.lisp 重载后缺失核心函数 ~A" sym)))
       (when (and (stringp disk-content)
                  (search "--compressed" disk-content :test #'char-equal)
                  (multiple-value-bind (supported definitive)
                      (curl-supports-compressed-p)
                    (and definitive (not supported))))
         (error "冒烟自检失败: 当前系统 curl (libcurl) 未编译 libz/brotli/zstd 特性，不支持 --compressed 参数（运行期会导致 curl exit 2 并使 Agent 失联）")))

      ;; 2. JSON 模块自检：编码与解码闭环
      ((search "json.lisp" norm :test #'char-equal)
       (dolist (sym '(jobj jget json-encode json-decode))
         (unless (fboundp sym)
           (error "冒烟自检失败: json.lisp 重载后缺失核心函数 ~A" sym)))
       (let* ((sample (funcall 'jobj "ok" t "num" 42 "txt" "test"))
              (enc (funcall 'json-encode sample))
              (dec (funcall 'json-decode enc)))
         (unless (and (hash-table-p dec)
                      (eql (funcall 'jget dec "num") 42)
                      (equal (funcall 'jget dec "txt") "test"))
           (error "冒烟自检失败: json-encode / json-decode 往返自检结果异常")))
         ;; 循环引用熔断回归：自引用 hash-table 必须触发深度上限而非栈溢出。
         (let ((cyclic (make-hash-table :test 'equal)))
           (setf (gethash "self" cyclic) cyclic)
           (when (ignore-errors (funcall 'json-encode cyclic) t)
             (error "冒烟自检失败: 自引用 hash-table 未触发深度熔断"))))

      ;; 3. 路径工具自检：resolve-path / native-file-pathname 是整个引擎的路径地基
      ((search "file-utils.lisp" norm :test #'char-equal)
       (dolist (sym '(resolve-path native-file-pathname))
         (unless (fboundp sym)
           (error "冒烟自检失败: file-utils.lisp 重载后缺失核心函数 ~A" sym)))
       (let ((probe (ignore-errors (funcall 'resolve-path "lisp/reload-engine.lisp"))))
         (unless (and (stringp probe) (plusp (length probe)))
           (error "冒烟自检失败: resolve-path 对已知文件返回异常（~A）" probe)))
        ;; 记忆隔离自检：自省记忆目录必须与主进程记忆目录物理分离，
        ;; 一旦合并，两边经验会互相污染且难以回溯。
        (unless (fboundp 'myagent-self-iteration-memory-dir)
          (error "冒烟自检失败: file-utils.lisp 重载后缺失 myagent-self-iteration-memory-dir"))
        (unless (fboundp 'myagent-memory-dir)
          (error "冒烟自检失败: file-utils.lisp 重载后缺失 myagent-memory-dir（主进程记忆目录无法解析，隔离自检不可信）"))
        (let* ((self-dir (funcall 'myagent-self-iteration-memory-dir))
               (main-dir (funcall 'myagent-memory-dir))
               (norm (lambda (s)
                       (and (stringp s)
                            (string-right-trim (list #\/ (code-char 92)) s))))
               (self-n (funcall norm self-dir))
               (main-n (funcall norm main-dir)))
          ;; 仅判字符串不等会漏掉「自省目录嵌套在主记忆目录内」的回归：
          ;; 两边字符串不同但物理上并未隔离，必须同时拒绝互为前缀。
          (labels ((prefix-p (a b)
                     (and (plusp (length a))
                          (<= (length a) (length b))
                          (string-equal a (subseq b 0 (length a)))
                          (or (= (length a) (length b))
                              (member (char b (length a))
                                      (list #\/ (code-char 92)))))))
            (unless (and self-n main-n
                         (string/= self-n main-n)
                         (not (prefix-p self-n main-n))
                         (not (prefix-p main-n self-n)))
              (error "冒烟自检失败: 自省记忆目录与主进程记忆目录未隔离（~A / ~A）"
                     self-dir main-dir)))))

      ;; 4. Agent 主循环与工具表自检
      ((search "agent-loop.lisp" norm :test #'char-equal)
       (dolist (sym '(run-agent execute-tool-use-block))
         (unless (fboundp sym)
           (error "冒烟自检失败: agent-loop.lisp 重载后缺失核心函数 ~A" sym)))
       ;; 跨轮任务基准自检：基准必须来自用户亲手输入的历史消息，
       ;; 绝不能落在 agent 循环内的 tool_result 或注入的环境上下文上。
       (dolist (sym '(continuation-phrase-p task-anchor-resolve enrich-user-input
                      history-user-anchor strip-injected-wrappers
                      user-message-own-text task-interrupted-note))
         (unless (fboundp sym)
           (error "冒烟自检失败: agent-loop.lisp 重载后缺失跨轮基准函数 ~A" sym)))
       (unless (and (funcall 'continuation-phrase-p "继续")
                    (funcall 'continuation-phrase-p "继续吧")
                    (not (funcall 'continuation-phrase-p "继续优化上下文压缩"))
                    (not (funcall 'continuation-phrase-p "帮我看看日志")))
         (error "冒烟自检失败: 继续短语判定异常（带新诉求的短指令不应判为纯继续）"))
       (let* ((env-text (format nil "<system-reminder>~%## 当前环境~%</system-reminder>"))
              (wrapped (format nil "~A~%~%---~%~%把自省强度显示修好" env-text))
              (user-msg (funcall 'jobj "role" "user" "content"
                                 (list (funcall 'jobj "type" "text"
                                                "text" wrapped))))
              (tool-msg (funcall 'jobj "role" "user" "content"
                                 (list (funcall 'jobj "type" "tool_result"
                                                "tool_use_id" "x"
                                                "content" "ok"))))
              (history (list user-msg tool-msg))
              (saved-anchor (and (boundp '*task-anchor*)
                                 (symbol-value '*task-anchor*)))
              (saved-state (and (boundp '*task-interrupted-state*)
                                (symbol-value '*task-interrupted-state*)))
              (saved-color-cache (and (boundp '*ui-color-cache*)
                                      (symbol-value '*ui-color-cache*)))
              (saved-color-source (and (boundp '*ui-color-cached-source*)
                                       (symbol-value '*ui-color-cached-source*)))
              (saved-color-last (and (boundp '*ui-color-last-source*)
                                     (symbol-value '*ui-color-last-source*))))
         (unwind-protect
              (let ((*standard-output* (make-broadcast-stream)))
                (when (boundp '*ui-color-cache*)
                  (setf (symbol-value '*ui-color-cache*) :unknown))
                (setf (symbol-value '*task-anchor*) nil
                      (symbol-value '*task-interrupted-state*) nil)
                (unless (equal (funcall 'history-user-anchor history)
                               "把自省强度显示修好")
                  (error "冒烟自检失败: 跨轮基准未取到用户原文（注入内容未剥离）：~A"
                         (funcall 'history-user-anchor history)))
                (unless (null (funcall 'user-message-own-text tool-msg))
                  (error "冒烟自检失败: tool_result 消息不应被当作任务基准"))
                (multiple-value-bind (anchor continued)
                    (funcall 'task-anchor-resolve "继续" history)
                  (unless (and continued (equal anchor "把自省强度显示修好"))
                    (error "冒烟自检失败: 继续未锚定历史诉求（anchor=~A continued=~A）"
                           anchor continued)))
                (let ((txt (funcall 'enrich-user-input "继续" "ENV" history)))
                  (unless (and (stringp txt)
                               (search "本轮任务基准" txt)
                               (search "把自省强度显示修好" txt))
                    (error "冒烟自检失败: 继续类指令未注入任务基准提醒")))
                ;; 防回归：冒烟自检在 make-broadcast-stream 下调用 ui-dim 不得把 *ui-color-cache*
                ;; 永久污染为 NIL (:noninteractive)，否则启动后 CLI 横幅与蓝鲸像素画全部丢失颜色。
                (when (and (boundp '*ui-color-cache*)
                           (null (symbol-value '*ui-color-cache*)))
                  (error "冒烟自检失败: broadcast-stream 自检把全局 *ui-color-cache* 污染为 NIL"))
                (setf (symbol-value '*task-interrupted-state*)
                      (list :anchor "原始诉求" :turns 5 :tool-calls 7))
                (let ((txt (funcall 'enrich-user-input "换个方向" "ENV" nil)))
                  (unless (and (stringp txt)
                               (search "上次任务被中断" txt)
                               (search "5 轮" txt)
                               (search "7 次工具调用" txt))
                    (error "冒烟自检失败: 中断后新输入未注入中断现场提醒")))
                (unless (null (symbol-value '*task-interrupted-state*))
                  (error "冒烟自检失败: 中断现场应被消费一次后清空")))
           (setf (symbol-value '*task-anchor*) saved-anchor
                 (symbol-value '*task-interrupted-state*) saved-state)
           (when (boundp '*ui-color-cache*)
             (setf (symbol-value '*ui-color-cache*) saved-color-cache))
           (when (boundp '*ui-color-cached-source*)
             (setf (symbol-value '*ui-color-cached-source*) saved-color-source))
           (when (boundp '*ui-color-last-source*)
             (setf (symbol-value '*ui-color-last-source*) saved-color-last)))))

      ((search "tools.lisp" norm :test #'char-equal)
       (dolist (sym '(execute-tool get-all-tool-definitions register-tool))
         (unless (fboundp sym)
           (error "冒烟自检失败: tools.lisp 重载后缺失核心函数 ~A" sym))))

       ;; 5. 输入层自检：粘贴吸收判定必须区分「同一次粘贴被拆成多批」与「先打字再粘贴」。
       ;;    后者若被误判，用户已输入的前缀会被并进粘贴块、与前文粘成一段（历史回归点）。
       ((search "cli.lisp" norm :test #'char-equal)
        (unless (fboundp 'paste-absorb-typed-p)
          (error "冒烟自检失败: cli.lisp 重载后缺失 paste-absorb-typed-p（粘贴前缀判定）"))
        (unless (funcall 'paste-absorb-typed-p 20 nil nil 5 (lambda () t))
          (error "冒烟自检失败: 同一次粘贴被拆批时应吸收 typed 前缀，实际判定为否"))
        (when (funcall 'paste-absorb-typed-p 20 nil nil 500 (lambda () t))
          (error "冒烟自检失败: 先打字再粘贴（间隔 500ms）不应吸收前缀，判定却为是（会把前面的输入合并进粘贴块）"))
        ;; 横幅像素画契约自检：防止修改 Lain / 蓝鲸像素网格时漏行、漏列或混入未定义调色板字符。
        (unless (and (fboundp 'banner-pixel-grid-valid-p)
                     (boundp '*banner-lain-grid*)
                     (boundp '*banner-lain-palette*)
                     (boundp '*banner-whale-grid*)
                     (boundp '*banner-whale-palette*)
                     (funcall 'banner-pixel-grid-valid-p
                              (symbol-value '*banner-lain-grid*)
                              (symbol-value '*banner-lain-palette*))
                     (funcall 'banner-pixel-grid-valid-p
                              (symbol-value '*banner-whale-grid*)
                              (symbol-value '*banner-whale-palette*)))
          (error "冒烟自检失败: CLI 横幅像素画网格或调色板契约校验未通过（网格非矩形、行数非偶数或色表映射不一致）"))
        ;; 空会话自检：首次启动与 /clear 后 *session-history* 为空，
        ;; ctx-status-render 返回 NIL。历史上该状态下整行状态栏（含右侧自省灯）
        ;; 被整体丢弃，用户看不到自省状态；现在必须退化为一条只含状态灯的行。
        (when (and (fboundp 'cli-status-line-with-indicator)
                   (fboundp 'self-iteration-indicator))
          (let ((indicator-line
                  (ignore-errors (funcall 'cli-status-line-with-indicator nil))))
            (unless (and (stringp indicator-line)
                         (plusp (length indicator-line))
                         (search "自省" indicator-line))
              (error "冒烟自检失败: 空会话下状态栏未渲染自省状态灯（首次启动或 /clear 后右侧看不到自省）")))))

       ;; 6. 自省路线图自检：文档里的格式示例行必须被排除，真实条目必须被识别
       ((search "self-iteration.lisp" norm :test #'char-equal)
        (unless (fboundp 'self-iteration-roadmap-parse)
          (error "冒烟自检失败: self-iteration.lisp 重载后缺失 self-iteration-roadmap-parse"))
        ;; 自省提示必须是一句话概述：单行、限长、包含做了什么；
        ;; 历史上提示是多段拼接，CLI 上刷成多行，用户无法一眼看出这轮干了什么。
        (unless (and (fboundp 'self-iteration-format-notice)
                     (fboundp 'self-iteration-flush-notices)
                     (fboundp 'self-iteration-notice-action-text))
          (error "冒烟自检失败: self-iteration.lisp 重载后缺失自省提示函数"))
        (let* ((parsed (list :action "edit" :finding "修复提示过长"
                             :summary "修复提示过长"
                             :category "ux" :priority "low"))
               (notice (funcall 'self-iteration-format-notice
                                parsed "已合并 lisp/self-iteration.lisp（建议摘要很长很长）"))
               (legacy (funcall 'self-iteration-format-notice
                                parsed "已合并 notes/roadmap.md, lisp/tools.lisp"))
               (plain (funcall 'self-iteration-format-notice
                               (list :finding "暂无明显改进点") nil)))
          ;; 提示只说明做了什么：不出现「已合并」前缀，也不出现文件名清单。
          (unless (and (stringp notice)
                       (plusp (length notice))
                       (null (find #\Newline notice))
                       (null (find #\Return notice))
                       (<= (length notice) 120)
                       (search "建议摘要很长很长" notice)
                       (not (search "（" notice))
                       (not (search "已合并" notice))
                       (not (search "lisp" notice)))
            (error "冒烟自检失败: 自省提示应只说明做了什么（~A）" notice))
          (unless (and (stringp legacy)
                       (search "已修改代码" legacy)
                       (not (search "已合并" legacy)))
            (error "冒烟自检失败: 只有文件清单的旧描述应退化为已修改代码（~A）" legacy))
          (unless (and (stringp plain)
                       (search "仅分析" plain)
                       (null (find #\Newline plain)))
            (error "冒烟自检失败: 无改动时提示应为一句话（~A）" plain)))
        ;; 强度一致性自检：历史上出现过「状态显示高档、实际参数是中档」的漂移
        ;; （影子模块用 defparameter 覆盖了 merge-idle）。这里先按档位修复再断言，
        ;; 既拦回归，也不会因为用户手工改过某个变量而永久卡死重载。
        (unless (fboundp 'self-iteration-repair-intensity)
          (error "冒烟自检失败: self-iteration.lisp 重载后缺失 self-iteration-repair-intensity"))
        (ignore-errors (funcall 'self-iteration-repair-intensity))
        (let ((drift (ignore-errors (funcall 'self-iteration-intensity-drift))))
          (when drift
            (error "冒烟自检失败: 强度档位与生效参数不一致（~A）" drift)))
        ;; 记忆隔离自检：自省只读写自己的记忆目录，且记忆名不允许路径穿越。
        (unless (fboundp 'self-iteration-memory-dir)
          (error "冒烟自检失败: self-iteration.lisp 重载后缺失 self-iteration-memory-dir"))
        (when (fboundp 'myagent-memory-dir)
          (let ((self-dir (funcall 'self-iteration-memory-dir))
                (main-dir (funcall 'myagent-memory-dir)))
            (unless (and (stringp self-dir) (stringp main-dir)
                         (string/= self-dir main-dir))
              (error "冒烟自检失败: 自省记忆目录与主进程记忆目录未隔离（~A / ~A）"
                     self-dir main-dir))))
        (unless (and (funcall 'self-iteration-memory-name-safe-p "ok-name")
                     (not (funcall 'self-iteration-memory-name-safe-p "../x"))
                     (not (funcall 'self-iteration-memory-name-safe-p "a/b"))
                     (not (funcall 'self-iteration-memory-name-safe-p nil)))
          (error "冒烟自检失败: 自省记忆名称安全校验未拦截路径穿越"))
        (let* ((sample (format nil "- [状态][优先级] 条目 | 验收：示例~%- [待评估][P0] 真实条目 | 验收：可测~%- [已完成][P1] 已完成条目 | 验收：已测"))
               (items (funcall 'self-iteration-roadmap-parse sample)))
          (unless (and (= (length items) 2)
                       (equal (first (first items)) "待评估")
                       (equal (second (second items)) "P1"))
            (error "冒烟自检失败: 路线图解析异常（应识别 2 条真实条目并排除示例行），实际 ~A" items)))
        ;; 7. 自省结论 JSON 提取自检：这是每轮自省唯一的解析入口，
        ;;    一旦退化（例如无法剥离 Markdown 围栏、被字符串内的花括号误导），
        ;;    所有自省都会静默失败为「模型未返回有效 JSON」，且原因被误导为模型问题。
        (unless (fboundp 'self-iteration-extract-json)
          (error "冒烟自检失败: self-iteration.lisp 重载后缺失 self-iteration-extract-json"))
        (let ((fenced (funcall 'self-iteration-extract-json
                               (format nil "```json~%{\"action\":\"none\"}~%```")))
              (tricky (funcall 'self-iteration-extract-json
                               "pre {\"a\":\"}\",\"b\":2} post")))
          (unless (and (hash-table-p fenced)
                       (equal (funcall 'jget fenced "action") "none")
                       (hash-table-p tricky)
                       (eql (funcall 'jget tricky "b") 2))
            (error "冒烟自检失败: JSON 提取器未正确剥离围栏或未处理字符串内花括号")))
        ;; 10. 失败分类自检：外部阻塞类与内容类必须分开，且各自有冷却策略。
        ;;     只调用纯函数，不触发任何请求或状态变更。
        (unless (fboundp 'self-iteration-classify-failure)
          (error "冒烟自检失败: self-iteration.lisp 重载后缺失 self-iteration-classify-failure"))
        (dolist (item (list (cons "curl exit 28: Operation timed out" :network)
                            (cons "HTTP 429 rate limit exceeded" :quota)
                            (cons "HTTP 401 unauthorized" :auth)
                            (cons "HTTP 503 service unavailable" :server)
                            (cons "模型未返回有效 JSON" :json)
                            (cons "edits 数量超出限制或格式无效" :input)
                            (cons "READ error during LOAD" :code)
                            (cons "无法归因的异常" :unknown)))
          (let ((want (cdr item))
                (got (funcall 'self-iteration-classify-failure (car item))))
            (unless (eq want got)
              (error "冒烟自检失败: 失败分类错误（~A 应判为 ~A，实际 ~A）"
                     (car item) want got))))
        (dolist (kind '(:quota :auth :network :server :json :input :code :unknown))
          (let ((policy (funcall 'self-iteration-failure-policy kind)))
            (unless (and (integerp (getf policy :cooldown))
                         (plusp (getf policy :cooldown))
                         (integerp (getf policy :max-failures))
                         (plusp (getf policy :max-failures)))
              (error "冒烟自检失败: 失败类型 ~A 缺少可用冷却策略" kind))))
        (unless (and (= 1 (getf (funcall 'self-iteration-failure-policy :quota) :max-failures))
                     (>= (getf (funcall 'self-iteration-failure-policy :quota) :cooldown) 1800))
          (error "冒烟自检失败: 配额失败应首错即进入长冷却"))

        ;; 8. 探索轮 / 巡检轮切换自检：next-inspection-target 必须只读，
        ;;    模式只能由 begin-cycle! 翻转，否则渲染 facts 或查看状态就会打乱节奏。
        (unless (fboundp 'self-iteration-begin-cycle!)
          (error "冒烟自检失败: self-iteration.lisp 重载后缺失 self-iteration-begin-cycle!"))
        ;; 9. 解析失败纠偏重试自检：只测构造与判定逻辑，不发网络请求；
        ;;    仅当影子模块已加载时校验（冷启动顺序为先 self-iteration 后 shadow，
        ;;    那时影子函数尚未定义，不能据此判定失败）。
        (when (fboundp 'self-iteration-shadow-consult)
          (unless (and (fboundp 'self-iteration-shadow-json-repair-prompt)
                       (fboundp 'self-iteration-shadow-json-retry-due-p)
                       (fboundp 'self-iteration-shadow-json-retry)
                       (fboundp 'self-iteration-shadow-consult-with-retry)
                       (fboundp 'self-iteration-shadow-classify-json-failure))
            (error "冒烟自检失败: self-iteration-shadow.lisp 重载后缺失纠偏重试函数"))
          (let ((prompt (funcall 'self-iteration-shadow-json-repair-prompt "not json at all")))
            (unless (and (stringp prompt)
                         (search "JSON" prompt)
                         (search "not json at all" prompt))
              (error "冒烟自检失败: 纠偏提示未包含 JSON 要求或原始输出摘要")))
          (when (funcall 'self-iteration-shadow-json-retry-due-p nil "   ")
            (error "冒烟自检失败: 空白回答不应触发纠偏重试（会白耗一次请求）"))
          (when (funcall 'self-iteration-shadow-json-retry-due-p nil "")
            (error "冒烟自检失败: 空字符串不应触发纠偏重试"))
          ;; 失败原因必须可区分：空响应（疑似配额/网络）与格式错误（值得纠偏）不能混为一谈
          (let ((empty-reason (funcall 'self-iteration-shadow-classify-json-failure "  "))
                (bad-reason (funcall 'self-iteration-shadow-classify-json-failure "not json")))
            (unless (and (stringp empty-reason)
                         (stringp bad-reason)
                         (string/= empty-reason bad-reason)
                         (search "空响应" empty-reason)
                         (search "无法解析" bad-reason))
              (error "冒烟自检失败: 失败原因分类未区分空响应与格式错误")))
          (unless (funcall 'self-iteration-shadow-json-retry-due-p nil "not json")
            (error "冒烟自检失败: 解析失败且有非空回答时应触发纠偏重试"))
          (when (funcall 'self-iteration-shadow-json-retry-due-p
                         (funcall 'jobj "action" "none") "x")
            (error "冒烟自检失败: 已成功解析时不应触发纠偏重试")))

        (let ((saved (and (boundp '*self-iteration-frontier-mode*)
                          *self-iteration-frontier-mode*)))
          (unwind-protect
               (progn
                 (setf *self-iteration-frontier-mode* nil)
                 (funcall 'self-iteration-next-inspection-target)
                 (funcall 'self-iteration-next-inspection-target)
                 (unless (null *self-iteration-frontier-mode*)
                   (error "冒烟自检失败: next-inspection-target 不应翻转探索/巡检模式"))
                 (unless (funcall 'self-iteration-begin-cycle!)
                   (error "冒烟自检失败: begin-cycle! 未切到探索轮"))
                 (when (funcall 'self-iteration-begin-cycle!)
                   (error "冒烟自检失败: begin-cycle! 第二次调用未切回巡检轮"))
                 ;; 巡检轮与探索轮的 facts 权重必须真正不同，否则两轮节奏形同虚设
                 (let ((inspect-sec (funcall 'self-iteration-roadmap-section)))
                   (when (and (stringp inspect-sec)
                              (search "本轮最高权重" inspect-sec))
                     (error "冒烟自检失败: 巡检轮不应把路线图项标为最高权重")))
                 (funcall 'self-iteration-begin-cycle!)
                 (let ((explore-sec (funcall 'self-iteration-roadmap-section))
                       (has-pending (and (fboundp 'self-iteration-roadmap-pending-sorted)
                                         (ignore-errors
                                           (funcall 'self-iteration-roadmap-pending-sorted)))))
                   ;; 路线图没有待评估项时，探索轮本就不输出候选标题，不能据此判定失败；
                   ;; 只在确实存在候选时校验权重标记，避免自检假阳性阻塞自省模块重载。
                   (when (and has-pending
                              (stringp explore-sec)
                              (null (search "本轮最高权重" explore-sec)))
                     (error "冒烟自检失败: 探索轮未把路线图项标为最高权重")))
                 )
            (setf *self-iteration-frontier-mode* saved))))))
  t)

;;; ── 两阶段事务确认与运行期崩溃自动回滚 ───────────────

(defun unverified-lisp-backups-p ()
  "是否存在本轮热重载过、但尚未经过下一轮 LLM 通信验证的 .lisp 文件。"
  (and (hash-table-p *lisp-unverified-backups*)
       (plusp (hash-table-count *lisp-unverified-backups*))))

(defun commit-verified-lisp-backups ()
  "当 LLM 请求成功返回后调用：确认本轮热重载的所有代码均未破坏核心通信链路，清空待验证表。"
  (when (hash-table-p *lisp-unverified-backups*)
    (clrhash *lisp-unverified-backups*))
  t)

(defun rollback-unverified-lisp-files (&optional runtime-condition)
  "当 LLM 请求或主循环在运行期抛出异常时调用：
将所有尚未通过通信验证的 .lisp 文件自动回滚到改动前的可用版本，并把错误注入待通知队列。
返回 (values 已回滚文件列表 汇总消息)。"
  (let ((rolled nil)
        (details nil)
        (err-str (if runtime-condition (princ-to-string runtime-condition) "未知运行期错误")))
    (when (unverified-lisp-backups-p)
      (let ((entries nil))
        (maphash (lambda (k v) (push (cons k v) entries)) *lisp-unverified-backups*)
        (clrhash *lisp-unverified-backups*)
        (dolist (pair entries)
          (let* ((resolved (car pair))
                 (good-src (cdr pair))
                 (pathname (safe-native-lisp-pathname resolved))
                 (bad-src (safe-read-file-content pathname))
                 ;; 绑定另存结果：只有真的写盘成功，才在汇总消息里声称「已另存」
                 (failed-path (ignore-errors (save-failed-lisp-source resolved bad-src))))
            (multiple-value-bind (disk-ok mem-ok notes)
                (rollback-lisp-file resolved pathname good-src)
              (declare (ignore notes))
              ;; 回滚失败（磁盘或内存任一未恢复）时必须把快照重新登记回待验证表：
              ;; 否则一次失败的回滚会永久丢掉「改动前可用版本」，后续运行期再崩溃就再无自动恢复机会。
              ;; 本分支处于异常处理路径，仍需 hash-table-p 兜底以免旧表被改坏时抛错打断 Agent Loop。
              (unless (and disk-ok mem-ok)
                (when (hash-table-p *lisp-unverified-backups*)
                  (setf (gethash resolved *lisp-unverified-backups*) good-src))
                (push (format nil "- ~A（回滚未成功：磁盘~:[未恢复~;已恢复~]，内存~:[未恢复~;已恢复~]；快照已重新登记，可重试）"
                              resolved disk-ok mem-ok)
                      details)
                (record-hot-reload-event resolved "rollback-failed"
                                         (format nil "磁盘~:[未恢复~;已恢复~] 内存~:[未恢复~;已恢复~]"
                                                 disk-ok mem-ok)))
              (when (and disk-ok mem-ok)
                (when (hash-table-p *lisp-file-backups*)
                  (setf (gethash resolved *lisp-file-backups*) good-src))
                (when (hash-table-p *loaded-file-mtimes*)
                  (setf (gethash resolved *loaded-file-mtimes*)
                        (or (ignore-errors (file-write-date pathname))
                            (get-universal-time))))
                (record-hot-reload-event resolved "rollback-success" nil)
                (push resolved rolled)
                (push (format nil "- ~A（已回滚到改动前的可用快照~A）"
                              resolved
                              (if failed-path
                                  (format nil "，失败版本另存为 ~A" failed-path)
                                  "，失败版本未能另存（读取或写入失败）"))
                      details)))))))
    (let ((summary
            (format nil "[失败] 核心模块热重载后触发运行期异常（已自动回滚自愈，任务继续）~%运行期错误: ~A~%文件回滚明细:~%~{~A~%~}-> 你刚才对上述 Lisp 核心文件的修改虽然通过了编译，但在下一轮运行期（如发起 HTTP 请求或主循环调用）时直接报错。系统已自动回滚到修改前的可用版本，请分析上述运行期错误原因后再重新修改。"
                    err-str (reverse details))))
      (when rolled
        (record-lisp-reload-error summary)
        (format *error-output* "~%  ~A 检测到热重载后运行期崩溃: ~A~%      已自动回滚 ~D 个文件并恢复通信: ~{~A~^, ~}~%"
                (safe-ui-tag "自愈" :warn) err-str (length rolled) (nreverse (copy-list rolled))))
      (values (nreverse rolled)
              (if rolled
                  summary
                  (format nil "[提示] 运行期异常已捕获，但本次没有文件成功回滚（可能没有未验证的热重载文件，或回滚失败），请直接分析该错误原因；不要假设磁盘代码已恢复到旧版本。~%运行期错误: ~A~A" err-str (if details (format nil "~%文件回滚明细:~%~{~A~%~}" (reverse details)) "")))))))

(defun rollback-all-to-baseline ()
  "紧急兜底：将所有核心模块恢复到进程启动时的黄金快照（供 /rollback baseline 或严重故障使用）。"
  (let ((restored nil))
    ;; 本函数是「严重故障」时的终极兜底，此刻全局表最可能已被 eval_lisp 改成
    ;; 非哈希表：maphash / gethash / clrhash 直接调用会抛 type-error 中断自愈，
    ;; 违背「回滚路径绝不抛异常」契约，因此逐表做类型兜底。
    (let ((baselines (if (hash-table-p *lisp-baseline-backups*)
                         *lisp-baseline-backups*
                         (make-hash-table :test 'equal))))
      (maphash (lambda (resolved baseline-src)
                 (let ((pathname (safe-native-lisp-pathname resolved)))
                   (multiple-value-bind (disk-ok mem-ok)
                       (rollback-lisp-file resolved pathname baseline-src)
                     (when (and disk-ok mem-ok)
                       (when (hash-table-p *lisp-file-backups*)
                         (setf (gethash resolved *lisp-file-backups*) baseline-src))
                       (when (hash-table-p *loaded-file-mtimes*)
                         (setf (gethash resolved *loaded-file-mtimes*)
                               (or (ignore-errors (file-write-date pathname))
                                   (get-universal-time))))
                       (push resolved restored)))))
               baselines))
    (when (hash-table-p *lisp-unverified-backups*)
      (clrhash *lisp-unverified-backups*))
    (nreverse restored)))

(defun save-failed-lisp-source (resolved content)
  "把加载失败的源码另存为 <文件>.failed，方便事后比对与修复。返回路径或 nil。"
  (if (not (stringp content))
      nil
      (let ((target (format nil "~A.failed" resolved)))
        (when (safe-write-file-content (safe-native-lisp-pathname target) content)
          target))))

(defun rollback-content-hash (text)
  "纯函数：对回滚文本计算 32 位 FNV-1a 哈希，用于磁盘回读自证；非字符串返回 NIL。"
  (if (not (stringp text))
      nil
      (let ((h #x811C9DC5))
        (loop for ch across text
              do (setf h (logand #xFFFFFFFF
                                 (* (logxor h (char-code ch)) #x01000193))))
        h)))

(defun rollback-first-diff-line (expected actual)
  "纯函数：返回两份回滚文本的首个差异行号（从 1 起）；完全一致返回 NIL。"
  (when (and (stringp expected) (stringp actual))
    (let ((ea (uiop:split-string expected :separator '(#\Newline)))
          (aa (uiop:split-string actual :separator '(#\Newline))))
      (loop for i from 0
            for a in ea
            for b in aa
            when (not (string= a b)) return (1+ i)
            finally (return (if (= (length ea) (length aa))
                                nil
                                (1+ (min (length ea) (length aa)))))))))

(defun rollback-attribution-card (resolved expected actual)
  "纯函数：生成回滚自证归因卡（文件、期望/实际哈希、首个差异行、是否一致）。"
  (let* ((eh (rollback-content-hash expected))
         (ah (rollback-content-hash actual)))
    (list :file resolved
          :expected-hash eh
          :actual-hash ah
          :first-diff-line (rollback-first-diff-line expected actual)
          :match (and eh ah (= eh ah)))))

(defun rollback-attribution-board (cards)
  "纯函数：把回滚归因卡列表聚合为看板（总次数、成功/失败、成功率、首个差异行 Top）。
非列表输入返回空看板；坏卡片被跳过，本函数绝不抛异常、不读写磁盘。"
  (let ((total 0) (success 0) (failed 0) (counts (make-hash-table :test 'equal)))
    (dolist (card (if (listp cards) cards nil))
      (ignore-errors
        (when (and (listp card) (member :match card))
          (incf total)
          (if (getf card :match)
              (incf success)
              (incf failed)))))
    (dolist (card (if (listp cards) cards nil))
      (ignore-errors
        (when (and (listp card)
                   (member :match card)
                   (not (getf card :match)))
          (let ((line (getf card :first-diff-line)))
            (when (and (integerp line) (plusp line))
              (setf (gethash (princ-to-string line) counts)
                    (1+ (gethash (princ-to-string line) counts 0))))))))
    (let ((top nil))
      (maphash (lambda (k v) (push (cons (parse-integer k) v) top)) counts)
      (setf top (sort top
                      (lambda (a b)
                        (if (= (cdr a) (cdr b))
                            (< (car a) (car b))
                            (> (cdr a) (cdr b))))))
      (list :total total
            :success success
            :failed failed
            :success-rate (if (zerop total) 0.0 (/ (float success) total))
            :top-diff-lines (subseq top 0 (min 3 (length top)))))))

(defun rollback-attribution-board-report (cards)
  "纯函数：把聚合看板压成单行人类可读文本，供只读命令输出。"
  (let* ((board (rollback-attribution-board cards))
         (top (getf board :top-diff-lines))
         (top-text (if top
                       (format nil " · 首个差异行 Top ~{~A~^,~}"
                               (mapcar (lambda (pair)
                                         (format nil "~D行×~D" (car pair) (cdr pair)))
                                       top))
                       " · 无差异行样本")))
    (format nil "回滚自证：共 ~D 次 / 成功 ~D / 失败 ~D / 成功率 ~D%~A"
            (getf board :total) (getf board :success) (getf board :failed)
            (round (* 100 (getf board :success-rate)))
            top-text)))

(defun rollback-attribution-board-selftest ()
  "只读自测：两次成功一次失败样本应得到成功率 67% 与首个差异行 Top。"
  (let* ((cards (list (rollback-attribution-card "a.lisp" "ok" "ok")
                      (rollback-attribution-card "b.lisp" "ok" "ok")
                      (rollback-attribution-card "c.lisp"
                                                 (format nil "alpha~%beta")
                                                 (format nil "alpha~%BETA~%gamma"))))
         (board (rollback-attribution-board cards)))
    (unless (and (= (getf board :total) 3)
                 (= (getf board :success) 2)
                 (= (getf board :failed) 1)
                 (equal (getf board :top-diff-lines) '((2 . 1))))
      (error "rollback-attribution-board-selftest: 聚合结果不符，得到 ~S" board))
    (unless (search "成功率 67%" (rollback-attribution-board-report cards))
      (error "rollback-attribution-board-selftest: 报告文本缺少成功率"))
    t))

(defun rollback-drill-classify-error (error-text)
  "纯函数：把热重载失败文本归为 :compile、:undefined-reference 或 :unknown。
判定顺序上「未定义引用」优先于一般编译错误：本引擎加载失败时抛出的是中文
「未定义引用」提示，若先匹配「编译」或只认英文 undefined，会被误归为
:compile 或 :unknown，导致回滚演练统计失真；因此中英文信号都要覆盖。"
  (cond
    ((not (stringp error-text)) :unknown)
    ((or (search "undefined" error-text :test #'char-equal)
         (search "未定义" error-text))
     :undefined-reference)
    ((or (search "compile" error-text :test #'char-equal)
         (search "编译" error-text))
     :compile)
    (t :unknown)))

(defun rollback-drill-stage-rows (previous-good failed-content)
  "纯函数：预演回滚后磁盘回读、内存加载与快照表三阶段占位。"
  (let* ((expected (rollback-content-hash previous-good))
         (disk (rollback-content-hash (if (stringp previous-good) previous-good nil)))
         (mem-ok (and (stringp previous-good) t))
         (same (and (stringp previous-good)
                    (stringp failed-content)
                    (string= previous-good failed-content))))
    (values
     (list (list :stage :disk
                 :expected expected :actual disk
                 :match (and expected disk (= expected disk)))
           (list :stage :memory
                 :expected t :actual mem-ok
                 :match (and mem-ok t))
           (list :stage :snapshots
                 :expected :unchanged :actual :unchanged
                 :match t))
     same)))

(defun rollback-drill-risk-preview (tables first-stage)
  "纯函数：以漂移回执的表级盘点为输入，生成只读风险预览行（表名、漂移数、
首个不一致阶段与建议动作）；无漂移时返回 nil，且不改三张快照表。"
  (let ((stage (and (listp first-stage) (getf first-stage :stage)))
        (acc '()))
    (dolist (row (and (listp tables) tables) (nreverse acc))
      (when (and (listp row) (getf row :drift-p))
        (push (list :table (getf row :table)
                    :drift (getf row :drift)
                    :first-inconsistent-stage stage
                    :action (if stage
                                "核对首个不一致阶段后重放回滚沙盘"
                                "核对该表快照来源后重放回滚沙盘"))
              acc)))))

(defun rollback-drill-snapshot-drift-receipt (stage-rows snapshot-report)
  "纯函数：把回滚演练逐阶段行与三张快照表盘点结果对齐，输出表级漂移回执、
首个不一致阶段与稳定指纹；只读，不改三张快照表与任何全局状态。"
  (let* ((report (and (listp snapshot-report) snapshot-report))
         (rows (and (listp stage-rows) stage-rows))
         (tables
           (mapcar
            (lambda (table-name)
              (let* ((stats (getf report table-name))
                     (count (and (listp stats) (getf stats :count)))
                     (drift (and (listp stats) (getf stats :drift))))
                (list :table table-name
                      :count (if (integerp count) count 0)
                      :drift (if (integerp drift) drift 0)
                      :drift-p (and (integerp drift) (plusp drift)))))
            '(:main :baseline :unverified)))
         (first-table (find-if (lambda (row) (getf row :drift-p)) tables))
         (first-stage (find-if (lambda (row) (not (eq (getf row :match) t))) rows))
         (payload (format nil "~A|~A|~A"
                          (mapcar (lambda (row)
                                    (list (getf row :table)
                                          (getf row :count)
                                          (getf row :drift)))
                                  tables)
                          (and first-table (getf first-table :table))
                          (and first-stage (getf first-stage :stage)))))
    (list :tables tables
          :drift-p (and first-table t)
          :first-drift-table (and first-table (getf first-table :table))
          :first-inconsistent-stage (and first-stage (getf first-stage :stage))
          :risk-preview (rollback-drill-risk-preview tables first-stage)
          :fingerprint (rollback-content-hash payload))))

(defun rollback-drill-sandbox (resolved previous-good failed-content &key error-text snapshot-report)
  "纯函数：只读回滚演练沙盘。预演磁盘回读哈希、内存加载占位与三张快照表漂移，
输出逐阶段期望实际、首个风险点与稳定指纹；不写盘、不加载、不改任何全局表。"
  (multiple-value-bind (rows same-as-failed)
      (rollback-drill-stage-rows previous-good failed-content)
    (let* ((kind (rollback-drill-classify-error error-text))
           (snapshot-drift (when snapshot-report
                             (rollback-drill-snapshot-drift-receipt rows snapshot-report)))
           (risk (cond
                   ((not (stringp previous-good)) "缺少上一可用快照，回滚不可执行")
                   (same-as-failed "失败内容与上一可用版本相同，回滚无净增益")
                   (t nil)))
           (payload (format nil "~A|~A|~A|~A|~A"
                            resolved kind (or risk "无")
                            (getf (first rows) :match)
                            (mapcar (lambda (row)
                                      (list (getf row :stage) (getf row :match)))
                                    rows))))
      (list :file resolved
            :error-kind kind
            :stages rows
            :first-risk (or risk "无结构性风险")
            :risk-p (and risk t)
            :snapshot-drift snapshot-drift
            :fingerprint (rollback-content-hash payload)))))

(defun rollback-drill-sandbox-selftest ()
  "只读自测：编译期失败与未定义引用失败两类样例均应回读匹配、内存占位为真且指纹稳定。"
  (let* ((good (format nil "(defun drill-demo () :ok)~%"))
         (bad-a "(defun drill-demo (")
         (bad-b "(defun drill-demo () (drill-absent-fn))")
         (a1 (rollback-drill-sandbox "drill-a.lisp" good bad-a
                                     :error-text "compile error: unbalanced parentheses"))
         (a2 (rollback-drill-sandbox "drill-a.lisp" good bad-a
                                     :error-text "compile error: unbalanced parentheses"))
         (b1 (rollback-drill-sandbox "drill-b.lisp" good bad-b
                                     :error-text "undefined function: DRILL-ABSENT-FN"))
         (b2 (rollback-drill-sandbox "drill-b.lisp" good bad-b
                                     :error-text "undefined function: DRILL-ABSENT-FN")))
    (dolist (pair (list (cons a1 a2) (cons b1 b2)))
      (let ((x (car pair)) (y (cdr pair)))
        (unless (and (eq (getf (first (getf x :stages)) :match) t)
                     (eq (getf (second (getf x :stages)) :match) t)
                     (eq (getf (third (getf x :stages)) :match) t)
                     (stringp (getf x :first-risk))
                     (eql (getf x :fingerprint) (getf y :fingerprint)))
          (error "rollback-drill-sandbox-selftest: 回读/占位/指纹不稳定，得到 ~S / ~S"
                 (getf x :fingerprint) (getf y :fingerprint)))))
    (unless (eq (getf a1 :error-kind) :compile)
      (error "rollback-drill-sandbox-selftest: 编译期失败归因不符"))
    (unless (eq (getf b1 :error-kind) :undefined-reference)
      (error "rollback-drill-sandbox-selftest: 未定义引用归因不符"))
    t))

(defun rollback-lisp-file (resolved pathname previous-good)
  "把上一个可用版本回滚到磁盘并重新加载进内存。
写盘后回读磁盘内容并与目标快照做哈希比对，不一致视为磁盘未回滚。
返回 (values 磁盘已回滚-p 内存已回滚-p 备注列表)。"
  (if (not (stringp previous-good))
      (values nil nil (list "没有可用的回滚快照"))
      (let ((disk-ok nil)
            (mem-ok nil)
            (notes nil))
        (setf disk-ok (safe-write-file-content pathname previous-good))
        (unless disk-ok
          (push "磁盘文件回写失败" notes))
        (when disk-ok
          ;; 回读自证：磁盘内容必须与目标快照哈希一致，否则不能声称回滚成功。
          (let* ((back (safe-read-file-content pathname))
                 (card (rollback-attribution-card resolved previous-good back)))
            (unless (getf card :match)
              (setf disk-ok nil)
              (push (format nil "回滚回读自证失败（文件 ~A，首个差异行 ~A，期望哈希 ~A，实际哈希 ~A）"
                            resolved
                            (or (getf card :first-diff-line) "无")
                            (getf card :expected-hash)
                            (getf card :actual-hash))
                    notes))))
        (when disk-ok
          (setf mem-ok
                (handler-case (load-lisp-file-quietly pathname)
                  (serious-condition (e)
                    (push (format nil "内存回滚加载失败: ~A" e) notes)
                    nil))))
        (values disk-ok mem-ok (nreverse notes)))))

;;; ── 失败统一处理 ─────────────────────────────────────

(defun handle-reload-failure (resolved pathname condition failed-content previous-good
                                       rollback record quiet)
  "统一处理热重载失败：另存失败版本 → 回滚 → 组装错误信息 → 返回给调用方。
返回 (values nil 错误消息 已回滚-p)，绝不抛异常。"
  (let* ((error-text (princ-to-string condition))
         (failed-path (ignore-errors (save-failed-lisp-source resolved failed-content)))
         (rolled-back nil)
         (status nil)
         (msg nil))
    (multiple-value-bind (disk-ok mem-ok notes)
        (if (not rollback)
            (values nil nil nil)
            ;; 回滚函数本身也可能正是本次被改坏的对象：直接调用会抛
            ;; undefined-function，而 handler 子句里的异常会逃逸出外层
            ;; handler-case 打断 Agent Loop，故先判存在性再调用。
            (if (fboundp 'rollback-lisp-file)
                ;; 回滚函数虽已判存在性，但运行期仍可能抛错（如访问被 eval_lisp 改坏的全局表）。
                ;; handler-case 的 handler 子句在保护体之外执行，此处异常会直接逃逸出
                ;; 热重载入口并打断 Agent Loop，因此再包一层 handler-case 降级为回滚失败。
                (handler-case (rollback-lisp-file resolved pathname previous-good)
                  (serious-condition (e)
                    (values nil nil
                            (list (format nil "回滚函数运行期异常: ~A" e)))))
                (values nil nil
                        (list "rollback-lisp-file 缺失（reload-engine 自身被改坏）"))))
      (setf rolled-back (and disk-ok mem-ok))
      (cond
        (rolled-back
         (setf status "已自动回滚：磁盘文件与内存定义均已恢复到「上一个可用版本」，Agent 可继续工作。"))
        ((and rollback (not (stringp previous-good)))
         (setf status "未找到回滚快照：磁盘上仍是报错版本，内存可能残留半加载定义，请尽快修复。"))
        (rollback
         (setf status (format nil "自动回滚未完全成功（~{~A~^；~}），磁盘/内存可能不一致，请立即修复。" notes)))
        (t
         (setf status "已按要求跳过回滚，磁盘上仍是报错版本。")))
      (setf msg
            (format nil "[失败] Lisp 热重载失败（已捕获，Agent Loop 继续运行）~%文件: ~A~%错误: ~A~%处理: ~A~A~%~%-> 请修复该文件后用 write_file 重新写入（务必保证括号完整、可编译）。在重载成功之前，请勿假设改动已经生效。"
                    resolved error-text status
                    (if failed-path
                        (format nil "~%失败版本已另存为: ~A" failed-path)
                        "")))
      ;; 可观测性补全：编译期失败触发的回滚同样登记到时间线，否则健康摘要的
      ;; :rollback-success/:rollback-failed 只统计运行期回滚，系统性低估自愈成功率。
      ;; 仅在请求了回滚时记录；主动跳过回滚不伪装成回滚失败。记录函数本身可能
      ;; 正是本次被改坏的对象，做存在性判断并吞掉自身异常，绝不打断失败处理路径。
      (when (and rollback (fboundp 'record-hot-reload-event))
        (ignore-errors
          (record-hot-reload-event resolved
                                   (if rolled-back "rollback-success" "rollback-failed")
                                   (if rolled-back
                                       nil
                                       (format nil "~{~A~^；~}" notes)))))
      ;; 重置 mtime，避免此后每一轮都重复尝试加载同一个坏文件（表被改坏时跳过）
      (when (hash-table-p *loaded-file-mtimes*)
        (setf (gethash resolved *loaded-file-mtimes*)
              (or (ignore-errors (file-write-date pathname)) (get-universal-time))))
      ;; 记录与渲染函数同样可能正是本次被改坏的对象：直接调用会抛
      ;; undefined-function，而失败处理路径的异常会逃逸出 handler-case，
      ;; 违背「绝不打断 Agent Loop」契约，因此做存在性兜底后再使用。
      (when (and record (fboundp 'record-lisp-reload-error))
        (record-lisp-reload-error msg resolved))
      (unless quiet
        (format *error-output* "  ~A ~A~%      原因: ~A~%      处理: ~A~%"
                (if (fboundp 'safe-ui-tag) (safe-ui-tag "失败" :err) "失败")
                resolved error-text status))
      (values nil msg rolled-back))))

;;; ── 对外接口：热重载与自动检测 ───────────────────────

(defun hot-reload-lisp-file (filepath &key (quiet nil) (rollback t) (record nil))
  "在当前运行的 SBCL 镜像中立即热加载指定的 .lisp 文件（无需重启进程）。
失败时自动回滚到上一个可用版本，并把错误作为返回值交还调用方，绝不抛异常打断任务。
返回 (values 成功-p 消息 &optional 已回滚-p)。"
  (let* ((resolved (safe-resolve-lisp-path filepath))
         (pathname (safe-native-lisp-pathname resolved)))
    (if (not (ignore-errors (uiop:file-exists-p pathname)))
        (let ((m (format nil "文件不存在: ~A" resolved)))
          ;; 该分支在 handler-case 之外：记录函数缺失或报错会直接抛给 Agent Loop，
          ;; 违背「热重载入口绝不抛异常」契约，因此先判存在性并吞掉自身异常。
          (when (and record (fboundp 'record-lisp-reload-error))
            (ignore-errors
              (record-lisp-reload-error (format nil "[失败] Lisp 热重载失败: ~A" m) resolved)))
          (values nil m nil))
        (let ((disk-content (safe-read-file-content pathname))
              (previous-good
                ;; 主快照表可能被 eval_lisp 改坏或丢失条目：先自愈重建，再回退到
                ;; 基线黄金快照。否则 previous-good 恒为 NIL，失败时无快照可回滚，
                ;; 且成功路径的 setf 也会被跳过，回滚能力从此静默失效。
                (progn
                  (unless (hash-table-p *lisp-file-backups*)
                    (setf *lisp-file-backups* (make-hash-table :test 'equal)))
                  (or (gethash resolved *lisp-file-backups*)
                      (and (hash-table-p *lisp-baseline-backups*)
                           (gethash resolved *lisp-baseline-backups*))))))
          (handler-case
              (progn
                (load-lisp-file-quietly pathname)
                ;; 冒烟自检：拦截编译通过但运行期必崩的核心缺陷（如不支持的 curl 参数）
                (smoke-test-reloaded-file resolved disk-content)
                ;; 若文件较上一版发生了修改，先把改动前的可用版本存入「待验证备份表」，
                ;; 等下一轮 LLM 请求真正成功返回后再由 commit-verified-lisp-backups 确认。
                ;; 全局表可能被 eval_lisp 改成非哈希表：先自愈/兜底，避免成功路径抛错被
                ;; handler-case 误判为热重载失败，从而把一次正确的改动回滚掉。
                (unless (hash-table-p *lisp-unverified-backups*)
                  (setf *lisp-unverified-backups* (make-hash-table :test 'equal)))
                (when (and (stringp previous-good)
                           (stringp disk-content)
                           (not (string= previous-good disk-content))
                           (null (gethash resolved *lisp-unverified-backups*)))
                  (setf (gethash resolved *lisp-unverified-backups*) previous-good))
                ;; 加载与冒烟自检通过 → 更新当前快照
                (when (and (stringp disk-content)
                           (hash-table-p *lisp-file-backups*))
                  (setf (gethash resolved *lisp-file-backups*) disk-content))
                (when (hash-table-p *loaded-file-mtimes*)
                  (setf (gethash resolved *loaded-file-mtimes*)
                        (or (ignore-errors (file-write-date pathname))
                            (get-universal-time))))
                (unless quiet
                  ;; 成功路径同样走 safe-ui-tag：若本次重载的正是 ui.lisp 而 ui-tag-ok 缺失/报错，
                  ;; 直接调用会抛出 serious-condition 被外层 handler-case 当成重载失败并触发误回滚。
                  (format t "  ~A Lisp 热重载已生效: ~A~%" (safe-ui-tag "重载" :ok) resolved))
                (values t (format nil "热重载成功: ~A" resolved) nil))
            (serious-condition (e)
              (handle-reload-failure resolved pathname e disk-content previous-good
                                     rollback record quiet)))))))

(defun check-and-hot-reload-modified-files ()
  "扫描核心 .lisp 文件，若磁盘上有更新则立即热重载。
失败时自动回滚，并把错误放入待注入队列供 agent-loop 注入给 LLM；本函数永不抛异常。
返回 (values 已重载列表 失败消息列表)。"
  (let ((reloaded nil)
        (failures nil))
    ;; *loaded-file-mtimes* 可能被 eval_lisp 改成非哈希表：下方 gethash 会抛
    ;; type-error，并被逐文件的 ignore-errors 静默吞掉，表现为「磁盘改了却
    ;; 再也不自动重载」且无任何提示。入口先自愈重建，保证自动检测能恢复工作。
    (unless (hash-table-p *loaded-file-mtimes*)
      (setf *loaded-file-mtimes* (make-hash-table :test 'equal)))
    (dolist (rel *core-lisp-files*)
      (ignore-errors
        (let* ((resolved (safe-resolve-lisp-path rel))
               (pathname (safe-native-lisp-pathname resolved)))
          (when (uiop:file-exists-p pathname)
            (let ((disk-mtime (ignore-errors (file-write-date pathname)))
                  ;; *loaded-file-mtimes* 可能被 eval_lisp 改成非哈希表：直接 gethash 会抛
                  ;; type-error，若被外层 ignore-errors 吞掉，外部修改检测会整体静默失效。
                  ;; 此处自愈重建并把本轮视为首次加载（last-mtime 置 NIL），恢复检测能力。
                  (last-mtime (if (hash-table-p *loaded-file-mtimes*)
                                  (gethash resolved *loaded-file-mtimes*)
                                  (progn
                                    (setf *loaded-file-mtimes*
                                          (make-hash-table :test 'equal))
                                    nil))))
              ;; 用 /= 而非 >：文件被 git checkout / 备份还原成更早版本时，
              ;; 磁盘 mtime 会回退，若只判「变新」将永远不再自动重载。
              (when (and disk-mtime
                         (or (null last-mtime) (/= disk-mtime last-mtime)))
                (multiple-value-bind (ok msg rolled-back)
                    (hot-reload-lisp-file resolved
                                          :quiet (null last-mtime)
                                          :record (not (null last-mtime)))
                  (declare (ignore rolled-back))
                  (if ok
                      (when last-mtime (push resolved reloaded))
                      (push msg failures)))))))))
    (values (nreverse reloaded) (nreverse failures))))

;;; ── 重载影响面预演：纯函数符号级 diff（只读，不改主流程） ──

(defun lisp-source-defined-symbols (source)
  "纯函数：提取 SOURCE 中顶层 defun / defvar / defparameter / defmacro 定义的符号名。
解析失败或 SOURCE 非字符串时返回 NIL，不读写任何全局状态。"
  (when (stringp source)
    (handler-case
        (let ((*read-eval* nil)
              (result nil))
          (with-input-from-string (in source)
            (loop
              for form = (read in nil :eof)
              until (eq form :eof)
              do (when (and (consp form)
                            (symbolp (first form))
                            (member (symbol-name (first form))
                                    '("DEFUN" "DEFVAR" "DEFPARAMETER" "DEFMACRO")
                                    :test #'string=))
                   (let ((name (second form)))
                     (when (symbolp name)
                       (pushnew (symbol-name name) result :test #'string=))))))
          (nreverse result))
      (serious-condition () nil))))

(defun lisp-source-parses-p (source)
  "纯函数：判断 SOURCE 能否被完整读出（不加载、不求值、不写全局状态）。
影响面 diff 依赖它区分「解析失败」与「合法但无定义」，否则括号不完整的
半成品源码会被静默当成空定义集，误报全部符号被删除。"
  (when (stringp source)
    (handler-case
        (progn
          (let ((*read-eval* nil))
            (with-input-from-string (in source)
              (loop (when (eq (read in nil :eof) :eof) (return)))))
          t)
      (serious-condition () nil))))

(defun lisp-source-impact-report (old-source new-source)
  "纯函数：比较两段源码的顶层定义，返回 (:added ... :removed ... :kept ...)。
另附 :parsed（旧源码可解析-p 新源码可解析-p）：任一项为 NIL 时差异结果不可信，
调用方应先提示修复括号或读取语法，再据此决策。"
  (let ((old (lisp-source-defined-symbols old-source))
        (new (lisp-source-defined-symbols new-source)))
    (list :added (set-difference new old :test #'string=)
          :removed (set-difference old new :test #'string=)
          :kept (intersection new old :test #'string=)
          :parsed (list (lisp-source-parses-p old-source)
                        (lisp-source-parses-p new-source)))))

(defun scan-symbol-references (symbol-name &optional (files *core-lisp-files*))
  "纯函数：跨核心模块扫描 SYMBOL-NAME 的引用位置，返回 \"文件:行号: 片段\" 列表。
只读文件、不加载、不写盘、不修改任何全局状态，便于合并前评估影响面。"
  (when (and (stringp symbol-name) (> (length symbol-name) 0))
    (let ((lines nil))
      (dolist (rel files)
        (let* ((resolved (safe-resolve-lisp-path rel))
               (pathname (safe-native-lisp-pathname resolved))
               (source (and (ignore-errors (uiop:file-exists-p pathname))
                            (safe-read-file-content pathname))))
          (when (stringp source)
            (let ((line-no 0))
              (with-input-from-string (in source)
                (loop for line = (read-line in nil :eof)
                      until (eq line :eof)
                      do (incf line-no)
                         (when (search symbol-name line :test #'char-equal)
                           (push (format nil "~A:~D: ~A" rel line-no (string-trim " " line))
                                 lines))))))))
      (nreverse lines))))

(defun preview-reload-impact (&optional (files *core-lisp-files*))
  "只读预演：把每个核心文件的磁盘版本与最近可用快照做符号级 diff，返回可打印行。
不加载文件、不写盘、不改动备份表，因此可安全地在合并前调用。"
  (let ((lines nil))
    (dolist (rel files)
      (let* ((resolved (safe-resolve-lisp-path rel))
             (pathname (safe-native-lisp-pathname resolved))
             (disk (and (ignore-errors (uiop:file-exists-p pathname))
                        (safe-read-file-content pathname)))
             (prev (and (boundp '*lisp-file-backups*)
                        (hash-table-p *lisp-file-backups*)
                        (gethash resolved *lisp-file-backups*))))
        (when (and (stringp disk) (stringp prev) (not (string= disk prev)))
          (let* ((report (lisp-source-impact-report prev disk))
                 (parsed (and (listp report) (getf report :parsed)))
                 (untrusted (or (not (listp report))
                                (and (listp parsed) (member nil parsed)))))
            (push (if untrusted
                      (format nil "~A | 不可解析或报告异常：差异结果不可信，请先修复括号/读取语法后再评估" resolved)
                      (format nil "~A | 新增: ~{~A~^,~} | 移除: ~{~A~^,~} | 重定义: ~{~A~^,~}"
                              resolved
                              (getf report :added)
                              (getf report :removed)
                              (getf report :kept)))
                  lines)))))
    (nreverse lines)))
