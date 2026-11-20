;;;; lisp/supervisor.lisp
;;;; 旁路督导子 Agent (Supervisor SubAgent) 与死循环程序化决策回退引擎
;;;;
;;;; 设计目标：
;;;;   1. 取代「一刀切 15 秒必杀」的粗暴超时，避免误杀合法的耗时任务；
;;;;   2. 通过「进展心跳 + SBCL 实时非侵入式调用栈采样 (list-backtrace)」感知工作线程真实状态；
;;;;   3. 当检测到无进展停滞或跨轮次鬼打墙时，由督导子 Agent（程序化规则 + 轻量 LLM SubAgent）
;;;;      在三种动作间做程序化决策：
;;;;        - :EXTEND        — 任务仍在正常推进，顺延等待窗口，不误杀
;;;;        - :ABORT-TOOL    — 单次工具调用陷入死循环，精准中断并附上 SBCL 调用栈诊断
;;;;        - :ROLLBACK-CODE — 热重载的新代码引发死循环，自动回滚磁盘与内存代码并中断当前工具

(in-package :cl-user)

(declaim (special *lisp-unverified-backups*
                  *http-connect-timeout*
                  *http-max-time*))

;;; ── 配置与全局状态 ───────────────────────────────────

(defparameter *supervisor-enabled* t
  "是否启用旁路督导子 Agent 监听死循环。")

(defparameter *supervisor-subagent-enabled* t
  "遇到疑似死循环时，是否调用轻量级 LLM SubAgent 进行深度裁决（失败或关闭时自动回退到纯程序化规则）。")

(defparameter *supervisor-soft-stall-seconds* 6.0
  "工作线程连续多少秒无进展心跳后，开始介入并进行 SBCL 调用栈采样。")

(defparameter *supervisor-sample-interval* 2.0
  "进入疑似停滞后，每次调用栈采样的间隔秒数。")

(defparameter *supervisor-sample-count* 3
  "每次督导裁决前收集的连续调用栈采样次数（例如 6s + 3*2s = 12s 无进展触发裁决）。")

(defparameter *supervisor-max-extensions* 4
  "单次工具调用最多允许被督导子 Agent 顺延 (:EXTEND) 的次数，防止无限顺延。")

(defvar *worker-progress-ticks* 0
  "工作线程进展心跳计数器（文件读写、stdout 输出等都会递增它）。")

(defvar *active-eval-stdout-stream* nil
  "当前 eval_lisp 正在使用的 stdout string-output-stream，供督导线程实时检测输出增长。")

(defvar *supervisor-turn-history* nil
  "当前 run-agent 会话中最近几轮的工具调用指纹历史，用于检测跨轮次死循环。")

(defvar *supervisor-stall-count* 0
  "当前 run-agent 会话中累计触发死循环熔断的次数。")

(defvar *supervisor-intervention-records* nil
  "当前会话的督导干预记录，每项为 plist：:tool 工具名、:action 决策动作、:recovered 恢复状态。")

(defvar *supervisor-last-session-recovery-summary* nil
  "上一次 run-agent 会话归档的督导干预效果摘要，供只读查询，不改变督导判定本身。")

(defun supervisor-recovery-trend (records)
  "纯函数：按新旧对半拆分干预记录，比较两段恢复率，给出恢复效果走向。
records 非列表或元素异常时一律跳过而不抛错；有效样本少于 4 条时
:direction 返回 :insufficient，避免用一两条样本得出趋势噪声。
返回 plist：:recent-rate、:older-rate、:delta、:direction
(:improving / :worsening / :flat / :insufficient)。"
  (let* ((items (remove-if-not (lambda (r) (and (listp r)
                                                (ignore-errors (list-length r))
                                                (getf r :action)))
                               (if (and (listp records)
                                        (ignore-errors (list-length records)))
                                   records
                                   nil)))
         (total (length items)))
    (if (< total 4)
        (list :recent-rate 0.0 :older-rate 0.0 :delta 0.0
              :direction :insufficient)
        (let* ((half (floor total 2))
               (recent (subseq items 0 half))
               (older (subseq items half))
               (rate (lambda (rs)
                       (let ((n (length rs)))
                         (if (plusp n)
                             (/ (float (count-if
                                        (lambda (r) (eq (getf r :recovered) t))
                                        rs))
                                n)
                             0.0))))
               (recent-rate (funcall rate recent))
               (older-rate (funcall rate older))
               (delta (- recent-rate older-rate)))
          (list :recent-rate recent-rate
                :older-rate older-rate
                :delta delta
                :direction (cond ((> delta 0.0001) :improving)
                                 ((< delta -0.0001) :worsening)
                                 (t :flat)))))))

(defun supervisor-action-attribution (records)
  "纯函数：按干预动作族归因统计次数、恢复数与恢复率，回答「哪种干预真正有效」。
records 非列表或含脏记录时一律跳过而不抛错；只有 :recovered 为 t 才计恢复，
:unknown 与 :suspect 不计入，避免把未确认治愈算成成功。
返回 plist：:rows（每项含 :action/:count/:recovered/:recovery-rate）与 :best-action。"
  (let* ((items (remove-if-not
                 (lambda (r) (and (listp r)
                                  (ignore-errors (list-length r))
                                  (getf r :action)))
                 (if (and (listp records)
                          (ignore-errors (list-length records)))
                     records
                     nil)))
         (cells nil))
    (dolist (r items)
      (let* ((action (getf r :action))
             (hit (if (eq (getf r :recovered) t) 1 0))
             (cell (assoc action cells :test #'equal)))
        (if cell
            (progn (incf (second cell)) (incf (third cell) hit))
            (push (list action 1 hit) cells))))
    (let ((rows (mapcar (lambda (c)
                          (list :action (first c)
                                :count (second c)
                                :recovered (third c)
                                :recovery-rate (if (plusp (second c))
                                                   (/ (float (third c)) (second c))
                                                   0.0)))
                        cells))
          (best nil)
          (best-rate -1.0))
      (dolist (row rows)
        (when (> (getf row :recovery-rate) best-rate)
          (setf best-rate (getf row :recovery-rate)
                best (getf row :action))))
      (list :rows rows :best-action best))))

(defun supervisor-recovery-summary (records)
  "纯函数：把督导干预记录汇总为干预次数、恢复率与疑似误杀样本。
records 非列表、元素非列表或缺少 :action 时一律跳过而不抛错，
避免一条脏记录打断整个会话收尾归档。这是干预效果闭环的统计底座。"
  (let* ((items (if (and (listp records)
                         (ignore-errors (list-length records)))
                    records
                    nil))
         (items (remove-if-not (lambda (r) (and (listp r)
                                                (ignore-errors (list-length r))
                                                (getf r :action)))
                               items))
         (total (length items))
         (recovered (count-if (lambda (r) (eq (getf r :recovered) t)) items))
         (suspects (remove-if-not (lambda (r) (eq (getf r :recovered) :suspect)) items)))
    (list :interventions total
          :recovered recovered
          :recovery-rate (if (plusp total) (/ (float recovered) total) 0.0)
          :suspect-tools (remove-duplicates
                          (mapcar (lambda (r) (getf r :tool)) suspects)
                          :test #'equal)
          :trend (supervisor-recovery-trend items)
          :action-attribution (supervisor-action-attribution items))))

(defparameter *supervisor-intervention-records-max* 50
  "干预记录环上限，防止长会话下恢复率统计无界增长。")

(defun record-supervisor-recovery-outcome (tool-name rolled-files)
  "把一次督导干预结果补记进恢复率统计环，供 supervisor-recovery-summary 使用。
rolled-files 为非空列表表示已程序化回滚代码，记为 :rollback-code 且 :recovered t；
否则记为 :abort-tool 且 :recovered :unknown（仅中断工具，无法据此确认是否治愈）。
任何异常入参只做归一化而不抛错，绝不反过来打断干预主流程。"
  (ignore-errors
    (let* ((rolled (supervisor-proper-list-safe rolled-files))
           (entry (list :tool (if (stringp tool-name)
                                  tool-name
                                  (princ-to-string tool-name))
                        :action (if rolled :rollback-code :abort-tool)
                        :recovered (if rolled t :unknown)))
           (limit (let ((n *supervisor-intervention-records-max*))
                    (if (and (integerp n) (plusp n)) n 50))))
      ;; 防御：干预记录环被外部误设为非列表或点对列表时先归一为空环，否则下方 dolist/push/length
      ;; 会抛类型错误并被外层 ignore-errors 吞掉，本轮干预结果静默丢失、恢复率看板长期不更新。
      ;; listp 对点对列表也返回 t，故先用 length 探针确认是正规列表。
      (unless (and (listp *supervisor-intervention-records*)
                   (ignore-errors (progn (length *supervisor-intervention-records*) t)))
        (setf *supervisor-intervention-records* nil))
      ;; 同一工具再次被干预，说明上次 :abort-tool 并未真正治愈该调用；
      ;; 把仍为 :unknown 的旧记录升级为 :suspect，使恢复率统计中的疑似误杀样本不再恒空。
      (dolist (old *supervisor-intervention-records*)
        (when (and (listp old)
                   (equal (getf old :tool) (getf entry :tool))
                   (eq (getf old :recovered) :unknown))
          (setf (getf old :recovered) :suspect)))
      (push entry *supervisor-intervention-records*)
      (when (> (length *supervisor-intervention-records*) limit)
        (setf *supervisor-intervention-records*
              (subseq *supervisor-intervention-records* 0 limit)))
      entry)))

(defun supervisor-recovery-summary-self-check ()
  "加载期只读自检：用含脏记录、:suspect 与缺字段的纯数据样本验证恢复率统计，
不写盘、不抛错；失败时逐条打印断言名、期望与实际，全部符合时返回 t。"
  (let* ((samples (list (list :tool "a" :action :rollback-code :recovered t)
                        (list :tool "b" :action :abort-tool :recovered :unknown)
                        (list :tool "b" :action :abort-tool :recovered :suspect)
                        "dirty-entry"
                        (list :tool "c")))
         (report (ignore-errors (supervisor-recovery-summary samples)))
         (checks (list (list "有效条数" 3 (and (listp report) (getf report :interventions)))
                       (list "恢复条数" 1 (and (listp report) (getf report :recovered)))
                       (list "疑似工具" '("b") (and (listp report) (getf report :suspect-tools)))))
         (failed 0))
    (dolist (c checks)
      (unless (equal (second c) (third c)) (incf failed)))
    (when (plusp failed)
      (dolist (c checks)
        (format t "~&恢复率自检 ~A: 期望=~A 实际=~A~%" (first c) (second c) (third c)))
      (format t "~&恢复率自检完成: ~D/~D 通过~%" (- (length checks) failed) (length checks)))
    (zerop failed)))

(ignore-errors (supervisor-recovery-summary-self-check))

(defvar *supervisor-decision-trace* nil
  "最近若干次督导判定的输入采样与结论环缓冲，仅供离线回放校验规则改动，不参与实时判定。")

(defparameter *supervisor-decision-trace-max* 32
  "督导判定环缓冲保留条数上限，避免长会话内存无界增长。")

(defparameter *supervisor-replay-schema-version* 2
  "督导回放样本的当前 schema 版本：记录侧写入，回放侧据此跳过不兼容样本。")

(defun supervisor-replay-schema-version-safe ()
  "返回安全的回放 schema 版本：全局被误设为 nil、非整数或非正数时回退到 2，
避免回放侧的 = 比较抛类型错误导致整批样本回放失败。"
  (let ((v *supervisor-replay-schema-version*))
    (if (and (integerp v) (plusp v)) v 2)))

(defun supervisor-proper-list-safe (x)
  "把 x 归一为正规列表：非列表、点对列表或环状列表一律返回 nil，正规列表原样返回。
只读入口不写盘、不抛错；listp 对点对列表也返回 t，直接 length/dolist 会抛类型错误，
被上层 ignore-errors 吞掉后回放报告与健康看板会静默失效。"
  (when (and (listp x) (ignore-errors (list-length x)))
    x))

(defun supervisor-proper-plist-safe (x)
  "把 x 归一为可安全 getf 的属性列表：非正规列表或奇数长度列表一律返回 nil。
supervisor-proper-list-safe 只保证正规列表，而 getf 在奇数长度列表尾部会抛类型错误，
单条脏回放样本即可中断整批回放；此函数专用于 getf 前的形状校验，只读且不抛错。"
  (when (and (listp x)
             (let ((n (ignore-errors (list-length x))))
               (and n (evenp n))))
    x))

(defun supervisor-replay-entry-version (entry)
  "纯函数：读取一条回放样本的 schema 版本。
缺失、非整数或非正数时按兼容旧版处理为当前版本，绝不抛错。"
  (let ((v (and (supervisor-proper-plist-safe entry) (getf entry :version))))
    (if (and (integerp v) (plusp v)) v (supervisor-replay-schema-version-safe))))

(defun supervisor-replay-compatible-entries (entries &optional version)
  "纯函数：按 schema 版本把回放样本分成可解析与跳过两组，返回 (values 可解析列表 跳过数)。
版本不匹配的样本只计入跳过数而不中断回放；entries 非列表时视为空，version 非法时回退当前版本。"
  (let* ((expected (if (and (integerp version) (plusp version))
                       version
                       (supervisor-replay-schema-version-safe)))
         (ok nil)
         (skipped 0))
    (dolist (e (supervisor-proper-list-safe entries))
      (if (and (supervisor-proper-plist-safe e)
               (= (supervisor-replay-entry-version e) expected))
          (push e ok)
          (incf skipped)))
    (values (nreverse ok) skipped)))

(defun record-supervisor-decision (tool-name elapsed-sec extensions-used samples verdict reason)
  "把一次督导判定追加进环缓冲（新记录在前，超限截断）。
任何异常入参只做归一化而不抛错：观测链路绝不能反过来打断督导本身。"
  (let ((entry (list :version (supervisor-replay-schema-version-safe)
                     :tool tool-name
                     :elapsed (if (realp elapsed-sec) elapsed-sec 0.0)
                     :extensions (if (realp extensions-used) extensions-used 0)
                     :samples (supervisor-proper-list-safe samples)
                     :verdict verdict
                     :reason (if (stringp reason) reason ""))))
    ;; 防御：判定环被外部误设为非列表或点对列表时先归一为空环。
    ;; listp 对点对列表也返回 t，若只判断 listp，随后 length 会抛类型错误，
    ;; 被上层 ignore-errors 静默吞掉，回放样本持续丢失且健康报告看不到新样本。
    (unless (and (listp *supervisor-decision-trace*)
                 (ignore-errors (progn (length *supervisor-decision-trace*) t)))
      (setf *supervisor-decision-trace* nil))
    (push entry *supervisor-decision-trace*)
    (let ((limit (let ((n *supervisor-decision-trace-max*))
                   (if (and (integerp n) (plusp n)) n 32))))
      (when (> (length *supervisor-decision-trace*) limit)
        (setf *supervisor-decision-trace* (subseq *supervisor-decision-trace* 0 limit))))
    entry))

(defun supervisor-verdict-family (verdict)
  "纯函数：把具体动作关键字归一为规则族，供回放比对。
:abort-tool 与 :rollback-code 同属中断族；未知结论归 :unknown 而不抛错。"
  (cond ((member verdict '(:abort-tool :rollback-code)) :interrupt)
        ((eq verdict :extend) :extend)
        ((eq verdict :needs-llm) :needs-llm)
        (t :unknown)))

(defun supervisor-replay-verdict (entry)
  "纯函数：只按确定性规则重算一条历史督导判定的规则族。
判定次序与 supervisor-decide-action 的前三个确定性分支一致：
控制台阻塞 -> 顺延上限 -> 调用栈仍在推进；其余情况返回 :needs-llm 表示需子 Agent 裁决。
entry 非 plist 或缺字段时返回 nil，绝不抛错。"
  (when (supervisor-proper-plist-safe entry)
    (let* ((samples (let ((s (supervisor-proper-list-safe (getf entry :samples))))
                      (and s (remove-if-not (lambda (frame) (or (null frame) (supervisor-proper-list-safe frame))) s))))
           (latest-stack (let ((latest (car (last samples))))
                           (when (listp latest) latest)))
           (extensions (let ((n (getf entry :extensions)))
                         (if (and (realp n) (not (minusp n))) (floor n) 0)))
           (console-blocked-p
             (and latest-stack
                  (stack-contains-any-p latest-stack
                                        '("READ-CONSOLE-LINE" "%CONSOLE-FETCH-RECORDS"
                                          "CLI-READ-LINE" "CLI-READ-INPUT" "COLLECT-PASTED-INPUT"))))
           (frozen-stack-p (stacks-identical-p samples)))
      (cond
        (console-blocked-p :interrupt)
        ((>= extensions (supervisor-max-extensions-limit)) :interrupt)
        ((and (not frozen-stack-p) latest-stack
              (< extensions (min 2 (supervisor-max-extensions-limit))))
         :extend)
        (t :needs-llm)))))

(defun supervisor-replay-diff (entries)
  "纯函数：对历史督导判定逐条重算并与原结论的规则族比对，返回差异列表。
每项为 (:tool 工具名 :recorded 原结论 :replayed 重算结论)，无差异时返回 nil。
只读，不写盘、不改动环缓冲；规则改动前后对同一批样本跑它即可看到判定漂移。
重算结论为 :needs-llm 的样本属于确定性规则无法判定（需子 Agent 裁决）的情形，不计入漂移。"
  (loop for entry in (supervisor-proper-list-safe entries)
        for replayed = (supervisor-replay-verdict entry)
        for recorded = (and (supervisor-proper-list-safe entry) (getf entry :verdict))
        when (and replayed recorded
                  (not (eq replayed :needs-llm))
                  (not (eq (supervisor-verdict-family replayed)
                           (supervisor-verdict-family recorded))))
          collect (list :tool (and (supervisor-proper-list-safe entry) (getf entry :tool))
                        :recorded recorded
                        :replayed replayed)))

(defun supervisor-replay-diff-versioned (entries &optional version)
  "只读：先按 schema 版本过滤样本，再对可解析样本重算规则族，返回 (values 差异列表 跳过数)。
跳过项只计数、不打印样本内容，绝不抛错。"
  (multiple-value-bind (ok skipped)
      (supervisor-replay-compatible-entries entries version)
    (values (supervisor-replay-diff ok) skipped)))

(defun supervisor-replay-trace-diff ()
  "只读入口：对当前判定环缓冲跑一次规则回放并返回差异列表，供一条命令直接调用。"
  (supervisor-replay-diff *supervisor-decision-trace*))

(defun supervisor-replay-trace-report ()
  "只读入口：一次性返回 (:version 版本 :total 样本数 :diffs 差异 :skipped 跳过数)，供一条命令直接打印。
判定环被误设为非列表时按空缓冲处理而不抛错。"
  (multiple-value-bind (diffs skipped)
      (supervisor-replay-diff-versioned *supervisor-decision-trace*)
    (list :version (supervisor-replay-schema-version-safe)
          :total (length (supervisor-proper-list-safe *supervisor-decision-trace*))
          :histogram (supervisor-decision-trace-histogram *supervisor-decision-trace*)
          :diffs diffs
          :skipped skipped)))

(defun supervisor-decision-trace-histogram (entries)
  "纯函数：统计督导判定环中各规则族的条数与顺延触顶条数。
entries 非列表时按空环处理（total 计 0）；元素非列表不计入 total 也不归入 :unknown；
:verdict 缺失时按 :unknown 计，绝不抛错。
返回 plist：:total 有效样本数、:families 各规则族条数、:at-limit 顺延触顶条数。"
  (let ((total 0) (extend 0) (interrupt 0) (needs-llm 0) (unknown 0) (at-limit 0)
        (limit (let ((n *supervisor-max-extensions*))
                 (if (and (realp n) (plusp n)) n 4))))
    (dolist (e (supervisor-proper-list-safe entries))
      (when (and (listp e) (ignore-errors (progn (length e) t)))
        (incf total)
        (case (supervisor-verdict-family (getf e :verdict))
          (:extend (incf extend))
          (:interrupt (incf interrupt))
          (:needs-llm (incf needs-llm))
          (t (incf unknown)))
        (let ((x (getf e :extensions)))
          (when (and (realp x) (>= x limit)) (incf at-limit)))))
    (list :total total
          :families (list :extend extend :interrupt interrupt
                          :needs-llm needs-llm :unknown unknown)
          :at-limit at-limit)))

(defun supervisor-self-check-verbose-p ()
  "加载期自检是否打印明细：默认静默，仅环境变量 MYAGENT_SELF_CHECK_VERBOSE 为 1/true/yes/on 时打印。"
  (let ((v (uiop:getenv "MYAGENT_SELF_CHECK_VERBOSE")))
    (and (stringp v)
         (member (string-downcase (string-trim " " v))
                 '("1" "true" "yes" "on") :test #'string=)
         t)))

(defun supervisor-replay-report-self-check ()
  "加载期只读自检：用当前版本、显式旧版本、缺失版本三条纯数据样本验证回放报告。
只动态绑定判定环并调用 supervisor-replay-trace-report，结束后环缓冲原样恢复；
不写盘、不抛错，逐条打印断言名、期望与实际，全部符合时返回 t。"
  (let* ((cur (let ((v *supervisor-replay-schema-version*))
                (if (and (integerp v) (plusp v)) v 1)))
         (old (if (> cur 1) (1- cur) cur))
         (expect-skip (if (> cur 1) 1 0))
         (samples (list (list :version cur :tool :self-check-current
                              :samples nil :verdict :extend)
                        (list :version old :tool :self-check-old
                              :samples nil :verdict :extend)
                        (list :tool :self-check-missing
                              :samples nil :verdict :extend)))
         (report (let ((*supervisor-decision-trace* samples))
                   (ignore-errors (supervisor-replay-trace-report))))
         (checks (list (list "报告可解析" t (and (listp report) t))
                       (list "样本总数" 3
                             (and (listp report) (getf report :total)))
                       (list "跳过数" expect-skip
                             (and (listp report) (getf report :skipped)))
                       (list "报告版本" cur
                             (and (listp report) (getf report :version)))))
         (failed 0))
    (dolist (c checks)
      (unless (equal (second c) (third c)) (incf failed)))
    (when (or (plusp failed) (supervisor-self-check-verbose-p))
      (dolist (c checks)
        (format t "~&回放自检 ~A: 期望=~A 实际=~A~%"
                (first c) (second c) (third c)))
      (format t "~&回放自检完成: ~D/~D 通过~%"
              (- (length checks) failed) (length checks)))
    (zerop failed)))

(ignore-errors (supervisor-replay-report-self-check))

(defun reset-supervisor-session ()
  "在每次 run-agent 开始时重置督导会话状态。
重置前先把上一会话的干预记录归档为恢复率摘要，形成干预效果闭环的可查历史；
归档失败不影响重置主流程。"
  (ignore-errors
    (setf *supervisor-last-session-recovery-summary*
          (supervisor-recovery-summary *supervisor-intervention-records*)))
  (setf *worker-progress-ticks* 0
        *supervisor-turn-history* nil
        *supervisor-stall-count* 0
        *supervisor-intervention-records* nil)
  nil)

(defun note-worker-progress (&optional (delta 1))
  "工作线程主动汇报一次进展心跳。
对全局计数被误设为非数值、或 delta 非数值/非正数入参做防御：
否则 incf 会抛 type-error 直接逃出工作线程，导致进展心跳彻底失效、督导误判为停滞。"
  (let ((current (let ((n *worker-progress-ticks*))
                   (if (realp n) n 0)))
        (step (if (and (realp delta) (plusp delta)) delta 1)))
    (setf *worker-progress-ticks* (+ current step))))

(defun current-worker-progress-signature ()
  "读取当前工作线程的综合进展签名（心跳计数 + eval_lisp 实时输出长度）。
*worker-progress-ticks* 被误设为 nil 或非数值时回退为 0，
避免乘法抛类型错误，进而中断整条督导判定链。"
  (let* ((ticks (let ((n *worker-progress-ticks*))
                  (if (realp n) n 0)))
         (out-len (ignore-errors
                    (let ((s *active-eval-stdout-stream*))
                      (if (and s (streamp s))
                          (or (file-position s) 0)
                          0)))))
    (+ (* ticks 1000000)
       (if (realp out-len) out-len 0))))

;;; ── SBCL 实时非侵入式调用栈采样 ─────────────────────

(defun internal-noise-frame-p (frame-str)
  "过滤掉 SBCL 线程调度与信号中断本身的底层噪声栈帧。
非字符串入参（nil、符号、数字等）一律视为非噪声帧，避免 search 抛类型错误逃逸。"
  (and (stringp frame-str)
       (or (search "WITH-DEFERRABLE-SIGNALS-UNBLOCKED" frame-str :test #'char-equal)
           (search "WITHOUT-INTERRUPTS-BODY" frame-str :test #'char-equal)
           (search "SB-THREAD::RUN" frame-str :test #'char-equal)
           (search "SAMPLE-WORKER-BACKTRACE" frame-str :test #'char-equal)
           (search "LIST-BACKTRACE" frame-str :test #'char-equal))))

#+sb-thread
(defun sample-worker-backtrace (thread &key (max-frames 8))
  "对正在运行的工作线程执行一次非破坏性调用栈采样（不终止线程）。
返回栈帧字符串列表（从栈顶到栈底）。"
  (when (and thread (ignore-errors (sb-thread:thread-alive-p thread)))
    ;; 入口统一归一化 max-frames：nil / 非整数 / 非正数一律回退到 8。
    ;; 否则下方采样循环里的 (>= (length clean) max-frames) 会在非数值入参上抛类型错误，
    ;; 被外层 ignore-errors 吞掉后 captured 恒为 nil，督导将拿不到任何调用栈诊断。
    (let* ((max-frames (if (and (integerp max-frames) (plusp max-frames))
                           max-frames
                           8))
           (captured nil)
           (done nil))
      (ignore-errors
        (sb-thread:interrupt-thread
         thread
         (lambda ()
           (ignore-errors
             (let ((raw (sb-debug:list-backtrace
                         :count (+ max-frames 8))))
               (setf captured
                     (loop for f in raw
                           for head = (prin1-to-string (if (consp f) (car f) f))
                           unless (internal-noise-frame-p head)
                           collect head
                           into clean
                           when (>= (length clean) max-frames)
                           do (return clean)
                           finally (return clean)))))
           (setf done t))))
      ;; 采样等待窗口放宽到最长 0.4 秒：SBCL 中断投递在高负载或线程处于长计算时可能远超 75ms，
      ;; 过短的忙等会让 captured 恒为 nil，被上层误判为「未采集到调用栈」而放弃诊断。
      (dotimes (i 40)
        (declare (ignore i))
        (when done (return))
        (sleep 0.01))
      captured)))

#-sb-thread
(defun sample-worker-backtrace (thread &key (max-frames 8))
  (declare (ignore thread max-frames))
  nil)

(defun format-backtrace-samples (samples)
  "将多次采样的调用栈格式化为紧凑文本。"
  (if (not (supervisor-proper-list-safe samples))
      "(未能采集到调用栈)"
      (with-output-to-string (out)
        (loop for s in samples
              for idx from 1
              ;; 入参防御：单个采样非列表（字符串/符号/nil）时按空帧处理，
              ;; 否则 format 的 ~{~A~} 会把字符串逐字符展开成 a -> b -> c 的伪栈帧。
              ;; 点对采样同样会被 with-output-to-string 内部的循环判为不可迭代，故统一用正规列表探针归一。
              for frames = (supervisor-proper-list-safe s)
              do (format out "  采样#~D: ~{~A~^ -> ~}~%"
                         idx (or frames '("(空)")))))))

;;; ── 程序化规则判定 + SubAgent 深度裁决 ──────────────

(defun stack-contains-any-p (frames keywords)
  "检查栈帧列表中是否出现任一关键字。
非字符串栈帧或关键字一律跳过，避免 search 抛类型错误中断督导判定链。"
  (when (supervisor-proper-list-safe frames)
    (some (lambda (f)
            (and (stringp f)
                 (some (lambda (kw)
                         (and (stringp kw)
                              (search kw f :test #'char-equal)))
                       keywords)))
          frames)))

(defun stacks-identical-p (samples)
  "检查多次采样的栈顶核心帧是否完全相同（原地自旋/死锁特征）。
先用正规列表探针归一 samples 与每个采样：点对列表或环状列表直接判为非冻结，
避免 length/every 抛类型错误后被上层 ignore-errors 吞掉，进而误判为可继续顺延。"
  (let ((safe (supervisor-proper-list-safe samples)))
    (and safe
         (>= (length safe) 2)
         (every #'supervisor-proper-list-safe safe)
         (let ((first-stack (first safe)))
           (and first-stack
                (every (lambda (s) (equal s first-stack))
                       (rest safe)))))))

(defun extract-json-object-substring (text)
  "从模型返回的文本中提取第一个完整配对的 {...} JSON 子串。
改为按括号深度配对扫描（并跳过字符串字面量与反斜杠转义内的花括号），
而不是旧实现的「首个 { 到最后一个 }」：否则模型若在 JSON 之后追加含花括号的说明文字，
会被截成跨对象的非法片段，json-decode 失败后督导决策被静默丢弃、只能退回启发式兜底。"
  (when (stringp text)
    (let ((start (position #\{ text)))
      (when start
        (let ((depth 0)
              (in-string nil)
              (escaped nil)
              (end nil))
          (loop for i from start below (length text)
                for ch = (char text i)
                do (cond
                     (escaped (setf escaped nil))
                     ((and in-string (char= ch #\\)) (setf escaped t))
                     ((char= ch #\") (setf in-string (not in-string)))
                     (in-string nil)
                     ((char= ch #\{) (incf depth))
                     ((char= ch #\})
                      (decf depth)
                      (when (<= depth 0)
                        (setf end i)
                        (return)))))
          (when (and end (>= end start))
            (subseq text start (1+ end))))))))

(defun consult-supervisor-subagent (tool-name args-summary elapsed-sec samples unverified-files)
  "启动轻量级督导子 Agent (Supervisor SubAgent)，根据实时调用栈与上下文做出 JSON 决策。
返回 (values 决策关键字 原因说明)；若网络异常或超时则返回 (values nil nil) 交由程序化兜底。"
  (when (and *supervisor-subagent-enabled*
             (fboundp 'resolve-llm-config)
             (fboundp 'http-post-json))
    (handler-case
        (let* ((config (funcall 'resolve-llm-config :allow-empty-key t))
               (api-key (and config (llm-config-api-key config))))
          (when (and (stringp api-key) (plusp (length api-key)))
            (let* ((url (format nil "~A/v1/messages" (llm-config-base-url config)))
                   (headers (list "Content-Type: application/json"
                                  (format nil "x-api-key: ~A" api-key)
                                  "anthropic-version: 2023-06-01"))
                   (sys "你是 MyAgent 的旁路督导子 Agent (Supervisor Watchdog)。你的职责是分析主线程工作任务在运行期的实时 SBCL 调用栈采样，判断是否陷入死循环或阻塞，并输出严格的 JSON 决策。只允许输出一个 JSON 对象，格式为：{\"action\": \"extend\" | \"abort_tool\" | \"rollback_code\", \"reason\": \"简短中文原因\"}。
规则：
1. 若调用栈卡在控制台读取（如 READ-CONSOLE-LINE / %CONSOLE-FETCH-RECORDS / READ-LINE）或连续多次采样停留在同一循环且无输出进展，说明陷入死循环；
2. 若陷入死循环且『待验证的热重载文件』非空（说明刚改坏了核心代码），选择 \"rollback_code\"；
3. 若只是单次工具调用参数/测试代码写出了死循环（核心文件未改坏），选择 \"abort_tool\"；
4. 若调用栈显示正在做合理的耗时计算或外部程序调用，选择 \"extend\"。")
                   (prompt (format nil "工具名称: ~A~%参数摘要: ~A~%已无进展耗时: ~,1F 秒~%本会话历史卡死次数: ~D~%待验证的热重载文件: ~A~%连续 ~D 次 SBCL 实时调用栈采样:~%~A~%请给出 JSON 决策："
                                   tool-name
                                   args-summary
                                   (if (realp elapsed-sec) elapsed-sec 0.0)
                                   (let ((n *supervisor-stall-count*))
                                     (if (and (realp n) (not (minusp n))) n 0))
                                   (if unverified-files
                                       (format nil "~{~A~^, ~}" unverified-files)
                                       "无")
                                   (length samples)
                                   (format-backtrace-samples samples)))
                   (body (jobj "model" (llm-config-model config)
                               "max_tokens" 256
                               "system" sys
                               "messages" (list (jobj "role" "user" "content" prompt))))
                   ;; 督导请求自身使用短超时（8秒），绝不拖慢主流程
                   (*http-connect-timeout* "5")
                   (*http-max-time* "8")
                   (resp (funcall 'http-post-json url headers body))
                   (text (and (hash-table-p resp)
                              (fboundp 'collect-answer-text)
                              (funcall 'collect-answer-text (jget resp "content"))))
                   (json-str (extract-json-object-substring text))
                   (parsed (and json-str (ignore-errors (json-decode json-str))))
                   (action-str (and (hash-table-p parsed) (jget parsed "action")))
                   (reason-str (and (hash-table-p parsed) (jget parsed "reason"))))
              (cond
                ((string-equal action-str "extend")
                 (values :extend (or reason-str "督导子 Agent 判定任务仍在推进")))
                ((string-equal action-str "rollback_code")
                 (values :rollback-code (or reason-str "督导子 Agent 判定热重载代码引起死循环，执行回退")))
                ((string-equal action-str "abort_tool")
                 (values :abort-tool (or reason-str "督导子 Agent 判定当前工具陷入死循环")))
                (t (values nil nil))))))
      (error () (values nil nil)))))

(defun current-unverified-file-list ()
  "返回当前尚未通过验证的热重载文件列表。"
  (when (and (boundp '*lisp-unverified-backups*)
             (hash-table-p *lisp-unverified-backups*))
    (loop for k being the hash-keys of *lisp-unverified-backups* collect k)))

(defun supervisor-max-extensions-limit ()
  "返回安全的顺延次数上限：*supervisor-max-extensions* 被误设为 nil、非数值或非正数时回退到 4，
避免 >= 比较抛类型错误中断整条督导判定链。"
  (let ((limit *supervisor-max-extensions*))
    (if (and (realp limit) (plusp limit))
        limit
        4)))

(defun supervisor-stall-count ()
  "返回安全的累计卡死次数：*supervisor-stall-count* 被误设为 nil、非数值或负数时回退到 0，
避免 >= 比较抛类型错误中断整条督导判定链。"
  (let ((n *supervisor-stall-count*))
    (if (and (realp n) (not (minusp n)))
        n
        0)))

(defun supervisor-decide-action (tool-name args-summary elapsed-sec samples extensions-used)
  "督导判定入口：转调确定性规则与子 Agent 裁决，并把本次采样与结论记入只读环缓冲，供离线回放校验规则改动。"
  (multiple-value-bind (verdict reason)
      (supervisor-decide-action-raw tool-name args-summary elapsed-sec samples extensions-used)
    (ignore-errors
      (record-supervisor-decision tool-name elapsed-sec extensions-used samples verdict reason))
    (values verdict reason)))

(defun supervisor-decide-action-raw (tool-name args-summary elapsed-sec samples extensions-used)
  "综合「程序化确定性特征」与「督导子 Agent (LLM)」做出最终决策。
返回 (values 决策关键字 (:extend | :abort-tool | :rollback-code) 诊断说明)。"
  (let* ((extensions-used
           ;; 入参防御：调用方传入 nil/非数值时回退为 0；传入浮点数时向下取整为整数，
           ;; 否则下方多处 "~D" 格式化会抛类型错误，整条督导决策链中断、中断与回滚诊断全部丢失。
           (if (and (realp extensions-used) (not (minusp extensions-used)))
               (floor extensions-used)
               0))
         ;; 入参防御：elapsed-sec 为 nil/非数值时回退为 0.0，
         ;; 否则下方多处 (format nil ... ~,1F ...) 会抛格式化错误，整条督导决策链中断、
         ;; 导致中断/回滚诊断全部丢失。
         (elapsed-sec (if (realp elapsed-sec)
                          (coerce elapsed-sec 'single-float)
                          0.0))
         ;; 入参防御：samples 为非正规列表（含点对列表）时归一为 nil，并逐项丢弃点对/环状栈帧；
         ;; listp 对点对列表也返回 t，仅靠 remove-if-not #'listp 会让点对栈帧逃逸到
         ;; stack-contains-any-p / stacks-identical-p / subseq 并抛类型错误，
         ;; 中断整条督导判定链、丢失中断与回滚诊断，故逐项用 length 探针确认正规列表。
         (safe-samples (if (and (listp samples)
                                (ignore-errors (progn (length samples) t)))
                           (remove-if-not
                            (lambda (s)
                              (and (listp s)
                                   (ignore-errors (progn (length s) t))))
                            samples)
                           nil))
         (latest-stack (let ((latest (car (last safe-samples))))
                         (supervisor-proper-list-safe latest)))
         (unverified (current-unverified-file-list))
         (has-unverified (and unverified t))
         (console-blocked-p
           (stack-contains-any-p latest-stack
                                 '("READ-CONSOLE-LINE" "%CONSOLE-FETCH-RECORDS"
                                   "CLI-READ-LINE" "CLI-READ-INPUT" "COLLECT-PASTED-INPUT")))
         (frozen-stack-p (stacks-identical-p safe-samples)))
    (cond
      ;; 1. 确定性快速路径：工具内部误入控制台读取阻塞循环 → 毫秒级立即中断/回退
      (console-blocked-p
       (if (and has-unverified (>= (supervisor-stall-count) 1))
           (values :rollback-code
                   (format nil "程序化督导检测到工具 ~A 阻塞在控制台输入循环 (~{~A~^ -> ~})，且存在未验证的代码修改"
                           tool-name (subseq latest-stack 0 (min 4 (length latest-stack)))))
           (values :abort-tool
                   (format nil "程序化督导检测到工具 ~A 在非交互上下文中阻塞等待控制台输入 (~{~A~^ -> ~})"
                           tool-name (subseq latest-stack 0 (min 4 (length latest-stack)))))))

      ;; 2. 顺延次数已达上限 → 不再继续等待，直接根据是否有未验证代码决定中断或回滚
      ((>= extensions-used (supervisor-max-extensions-limit))
       (if has-unverified
           (values :rollback-code
                   (format nil "工具 ~A 已连续顺延 ~D 次（累计 ~,1F 秒无进展），自动回滚未验证代码"
                           tool-name extensions-used elapsed-sec))
           (values :abort-tool
                   (format nil "工具 ~A 已连续顺延 ~D 次（累计 ~,1F 秒无进展，栈帧: ~{~A~^ -> ~}）"
                           tool-name extensions-used elapsed-sec
                           (subseq latest-stack 0 (min 4 (length latest-stack)))))))

      ;; 3. 调用栈在多次采样间明显变化（非原地死循环） → 程序化直接顺延窗口，避免误杀合法长任务
      ;; 快速顺延上限取「2 次」与配置上限的较小者：既保留「栈明显推进时先短暂顺延观察」的原意，
      ;; 又保证用户把 *supervisor-max-extensions* 调小时不会被这个硬编码分支越过。
      ((and (not frozen-stack-p) (not (null latest-stack))
            (< extensions-used (min 2 (supervisor-max-extensions-limit))))
       (values :extend
               (format nil "调用栈仍在推进 (~A)，未处于同一死循环帧"
                       (or (first latest-stack) "running"))))

      ;; 4. 疑似死循环（调用栈冻结或长期无进展）→ 请督导子 Agent (LLM) 结合调用栈做裁决
      (t
       (multiple-value-bind (sub-action sub-reason)
           (consult-supervisor-subagent tool-name args-summary elapsed-sec safe-samples unverified)
         (cond
           (sub-action
            ;; 若子 Agent 要求 rollback_code 但当前其实没有未验证文件，则降级为 abort_tool
            (if (and (eq sub-action :rollback-code) (not has-unverified))
                (values :abort-tool sub-reason)
                (values sub-action sub-reason)))
           ;; 5. 子 Agent 不可用时的确定性兜底：栈完全冻结则中断（有未验证代码且多次卡死则回滚）
           (frozen-stack-p
            (if (and has-unverified (>= (supervisor-stall-count) 1))
                (values :rollback-code
                        (format nil "连续 ~D 次采样调用栈完全冻结在 (~{~A~^ -> ~})，自动回滚未验证修改"
                                (length safe-samples) (subseq latest-stack 0 (min 4 (length latest-stack)))))
                (values :abort-tool
                        (format nil "连续 ~D 次采样调用栈完全冻结在 (~{~A~^ -> ~})，无任何输出进展"
                                (length safe-samples) (subseq latest-stack 0 (min 4 (length latest-stack)))))))
           (t
            (values :extend "暂未发现确定性死锁特征，顺延观察窗口"))))))))

;;; ── 跨轮次行为死循环检测（防多轮原地鬼打墙） ─────────

(defun record-turn-tool-signature (tool-name args-line failed-or-stalled-p)
  "记录每一轮工具调用的签名，返回是否触发了「跨轮次重复死循环」（连续 3 次相同调用或连续 2 次卡死）。"
  (let* ((args-str (let ((*print-length* 20)
                         (*print-level* 3))
                     (if (stringp args-line)
                         args-line
                         (princ-to-string (or args-line "")))))
         (sig (format nil "~A:~A" tool-name
                      (subseq args-str 0 (min 80 (length args-str))))))
    ;; 防御：顶层被误设为非列表或点对列表时归零；同时剔除历史中的脏元素（非列表、点对或 :sig 非字符串）。
    ;; listp 对点对列表也返回 t，只判断 listp 会让 remove-if-not/length/getf 抛类型错误并逃逸出本函数，
    ;; 工具循环被观测逻辑反向打断。故顶层与元素都先用 length 探针确认是正规列表，与其它记录环的防御一致。
    (setf *supervisor-turn-history*
          (remove-if-not (lambda (item)
                           (and (listp item)
                                (ignore-errors (progn (length item) t))
                                (stringp (getf item :sig))))
                         (if (and (listp *supervisor-turn-history*)
                                  (ignore-errors
                                    (progn (length *supervisor-turn-history*) t)))
                             *supervisor-turn-history*
                             nil)))
    (push (list :sig sig :bad failed-or-stalled-p) *supervisor-turn-history*)
    (when (> (length *supervisor-turn-history*) 8)
      (setf *supervisor-turn-history* (subseq *supervisor-turn-history* 0 8)))
    (let* ((top3 (subseq *supervisor-turn-history* 0 (min 3 (length *supervisor-turn-history*))))
           (same-3-p (and (= (length top3) 3)
                          (every (lambda (item) (string= (getf item :sig) sig)) top3)))
           ;; 连续 2 次同签名调用且两次均处于卡死/失败态，也视为跨轮次原地鬼打墙
           (same-2-stalled-p
             (and failed-or-stalled-p
                  (>= (length top3) 2)
                  (every (lambda (item)
                           (and (getf item :bad)
                                (string= (getf item :sig) sig)))
                         (subseq top3 0 2)))))
      (or same-3-p same-2-stalled-p))))

(defparameter *supervisor-intervention-log-max* 50
  "督导干预日志环的最大条目数，防止长时间会话无限增长。")

(defvar *supervisor-intervention-log* nil
  "最近若干次督导干预的结构化记录（最新在前），供自测与失败样本回放取证。")

(defun record-supervisor-intervention (tool-name args-line rolled-files)
  "把一次督导干预结构化写入内存环（最新在前），供事后自测与失败样本回放。
tool-name / args-line 可为任意类型；这里只做安全截断，绝不因入参异常中断干预主流程。"
  (handler-case
      (let* ((max-len (if (and (integerp *supervisor-intervention-log-max*)
                               (plusp *supervisor-intervention-log-max*))
                          *supervisor-intervention-log-max*
                          50))
             (args-str (let ((*print-length* 20)
                             (*print-level* 3))
                         (princ-to-string (or args-line ""))))
             (entry (list :tool (if (stringp tool-name)
                                    tool-name
                                    (princ-to-string tool-name))
                          :args (subseq args-str 0 (min 120 (length args-str)))
                          :rolled (supervisor-proper-list-safe rolled-files)
                          :ticks (let ((n *worker-progress-ticks*))
                                   (if (realp n) n 0)))))
        ;; 防御：干预日志环被外部误设为点对列表或非列表时先归一为空环；
        ;; 否则下方 length 会抛类型错误并被外层 handler-case 吞掉，
        ;; 入口持续返回 nil 且干预日志永久停更，失败样本回放取证全部丢失。
        (unless (and (listp *supervisor-intervention-log*)
                     (ignore-errors (progn (length *supervisor-intervention-log*) t)))
          (setf *supervisor-intervention-log* nil))
        (record-supervisor-recovery-outcome tool-name rolled-files)
        (push entry *supervisor-intervention-log*)
        (when (> (length *supervisor-intervention-log*) max-len)
          (setf *supervisor-intervention-log*
                (subseq *supervisor-intervention-log* 0 max-len)))
        entry)
    (error () nil)))

(defun supervisor-intervention-log-snapshot (&key (limit 10))
  "返回最近 limit 条督导干预记录（最新在前），供 eval_lisp 自测与回放使用。
limit 非法时回退 10，且不超过当前记录总数。
listp 对点对列表也返回 t，故先用 length 探针确认是正规列表；否则 subseq/length
会抛错并被外层 ignore-errors 吞掉，健康报告将静默丢失全部干预日志。"
  (let* ((n (if (and (integerp limit) (plusp limit)) limit 10))
         (log (if (and (listp *supervisor-intervention-log*)
                       (ignore-errors (progn (length *supervisor-intervention-log*) t)))
                  *supervisor-intervention-log*
                  nil)))
    (subseq log 0 (min n (length log)))))

(defun supervisor-watchdog-health-report (&optional (limit 5))
  "只读：把上一次会话归档的干预恢复摘要、最近 limit 条结构化干预日志与判定环直方图
合成一份守望健康报告，补齐「干预记录 -> 归档摘要 -> 可查询」闭环的最后一环。
各全局被误设为异常类型时一律按空值归一，不写盘、不抛错，供一条命令直接查询。"
  (let* ((n (if (and (integerp limit) (plusp limit)) limit 5))
         (summary (let ((s *supervisor-last-session-recovery-summary*))
                    (if (and (listp s) (ignore-errors (progn (length s) t)))
                        s
                        nil)))
         (log (let ((snap (ignore-errors (supervisor-intervention-log-snapshot :limit n))))
                (if (listp snap) snap nil)))
         (hist (let ((h (ignore-errors
                          (supervisor-decision-trace-histogram *supervisor-decision-trace*))))
                 (if (listp h) h nil))))
    (list :schema-version (supervisor-replay-schema-version-safe)
          :last-session-recovery summary
          :has-last-session (and summary t)
          :recent-interventions log
          :trace-histogram hist)))

(defun supervisor-watchdog-health-self-check ()
  "加载期只读自检：确认健康报告在摘要为空、日志非列表、判定环异常时仍返回含四个键的 plist。
不写盘、不抛错；全部符合时返回 t，否则打印断言名与期望/实际。"
  (let* ((report (ignore-errors (supervisor-watchdog-health-report)))
         (checks (list (list "报告可解析" t (and (listp report) t))
                       (list "含摘要键" t (and report (member :last-session-recovery report) t))
                       (list "含日志键" t (and report (member :recent-interventions report) t))
                       (list "含直方图键" t (and report (member :trace-histogram report) t))))
         (failed 0))
    (dolist (c checks)
      (unless (equal (second c) (third c)) (incf failed)))
    (when (or (plusp failed) (supervisor-self-check-verbose-p))
      (dolist (c checks)
        (format t "~&健康报告自检 ~A: 期望=~A 实际=~A~%"
                (first c) (second c) (third c)))
      (format t "~&健康报告自检完成: ~D/~D 通过~%"
              (- (length checks) failed) (length checks)))
    (zerop failed)))

(ignore-errors (supervisor-watchdog-health-self-check))

(defun maybe-intervene-turn-loop (tool-name args-line)
  "当检测到跨轮次重复死循环时，生成督导干预提示（必要时自动回滚未验证代码）。"
  (let ((rolled nil))
    (when (and (fboundp 'unverified-lisp-backups-p)
               (funcall 'unverified-lisp-backups-p)
               (fboundp 'rollback-unverified-lisp-files))
      (setf rolled (handler-case
                       (funcall 'rollback-unverified-lisp-files
                                (format nil "跨轮次重复调用 ~A 陷入死循环" tool-name))
                     (error () nil))))
    (record-supervisor-intervention tool-name args-line rolled)
    (format nil "<supervisor-intervention>~%## [督导子 Agent 强制干预] 检测到跨轮次死循环~%你已经连续多轮（至少 2 轮）以几乎相同的参数调用工具 `~A` (`~A`)。~A~%请立即停止重复相同的调用方式！如果是自测代码卡住，请改用纯函数输入参数测试，不要在 eval_lisp 中直接调用会阻塞等待控制台的交互函数。~%</supervisor-intervention>"
            tool-name
            args-line
            (if (and rolled (listp rolled))
                (format nil "~%督导器已程序化自动回滚了刚修改的 ~D 个未验证文件：~{~A~^, ~}。" (length rolled) rolled)
                ""))))
