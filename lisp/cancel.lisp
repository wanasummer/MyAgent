;;;; lisp/cancel.lisp
;;;; 对话中断控制：Agent 执行期间按 ESC 立即取消当前任务，但保留已产生的上下文调用链。
;;;;
;;;; 设计要点：
;;;; 1) LLM 请求放到后台线程执行，主线程每 50ms 轮询一次控制台输入队列；
;;;;    检测到 ESC 就把本次任务标记为「已中断」，丢弃后台请求的返回结果。
;;;; 2) 后台线程不强行终止（避免在 curl / 文件 IO 中途破坏进程状态），
;;;;    它会在请求自然结束后安静退出，结果直接丢弃。
;;;; 3) 取消时不会清空 *session-history*，已完成轮次的 assistant / tool_result
;;;;    全部保留，下一次提问直接接着这条调用链继续。

(in-package :cl-user)

(declaim (special *supervisor-enabled*
                  *supervisor-soft-stall-seconds*
                  *supervisor-sample-interval*
                  *supervisor-sample-count*
                  *supervisor-stall-count*))

(defvar *agent-busy* nil
  "run-agent 是否正在执行中（由 run-agent 动态绑定为 T）。")

(defvar *agent-cancel-requested* nil
  "本次 Agent 任务是否已被用户中断（ESC 或 Ctrl+C 等外部信号）。")

(defvar *agent-cancel-source* nil
  "本次中断的来源关键字（:escape / :interrupt / :timeout / :supervisor），未中断时为 NIL。")

(defparameter *cancel-poll-interval* 0.05
  "等待模型响应与工具执行期间检测 ESC 的轮询间隔（秒）。")

(defparameter *eval-lisp-timeout-seconds* 15
  "eval_lisp 工具单次求值的最大超时秒数（防止死循环或阻塞读控制台导致永久卡死）。")

(defparameter *default-tool-timeout-seconds* 30
  "普通工具单次执行的最大超时秒数。")

(defparameter *cancel-poll-interval-max* 0.5
  "ESC / 超时轮询间隔的上限（秒）：配置值过大时钳制到该值。")

(defparameter *cancel-poll-interval-min* 0.005
  "ESC / 超时轮询间隔的下限（秒）：配置值过小时钳制到该值，避免轮询线程空转抢占 CPU。")

(defun cancel-poll-interval-seconds ()
  "返回合法的 ESC / 超时轮询间隔（秒）。
除校验为正实数外还设上下限：*cancel-poll-interval* 被误配成数秒时，
ESC 响应与工具超时判定都会被同步拉长，用户按 ESC 后长时间无反应；
被误配成极小值（如 1e-9）时 SLEEP 几乎不让出 CPU，主线程空转反而拖慢
工作线程与控制台读取。非数值 / 非正数一律退回 0.05。"
  (let* ((v (if (boundp '*cancel-poll-interval*) (symbol-value '*cancel-poll-interval*) 0.05))
         ;; 上限本身也可能被用户改配置：非数值 / 非正数时若直接参与 MIN，
         ;; 会在每次轮询都抛类型错误，使 ESC 响应与工具超时判定彻底失效
         (max-v (if (boundp '*cancel-poll-interval-max*) (symbol-value '*cancel-poll-interval-max*) 0.5))
         ;; 下限同样做类型防护，避免下限被配坏后整条轮询路径抛错
         (min-v (if (and (boundp '*cancel-poll-interval-min*)
                         (realp *cancel-poll-interval-min*)
                         (plusp *cancel-poll-interval-min*))
                    (float *cancel-poll-interval-min* 1.0)
                    0.005))
         ;; 上限不得低于下限，否则 MAX 会重新引入空转
         (upper (max min-v
                     (if (and (realp max-v) (plusp max-v))
                         (float max-v 1.0)
                         0.5))))
    (if (and (realp v) (plusp v))
        (max min-v (min (float v 1.0) upper))
        ;; 回退值也必须落在 [min-v, upper] 内：*cancel-poll-interval-min* 被配成
        ;; 大于 0.05 时直接返回 0.05 会低于下限，与「设上下限」的契约冲突；
        ;; 默认配置下 min-v=0.005、upper=0.5，回退仍为 0.05，行为与改动前一致
        (max min-v (min 0.05 upper)))))

(defun notify-user-dim (text)
  "输出一条灰化提示：优先走 ui-dim，UI 不可用时退化为纯文本；始终立即刷出。
取消与降级路径共用此函数，避免各处重复内联 ui-dim/退化分支导致提示不一致。"
  (let ((msg (or text "")))
    (format t "~A~%"
            (if (fboundp 'ui-dim)
                (or (ignore-errors (funcall 'ui-dim msg)) msg)
                msg))
    (finish-output)
    nil))

(defun notify-user-cancel (text)
  "输出一条「本轮已中断」提示：优先走 ui-dim 灰化样式，UI 不可用时退化为纯文本。
取消路径必须保证提示可见且立即刷出，否则用户无法区分中断生效与输入被吞。"
  (notify-user-dim text))

;;; ---- 外部子进程登记表（路线图 P1：统一子进程登记与 Ctrl+C 清理）----
;;; 本层只做登记与回收，启动方（如 llm-client 的 curl）负责注册 / 注销。
;;; 环境不支持或句柄异常时全部安静降级，不影响原有取消与超时路径。
(defvar *tracked-subprocesses* nil
  "当前仍在运行的外部子进程登记表：元素为 (标识 . 进程句柄)。")

(defun tracked-subprocess-entries ()
  "只读返回登记表中有效的登记项副本（仅保留纯 cons，遇到点对尾部即停止）。
LISTP 对点对列表同样返回 T，直接交给 REMOVE-IF-NOT / DOLIST 会在非 cons 尾部
抛类型错误；本函数逐节点遍历，既不抛错，也不丢弃点对尾部之前的有效登记项，
避免热重载或 eval_lisp 写坏登记表后 Ctrl+C 回收整段静默失效。纯函数：不修改
登记表，返回新列表，可安全用于清理与去重路径。"
  (let ((out nil)
        (tail *tracked-subprocesses*))
    (loop while (consp tail)
          do (let ((entry (car tail)))
               (when (consp entry)
                 (push entry out)))
             (setf tail (cdr tail)))
    (nreverse out)))

;;; ---- 取消事件时间线（前沿观测能力：取消 / 中断的可复盘轨迹）----
;;; 取消路径原先只对用户输出一行提示，事后无法回答「这轮为何被取消、
;;; 当时是否回收了子进程、残留几个」；这里用定长环形缓冲记录最近事件，
;;; 记录函数永不抛异常，只读查询不修改状态，删除本层即完全回退。
(defvar *cancel-event-log* nil
  "最近的取消事件（新的在前）：元素为 plist，含 :at / :phase / :source / :residual。")

(defparameter *cancel-event-log-limit* 32
  "取消事件环形的最大保留条数，超出后丢弃最旧记录。")

(defparameter *cancel-residual-id-limit* 8
  "单条取消事件最多保留的残留子进程标识数量。")

(defun cancel-normalize-residual-ids (ids)
  "把候选残留标识归一为去重、最多 8 条、仅含非空字符串的新列表。
纯函数：不修改入参，输入非列表、点对列表或含非字符串项时安静跳过，绝不抛错。"
  ;; LISTP 对点对列表（如 ("curl" . "x")）同样返回 T，DOLIST 会在非 cons 尾部
  ;; 抛类型错误；取消清理路径未包 ignore-errors，一旦抛出会连带中断
  ;; reset-cancel-state 与 Ctrl+C 的回收流程。这里先用 LAST 校验是否纯列表，
  ;; 损坏值安静返回 NIL，守住「绝不抛错」契约
  (when (and (listp ids)
             (ignore-errors (null (cdr (last ids)))))
    (let ((seen nil) (out nil) (count 0)
          ;; 上限变量可能被热重载或 eval_lisp 改坏：直接参与 < 比较会抛类型错误，
          ;; 而本函数的契约是「绝不抛错」；且调用点 cancel-residual-tag-snapshot
          ;; 在 record-cancel-event 的 ignore-errors 之外求值，一旦抛出会连带
          ;; 中断 reset-cancel-state 的新任务初始化，故此处独立兜底到 8
          (limit (if (and (boundp '*cancel-residual-id-limit*)
                          (integerp *cancel-residual-id-limit*)
                          (plusp *cancel-residual-id-limit*))
                     *cancel-residual-id-limit*
                     8)))
      (dolist (id ids)
        (when (and (stringp id) (< count limit))
          (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) id)))
            (when (and (plusp (length s))
                       (not (member s seen :test #'string=)))
              (push s seen)
              (push s out)
              (incf count)))))
      (nreverse out))))

(defun record-cancel-event (phase source &key residual residual-ids tool-index budget-remaining)
  "记录一条取消事件并返回该记录；任何异常都安静吞掉，绝不阻断取消流程。
PHASE 为 :requested / :repeat / :reset / :cleanup 等阶段标记，SOURCE 为取消来源关键字。
RESIDUAL-IDS 为清理后仍存活的子进程标识，统一归一为去重、限长 8、仅字符串。
TOOL-INDEX 与 BUDGET-REMAINING 为可选的工具调用序号与预算剩余，非负整数才落盘。"
  (ignore-errors
    (let ((entry (list :at (get-universal-time)
                       :phase phase
                       :source source
                       :residual (and (integerp residual) residual)
                       :residual-ids (cancel-normalize-residual-ids residual-ids)
                       :tool-index (and (integerp tool-index)
                                        (not (minusp tool-index))
                                        tool-index)
                       :budget-remaining (and (integerp budget-remaining)
                                              (not (minusp budget-remaining))
                                              budget-remaining)))
          (limit (if (and (boundp '*cancel-event-log-limit*)
                          (integerp *cancel-event-log-limit*)
                          (plusp *cancel-event-log-limit*))
                     *cancel-event-log-limit*
                     32)))
      (setf *cancel-event-log*
            (if (and (listp *cancel-event-log*)
                     (ignore-errors
                       (null (cdr (last *cancel-event-log*)))))
                (cons entry *cancel-event-log*)
                (list entry)))
      (when (ignore-errors (> (length *cancel-event-log*) limit))
        (setf *cancel-event-log*
              (subseq *cancel-event-log* 0 limit)))
      entry)))

(defun recent-cancel-events (&optional (n 10))
  "只读返回最近 N 条取消事件（新的在前）；参数非法或日志损坏时返回 NIL。"
  (when (and (integerp n) (plusp n) (listp *cancel-event-log*))
    (ignore-errors
      (subseq *cancel-event-log* 0 (min n (length *cancel-event-log*))))))

(defun recent-cancel-residual-ids (&optional (n 10))
  "只读汇总最近 N 条取消事件中残留的子进程标识（新的在前、去重、限长 8）。
纯函数：不修改事件簿与登记表；参数非法时返回 NIL，单条记录损坏只跳过该条。"
  (when (and (integerp n) (plusp n) (listp *cancel-event-log*))
    (ignore-errors
      (let ((ids nil))
        (dolist (entry (subseq *cancel-event-log* 0
                               (min n (length *cancel-event-log*))))
          (when (listp entry)
            (let ((one (getf entry :residual-ids)))
              ;; 单条事件的 :residual-ids 可能是点对或含非字符串项：原实现直接 APPEND
              ;; 原始副本会让汇总列表整体退化为点对，末尾归一因「非纯列表」
              ;; 返回 NIL，连其他正常事件的残留标识也被一并丢弃；逐条归一后
              ;; 再拼接，损坏事件安静跳过且不牵连正常事件
              (when (listp one)
                (setf ids (append ids (cancel-normalize-residual-ids one)))))))
        (cancel-normalize-residual-ids ids)))))

(defun cancel-residual-id-fingerprints-from (entries)
  "把取消事件列表归并为 (标识 次数 首次事件序号) 行；纯函数，不改入参。
同一事件内的重复标识先按归一规则去重；事件序号 1 基，1 表示列表首条。
排序：次数降序，同次数按首次出现的事件序号升序；入参非列表时返回 NIL。"
  (when (and (listp entries)
             (ignore-errors (null (cdr (last entries)))))
    (let ((table nil) (index 0))
      (dolist (entry entries)
        (incf index)
        (when (listp entry)
          (dolist (id (cancel-normalize-residual-ids (getf entry :residual-ids)))
            (let ((cell (assoc id table :test #'string=)))
              (if cell
                  (incf (cadr cell))
                  (push (list id 1 index) table))))))
      (stable-sort (nreverse table)
                   (lambda (a b)
                     (if (/= (cadr a) (cadr b))
                         (> (cadr a) (cadr b))
                         (< (caddr a) (caddr b))))))))

(defun cancel-residual-id-fingerprints (&optional (n 10))
  "只读归并最近 N 条取消事件的残留标识，返回 (标识 次数 首次事件序号) 列表。
参数非法或事件簿损坏时返回 NIL；不修改事件簿与登记表。"
  (when (and (integerp n) (plusp n) (listp *cancel-event-log*))
    (ignore-errors
      (cancel-residual-id-fingerprints-from
       (subseq *cancel-event-log* 0 (min n (length *cancel-event-log*)))))))

(defun cancel-residual-fingerprint-report (&optional (n 10))
  "只读输出最近 N 条取消事件的残留标识指纹摘要，每行「标识<TAB>次数<TAB>首次序号」。
无残留或参数非法时返回 NIL，不写盘。"
  (let ((rows (cancel-residual-id-fingerprints n)))
    (when rows
      (with-output-to-string (out)
        (dolist (row rows)
          (format out "~A~C~D~C~D~%"
                  (first row) #\Tab (second row) #\Tab (third row)))))))

(defun cancel-budget-cross-attribution-from (entries)
  "纯函数：把取消事件列表归因为阶段分布与预算临界占比，不修改入参。
预算剩余为整数且 <= 1 记为临界；返回 plist，含 :total :budgeted :critical
:critical-ratio 与 :phases（((阶段 . 次数) ...)，按首次出现排序）。
入参为空或非列表时返回 NIL。"
  (when (and (listp entries)
             entries
             (ignore-errors (null (cdr (last entries)))))
    (let ((total 0) (budgeted 0) (critical 0) (phases nil))
      (dolist (entry entries)
        (when (listp entry)
          (incf total)
          (let ((phase (getf entry :phase))
                (remaining (getf entry :budget-remaining)))
            (when phase
              (let ((cell (assoc phase phases)))
                (if cell
                    (incf (cdr cell))
                    (push (cons phase 1) phases))))
            (when (and (integerp remaining) (not (minusp remaining)))
              (incf budgeted)
              (when (<= remaining 1) (incf critical))))))
      (list :total total
            :budgeted budgeted
            :critical critical
            :critical-ratio (if (plusp budgeted)
                                (/ (float critical) budgeted)
                                0.0)
            :phases (nreverse phases)))))

(defun cancel-budget-cross-attribution (&optional (n 10))
  "只读归因最近 N 条取消事件的阶段分布与预算临界占比；不修改事件簿与登记表。"
  (when (and (integerp n) (plusp n) (listp *cancel-event-log*))
    (ignore-errors
      (cancel-budget-cross-attribution-from
       (subseq *cancel-event-log* 0 (min n (length *cancel-event-log*)))))))

(defun cancel-budget-cross-attribution-report (&optional (n 10))
  "只读输出最近 N 条取消事件的阶段分布与预算临界占比；无事件或参数非法返回 NIL。"
  (let ((report (cancel-budget-cross-attribution n)))
    (when report
      (with-output-to-string (out)
        (format out "total=~D budgeted=~D critical=~D ratio=~F~%"
                (getf report :total)
                (getf report :budgeted)
                (getf report :critical)
                (getf report :critical-ratio))
        (dolist (cell (getf report :phases))
          (format out "phase=~A~Ccount=~D~%" (car cell) #\Tab (cdr cell)))))))

(defun cancel-budget-cross-attribution-selftest ()
  "纯函数自检：预算剩余 0/1/5 三条事件应得临界占比 2/3 与阶段计数各 1。"
  (ignore-errors
    (let* ((sample (list (list :phase :requested :budget-remaining 0)
                         (list :phase :repeat :budget-remaining 1)
                         (list :phase :cleanup :budget-remaining 5)))
           (report (cancel-budget-cross-attribution-from sample)))
      (and report
           (= (getf report :total) 3)
           (= (getf report :budgeted) 3)
           (= (getf report :critical) 2)
           (< (abs (- (getf report :critical-ratio)
                      (/ 2.0 3.0)))
              0.0001)
           (= (cdr (assoc :requested (getf report :phases))) 1)
           (= (cdr (assoc :repeat (getf report :phases))) 1)
           (= (cdr (assoc :cleanup (getf report :phases))) 1)
           (null (cancel-budget-cross-attribution-from nil))))))

(defun cancel-budget-critical-advice-from (entries)
  "纯函数：对预算剩余为整数且 <=1 的取消事件按阶段生成只读收敛建议。
返回 plist，含 :critical（命中事件数）、:advice（每个临界阶段一条建议）、
:hit-count（建议命中次数，与临界事件数一致）；入参非列表或无临界事件返回 NIL。"
  (when (and (listp entries)
             entries
             (ignore-errors (null (cdr (last entries)))))
    (let ((critical 0) (phases nil))
      (dolist (entry entries)
        (when (listp entry)
          (let ((phase (getf entry :phase))
                (remaining (getf entry :budget-remaining)))
            (when (and (integerp remaining)
                       (not (minusp remaining))
                       (<= remaining 1))
              (incf critical)
              (let ((cell (assoc phase phases)))
                (if cell
                    (incf (cdr cell))
                    (push (cons phase 1) phases)))))))
      (when (plusp critical)
        (list :critical critical
              :hit-count critical
              :advice (mapcar (lambda (cell)
                                (format nil "阶段 ~A 预算临界，建议提前收敛工具调用并预留收尾预算"
                                        (car cell)))
                              (nreverse phases)))))))

(defun cancel-budget-critical-advice (&optional (n 10))
  "只读返回最近 N 条取消事件的预算临界收敛建议；不修改事件簿与登记表。"
  (when (and (integerp n) (plusp n) (listp *cancel-event-log*))
    (ignore-errors
      (cancel-budget-critical-advice-from
       (subseq *cancel-event-log* 0 (min n (length *cancel-event-log*)))))))

(defun cancel-budget-critical-advice-report (&optional (n 10))
  "只读输出最近 N 条取消事件的临界收敛建议，每行一条并附命中次数；无事件返回 NIL。"
  (let ((report (cancel-budget-critical-advice n)))
    (when report
      (with-output-to-string (out)
        (dolist (line (getf report :advice))
          (format out "~A~%" line))
        (format out "hit-count=~D~%" (getf report :hit-count))))))

(defun cancel-budget-critical-advice-selftest ()
  "纯函数自检：三条同阶段事件中两条临界，应得一条建议与命中次数 2。"
  (ignore-errors
    (let* ((sample (list (list :phase :requested :budget-remaining 0)
                         (list :phase :requested :budget-remaining 1)
                         (list :phase :requested :budget-remaining 5)))
           (report (cancel-budget-critical-advice-from sample)))
      (and report
           (= (getf report :critical) 2)
           (= (getf report :hit-count) 2)
           (= (length (getf report :advice)) 1)
           (stringp (first (getf report :advice)))
           (null (cancel-budget-critical-advice-from nil))))))

(defun cancel-residual-fingerprint-selftest ()
  "纯函数自检：三条样例事件（两个相同标识、一个不同标识）应归并成两行。
返回 T 表示通过，失败或异常返回 NIL；不修改事件簿、不写盘。"
  (ignore-errors
    (let* ((sample (list (list :phase :requested :residual-ids '("curl-1"))
                         (list :phase :repeat :residual-ids '("curl-1" ""))
                         (list :phase :cleanup :residual-ids '("node-2"))))
           (rows (cancel-residual-id-fingerprints-from sample)))
      (and (= (length rows) 2)
           (string= (first (first rows)) "curl-1")
           (= (second (first rows)) 2)
           (= (third (first rows)) 1)
           (string= (first (second rows)) "node-2")
           (= (second (second rows)) 1)
           (= (third (second rows)) 3)
           (equal rows (cancel-residual-id-fingerprints-from sample))
           (null (cancel-residual-id-fingerprints-from '()))))))

(defun register-subprocess (tag process)
  "登记一个外部子进程并返回登记项；TAG 或 PROCESS 为空时直接返回 NIL。
标识用于日志与回收诊断，句柄需支持 uiop 的终止 / 等待接口。"
  (when (and tag process)
    (let ((entry (cons tag process)))
      ;; 同一进程句柄重复登记会让 cleanup-tracked-subprocesses 对同一句柄
      ;; 执行两次 terminate，第二次可能直接抛错并干扰其余残留进程的回收；
      ;; 调用方（如流式 curl 的重试路径）可能忘记成对注销，这里按句柄去重
      ;; 去重命中时必须返回表中既有的 entry（而不是本次新建的 cons）：
      ;; unregister-subprocess 用 eq 在表内查找，返回游离 entry 会让后续注销
      ;; 静默失败，残留登记项使登记表持续增长并重复回收同一句柄
      ;; 登记表可能被热重载或 eval_lisp 改成非列表：直接对非列表执行 FIND / PUSH
      ;; 会抛类型错误，把「登记子进程」这条底层路径变成工具执行失败的来源，
      ;; 且坏表会让 Ctrl+C 的 cleanup-tracked-subprocesses 遍历失败、残留子进程漏杀；
      ;; 这里先归一为合法列表，损坏时按空表重建，保证登记与后续回收都不中断
      (let ((table (tracked-subprocess-entries)))
        (or (find process table :key #'cdr :test #'eq)
            (progn
              (setf *tracked-subprocesses* (cons entry table))
              entry))))))

(defun unregister-subprocess (entry)
  "从登记表移除 ENTRY（进程已自然退出或已被回收），重复注销无副作用。"
  (when entry
    ;; 这里必须用非破坏性的 REMOVE 而不是 DELETE：cleanup-tracked-subprocesses
    ;; 先绑定 pending 到同一列表再逐项回收，工作线程在此期间自然结束并调用本函数
    ;; 注销；DELETE 会就地改写共享 cons 的 cdr，使 pending 的遍历跳过后续条目，
    ;; 残留子进程因此被静默漏杀。REMOVE 只替换表头，绝不改动共享结构。
    (let ((table (and (listp *tracked-subprocesses*) *tracked-subprocesses*)))
      ;; 点对列表会让 REMOVE 抛类型错误：本函数在后台工作线程自然退出路径调用，
      ;; 抛出会打断收尾清理；失败时也不能把表整体置空，否则其余存活句柄被永久遗忘
      (when table
        (multiple-value-bind (next ok)
            (handler-case (values (remove entry table :test #'eq) t)
              (error () (values nil nil)))
          (when ok
            (setf *tracked-subprocesses* next))))))
  nil)

(defvar *cleanup-residual-tags* nil
  "最近一次 cleanup-tracked-subprocesses 后仍存活子进程的标签（已归一，最多 8 个）。")

(defun cancel-residual-tag-snapshot ()
  "只读返回最近一次清理后仍存活的子进程标识快照（去重、限长 8、仅字符串）。
纯函数：只复制全局快照再归一，不修改登记表与快照本身。"
  (let ((ids (and (boundp '*cleanup-residual-tags*)
                  (listp *cleanup-residual-tags*)
                  (copy-list *cleanup-residual-tags*))))
    (cancel-normalize-residual-ids ids)))

(defun cleanup-tracked-subprocesses ()
  "回收登记表中所有残留子进程：先请求终止（urgent），再尽力等待回收。
返回清理后仍存活的子进程数（无存活查询能力时恒为 0）；任何异常都被吞掉，
绝不阻断取消、超时或重新开始提问的流程。"
  ;; 登记表可能被热重载或 eval_lisp 改成非列表：DOLIST / SET-DIFFERENCE
  ;; 会在非列表上抛类型错误，被 report-subprocess-residuals 的 ignore-errors
  ;; 吞掉后表现为「Ctrl+C 后残留子进程未回收」却没有任何提示；这里与
  ;; register-subprocess / unregister-subprocess 保持同一归一策略，损坏按空表处理
  ;; 表内元素还可能被改成非 cons（如原子）：下方 DOLIST 对每个 entry 取 cdr
  ;; 会抛类型错误，被 report-subprocess-residuals 的 ignore-errors 吞掉后
  ;; 表现为「清理没有报错但残留子进程一个都没回收」；这里与上方非列表归一
  ;; 保持同一策略，只保留 cons 项参与回收，损坏项被跳过且绝不阻断取消流程
  (let ((pending (tracked-subprocess-entries))
        ;; uiop 包未加载时 find-symbol 会抛 package 错误并冲出本函数，
        ;; 与「任何异常都被吞掉、绝不阻断取消流程」的契约冲突，统一兜底
        (kill (ignore-errors (find-symbol "TERMINATE-PROCESS" :uiop)))
        (wait (ignore-errors (find-symbol "WAIT-PROCESS" :uiop)))
        ;; 缺少存活查询能力时，只有 WAIT-PROCESS 明确成功返回才能把条目视为已回收；
        ;; 等待失败或两个接口都缺失时一律保留登记项，避免未确认死亡的句柄被永久遗忘
        (reclaimed nil))
    ;; 这里不能先把登记表整体置空：末尾「只剔除本轮确认已死的条目」逻辑
    ;; 依赖表内仍存在 pending 条目，置空后 set-difference 恒为空操作，
    ;; terminate 后仍存活的子进程会被永久遗忘、再也不会被重试回收（句柄泄漏）。
    ;; 保留表内容，末尾按存活查询精确剔除死条目即可，同时天然保留清理期间新登记的进程。
    (let ((residual 0)
          (tags nil)
          (alive (ignore-errors (find-symbol "PROCESS-ALIVE-P" :uiop))))
      (dolist (entry pending)
        (let ((proc (cdr entry)))
          (when proc
            (when (and kill (fboundp kill))
              (ignore-errors (funcall kill proc :urgent t)))
            ;; 不再无条件调用 uiop:wait-process：该接口没有超时参数，
            ;; terminate 静默失败（句柄异常 / 平台差异）时等待会永久阻塞，
            ;; 与「清理绝不阻断取消流程」的契约冲突。改为有上限的存活轮询。
            (let ((waited 0))
              (loop
                (when (or (not (and alive (fboundp alive)))
                          (not (ignore-errors (funcall alive proc))))
                  (return))
                (when (>= waited 30) (return))
                (incf waited)
                (sleep 0.01)))
            ;; 仅当运行时缺少存活查询能力时才退回阻塞等待，风险已在上面注明
            (when (and wait (fboundp wait) (not (and alive (fboundp alive))))
              (when (ignore-errors (funcall wait proc) t)
                (push entry reclaimed)))
            ;; 回收后仍存活的进程计入残留数：返回值从恒为 0 改成真实计数，
            ;; 上层可据此判断子进程清理是否彻底，而不是静默吞掉失败
            ;; 存活查询本身抛错时按「仍存活」保守处理，与下方 dead 判定口径一致：
            ;; 否则查询异常的句柄既不进残留计数也不告警，却被永久保留在登记表，
            ;; 表现为「无残留提示但登记表持续增长、清理永不收敛」
            (when (and alive (fboundp alive)
                       (handler-case (funcall alive proc)
                         (error () t)))
              (incf residual)
              (when (car entry)
                (push (car entry) tags))))))
      ;; 已回收的句柄若继续留在登记表，会被每次 reset-cancel-state 重复 terminate；
      ;; 调用方忘记成对注销（本函数存在的理由）时登记表还会无界增长。这里只剔除
      ;; 本轮确认已死的条目，清理期间新登记的与仍存活的进程都保留，查询报错按存活处理
      (let ((dead (if (and alive (fboundp alive))
                      (remove-if-not (lambda (entry)
                                   (let ((proc (cdr entry)))
                                     (and proc
                                          (null (handler-case (funcall alive proc)
                                                  (error () t))))))
                                 pending)
                      (nreverse reclaimed))))
        (when dead
          ;; 清理期间登记表也可能被并发改写为损坏值：再次归一，避免
          ;; SET-DIFFERENCE 在非列表上抛错导致残留表永久失修
          (let ((current (if (listp *tracked-subprocesses*)
                             *tracked-subprocesses*
                             nil)))
            (setf *tracked-subprocesses*
                  (set-difference current dead :test #'eq)))))
      (setf *cleanup-residual-tags*
            (cancel-normalize-residual-ids (nreverse tags)))
      residual)))

(defun report-subprocess-residuals ()
  "回收登记表中的残留子进程并输出可诊断告警，返回残留数（清理失败退回 0，并显式告警「无法确认残留」以免与零残留混淆）。
把「回收 + 残留提示」收敛为单一入口：reset-cancel-state 与 request-cancel
原先各自内联一份 residual 判断，口径容易漂移（一处改了提示、另一处忘改）。"
  (let* ((cleanup-ok t)
         (residual (handler-case (cleanup-tracked-subprocesses)
                     (serious-condition () (setf cleanup-ok nil) nil))))
    ;; 清理本身抛错时旧实现经 ignore-errors 得到 NIL 再折算成 0，与「清理成功且
    ;; 无残留」同形：既无告警、事件簿也记 0 残留，复盘会误判子进程已彻底回收。
    ;; 这里显式区分「未知」与「零残留」，返回值仍保持非负整数契约
    (unless cleanup-ok
      (notify-user-dim
       "  警告：子进程清理过程异常，无法确认是否仍有残留进程，请检查网络或文件句柄"))
    (when (and (integerp residual) (plusp residual))
      (notify-user-dim
       (format nil "  警告：仍有 ~D 个外部子进程未回收，可能继续占用网络或文件句柄"
               residual)))
    (if (integerp residual) residual 0)))

(defun record-subprocess-cleanup-event (phase source)
  "顺序执行子进程回收并记录一条带残留快照的取消事件，返回残留数。
CL 不保证关键字实参的求值顺序：若快照先于回收求值，事件簿会记录上一次
清理的旧残留标识，导致「按了 ESC / Ctrl+C 后到底还剩几个子进程」无法复盘。
把回收与快照收敛到单一函数内显式顺序求值即可消除该不确定性。"
  (let ((residual (report-subprocess-residuals))
        (ids (cancel-residual-tag-snapshot)))
    (record-cancel-event phase source
                         :residual residual
                         :residual-ids ids)
    residual))

(defvar *ctrl-c-handler-installed* nil
  "Ctrl+C（SIGINT）取消处理器是否已安装，避免每次新任务重复安装。")

(defun install-ctrl-c-cancel-handler ()
  "把 Ctrl+C（SIGINT）接入统一取消通道：仅安装一次，任何失败都安静降级。
安装成功后按 Ctrl+C 等价于 request-cancel :source :interrupt 并回收子进程；
平台不支持信号捕获时保持运行时默认行为，绝不让安装过程抛错阻断任务启动。"
  #+sbcl
  (unless *ctrl-c-handler-installed*
    (ignore-errors
      (let ((enable (find-symbol "ENABLE-INTERRUPT" :sb-sys))
            (sigint (find-symbol "SIGINT" :sb-unix)))
        (when (and enable sigint (fboundp enable) (boundp sigint))
          (funcall enable
                   (symbol-value sigint)
                   (lambda (signal code context)
                     (declare (ignore signal code context))
                     (request-cancel :source :interrupt :cleanup t)
                     nil))
          (setf *ctrl-c-handler-installed* t)))))
  nil)

(defun reset-cancel-state ()
  "开始一次新的 Agent 任务：清除上一次的中断标记。
同时丢弃控制台输入队列里残留的 ESC：上一轮用户可能连按多次 ESC，
若不清空，下一轮刚开始 poll-user-cancel 就会把它当作新中断，导致任务开局即被取消。"
  (install-ctrl-c-cancel-handler)
  (let ((prior-cancel-source *agent-cancel-source*)
        (prior-cancel-requested *agent-cancel-requested*))
    (setf *agent-cancel-requested* nil
          *agent-cancel-source* nil)
    ;; 上一轮被中断时可能留下仍在跑的外部子进程，新任务起点统一回收；
    ;; 回收后若仍有存活进程必须显式告知用户：原先把返回值直接交给 ignore-errors，
    ;; 清理失败时连一行提示都没有，表现为「按了 ESC 或 Ctrl+C 但子进程仍在跑」
    ;; 却无法与「中断根本没生效」区分，诊断时只能靠猜
    ;;
    ;; 但只有「上一轮确实被取消」或「本次回收仍有残留」时才写入事件簿：
    ;; 每个新任务都记一条 :reset 会让 32 条环形缓冲被无意义记录填满，
    ;; 真实取消事件在几十轮后被挤出，取消时间线的复盘价值随之消失
    (let ((residual (report-subprocess-residuals)))
      (when (or prior-cancel-requested prior-cancel-source
                (and (integerp residual) (plusp residual)))
        (record-cancel-event :reset prior-cancel-source
                             :residual residual
                             :residual-ids (cancel-residual-tag-snapshot)))))
  (when (and (fboundp 'cli-consume-escape-presses)
             (interactive-cancel-available-p))
    (ignore-errors (funcall 'cli-consume-escape-presses)))
  nil)

(defun agent-cancel-requested-p ()
  "本次 Agent 任务是否已被用户中断。"
  (and *agent-cancel-requested* t))

(defun interactive-cancel-available-p ()
  "当前是否具备「按 ESC 中断」的交互条件（Windows 真控制台 + 裸输入模式）。
必须同时确认 ESC 检测与消费两个函数都已绑定：cli.lisp 热重载失败或半加载时，
只看 cli-escape-watchable-p 会误判为可中断，于是进入后台线程轮询，
但 poll-user-cancel 里调用的 cli-escape-key-pending-p 缺失，永远检测不到 ESC，
表现为「用户按 ESC 无效且请求没有超时兜底」——本条校验正是为避免这种静默失效。"
  (and (fboundp 'cli-escape-watchable-p)
       (fboundp 'cli-escape-key-pending-p)
       (fboundp 'cli-consume-escape-presses)
       (ignore-errors (funcall 'cli-escape-watchable-p))
       t))

(defun cancel-source-label (source)
  "把取消来源关键字转成可读中文；未知来源退回「未知来源」而不是报错。"
  (case source
    (:escape "用户按 ESC")
    (:interrupt "Ctrl+C 中断信号")
    (:timeout "执行超时")
    (:supervisor "督导判定中止")
    (t "未知来源")))

(defun request-cancel (&key (source :escape) cleanup)
  "统一登记一次取消请求：置中断标记、记录来源、终止流式请求，CLEANUP 为真时回收子进程。
已处于取消状态时不再重复终止流式请求，但仍按 CLEANUP 补做子进程回收并返回 NIL；首次生效返回 T。
Ctrl+C 等外部信号处理只需调用本函数，即可复用同一套中断与子进程清理逻辑。"
  (if (and (not *agent-cancel-requested*) (setf *agent-cancel-requested* t))
      (progn
        (setf *agent-cancel-source* source)
        (when (fboundp 'abort-active-llm-stream)
          (ignore-errors (funcall 'abort-active-llm-stream)))
        (record-cancel-event :requested source)
        (when cleanup
          ;; Ctrl+C 信号路径原先用 ignore-errors 丢弃残留计数：用户按下 Ctrl+C 后
          ;; 子进程可能仍在运行，却与「中断根本没生效」无法区分；统一走
          ;; report-subprocess-residuals，与 reset-cancel-state 的报告口径一致；
          ;; 清理后再补一条 :cleanup 事件，携带仍存活子进程标识便于归因
          (record-subprocess-cleanup-event :cleanup source))
        t)
      ;; 已中断时不能整体跳过：先按 ESC 再按 Ctrl+C 时只有第二次带 CLEANUP，
      ;; 若在此静默返回，残留子进程将永远不会被回收；这里只补做回收与提示，
      ;; 不重复终止流式请求，也不改变「首次生效返回 T、重复取消返回 NIL」契约
      (progn
        (when cleanup
          (record-subprocess-cleanup-event :repeat source))
        nil)))

(defun poll-user-cancel ()
  "非阻塞检测用户是否按下了 ESC。返回 T 表示本次刚请求中断。"
  (when (and *agent-busy* (not *agent-cancel-requested*)
             (interactive-cancel-available-p)
             (ignore-errors (funcall 'cli-escape-key-pending-p)))
    ;; 消费掉输入队列里的 ESC，避免它残留到下一次输入时把用户刚打的字清空
    (ignore-errors (funcall 'cli-consume-escape-presses))
    (request-cancel :source :escape)))

#+sb-thread
(defun start-worker-thread (fn name)
  "在后台线程执行 FN（线程创建失败时返回 NIL）。"
  (handler-case
      (sb-thread:make-thread fn :name name)
    (error () nil)))

#-sb-thread
(defun start-worker-thread (fn name)
  (declare (ignore fn name))
  nil)

#+sb-thread
(defun stop-worker-thread (thread)
  "安全停止卡死的工作线程：先注入 error 让 unwind-protect 清理栈正常执行，超时未退再强制终止。"
  (when (and thread (ignore-errors (sb-thread:thread-alive-p thread)))
    (ignore-errors
      (sb-thread:interrupt-thread
       thread
       (lambda () (error "任务已被中断或执行超时"))))
    (dotimes (i 10)
      (declare (ignore i))
      (unless (ignore-errors (sb-thread:thread-alive-p thread))
        (return))
      (sleep 0.01))
    (when (ignore-errors (sb-thread:thread-alive-p thread))
      (ignore-errors (sb-thread:terminate-thread thread))))
  nil)

#-sb-thread
(defun stop-worker-thread (thread)
  (declare (ignore thread))
  nil)

(defun worker-threads-available-p ()
  "当前运行时是否支持后台工作线程。
call-with-cancel-polling 据此在无线程支持的平台上安静地同步执行，
避免每轮模型请求都误报「无法创建后台线程」的降级警告。"
  #+sb-thread t
  #-sb-thread nil)

(defun call-with-cancel-polling (thunk)
  "在后台线程执行 THUNK，同时在主线程轮询 ESC。
返回 (values 结果 :done) 或 (values nil :cancelled)。
非交互场景（无控制台 / 无线程支持）直接同步执行，行为与原来完全一致。"
  (if (not (and (interactive-cancel-available-p)
                (worker-threads-available-p)))
      (values (funcall thunk) :done)
      (let ((done nil)
            (value nil)
            (failure nil)
            (cancelled nil))
        (let ((thread
                (start-worker-thread
                 (lambda ()
                   (handler-case
                       (setf value (funcall thunk))
                     (serious-condition (e) (setf failure e)))
                   (setf done t)
                   nil)
                 "myagent-llm-request")))
          (if (null thread)
              ;; 线程创建失败：退化为同步执行，保证功能不中断，
              ;; 但此路径已失去 ESC 中断能力（无法 abort 流式 curl），
              ;; 必须显式告知用户，否则会误以为按 ESC 无效是程序 bug
              (progn
                (notify-user-dim "  警告：无法创建后台线程，本次模型请求无法用 ESC 中断，将阻塞到返回为止")
                (values (funcall thunk) :done))
              (progn
                (loop
                  (when done (return))
                  (when (or (agent-cancel-requested-p) (poll-user-cancel))
                    (setf cancelled t)
                    (when (fboundp 'abort-active-llm-stream)
                      (ignore-errors (funcall 'abort-active-llm-stream)))
                    (return))
                  (sleep (cancel-poll-interval-seconds)))
                (cond
                  (cancelled
                   ;; 取消路径原先完全静默：用户按 ESC 后既无提示也无日志，
                   ;; 无法区分「中断已生效」与「回车被吞」，这里补一行确认，
                   ;; 并说明上下文仍然保留，避免误以为需要重新开话题
                   (notify-user-cancel (format nil "  已中断本轮请求（~A，上下文保留，可继续提问）"
                                               (cancel-source-label *agent-cancel-source*)))
                   (values nil :cancelled))
                  (failure
                   (error failure))
                  (t
                   #+sb-thread (ignore-errors (sb-thread:join-thread thread :timeout 1))
                   (values value :done)))))))))

(defun safe-worker-progress-signature ()
  "安全读取当前工作线程的进展签名，异常或非数值时退回 0。
签名只用于判断工具是否仍在推进；一旦读取抛错或返回非数值，
下方的取消 / 超时轮询循环会直接崩溃，工具结果与督导诊断全部丢失。"
  (let ((sig (and (fboundp 'current-worker-progress-signature)
                  (ignore-errors (funcall 'current-worker-progress-signature)))))
    (if (realp sig) sig 0)))

(defun call-tool-with-cancel-and-timeout (thunk &key (timeout *default-tool-timeout-seconds*)
                                                     (tool-name "tool")
                                                     (args-summary ""))
  "在后台工作线程执行工具 THUNK，主线程同时运行：
1) ESC 实时中断轮询；
2) 旁路督导子 Agent (Supervisor Watchdog)：监测进展心跳 + SBCL 实时调用栈采样，
   动态做出 :extend（顺延等待）、:abort-tool（中断死循环工具）或 :rollback-code（程序化回滚代码）决策。
返回：
  (values 结果 :done nil)
  (values nil :cancelled nil)
  (values nil :timeout 诊断详情)
  (values nil :rollback 诊断详情)"
  (let* ((safe-timeout (and (realp timeout) (plusp timeout) timeout))
         ;; 兜底超时也需类型防护：*default-tool-timeout-seconds* 被误设为非数值时，
         ;; 下方硬上限计算会抛类型错误，使整个取消轮询循环崩溃、工具结果丢失
         (fallback-timeout (if (and (realp *default-tool-timeout-seconds*)
                                    (plusp *default-tool-timeout-seconds*))
                               *default-tool-timeout-seconds*
                               30.0))
         (done nil)
         (value nil)
         (failure nil)
         (status :done)
         (diagnostic nil)
         (start-time (get-internal-real-time))
         (last-progress-time start-time)
         (last-sample-time 0)
         (last-sig (safe-worker-progress-signature))
         (samples nil)
         (poll-interval (cancel-poll-interval-seconds))
         (extensions-used 0)
         (sup-enabled (and (boundp '*supervisor-enabled*)
                           (symbol-value '*supervisor-enabled*)
                           (fboundp 'sample-worker-backtrace)
                           (fboundp 'supervisor-decide-action)
                           ;; 循环体内还直接调用以下函数，缺失时需退回固定超时兜底而非报错
                           (fboundp 'current-worker-progress-signature)
                           (fboundp 'format-backtrace-samples))))
    (labels ((sec-since (t0)
               (/ (- (get-internal-real-time) t0)
                  (float internal-time-units-per-second))))
      (let ((thread
              (start-worker-thread
               (lambda ()
                 (handler-case
                     (setf value (funcall thunk))
                   (serious-condition (e) (setf failure e)))
                 (setf done t)
                 nil)
               "myagent-tool-worker")))
        (if (null thread)
            ;; 线程创建失败只能同步执行：此路径既没有超时兜底也没有 ESC 轮询，
            ;; 一旦工具阻塞就会永久挂起，必须显式告知用户当前处于降级状态
            (progn
              (notify-user-dim "  警告：无法创建后台工作线程，本次工具执行将失去超时与 ESC 中断保护")
              (values (funcall thunk) :done nil))
            (progn
              (loop
                (when done (return))
                ;; 1) 用户按 ESC 立即中断
                (when (or (agent-cancel-requested-p) (poll-user-cancel))
                  (setf status :cancelled)
                  (stop-worker-thread thread)
                  (return))

                ;; 督导接管后固定超时分支不再生效，这里加一道硬性总时长兜底，
                ;; 防止栈采样异常或督导反复 :extend 导致工具调用永久挂起
                (let ((hard-limit (* 4 (or safe-timeout fallback-timeout))))
                  (when (and sup-enabled (> (sec-since start-time) hard-limit))
                    (setf status :timeout
                          diagnostic (format nil "督导多次顺延仍未结束，总时长超过硬上限 ~A 秒"
                                             hard-limit))
                    (stop-worker-thread thread)
                    (return)))

                (cond
                  ;; 2) 启用旁路督导子 Agent：进展心跳 + 栈采样 + 智能决策
                  (sup-enabled
                   (let ((cur-sig (safe-worker-progress-signature)))
                     (if (/= cur-sig last-sig)
                         ;; 有新进展（输出增长或文件操作推进）→ 重置停滞计时与采样
                         (setf last-sig cur-sig
                               last-progress-time (get-internal-real-time)
                               samples nil)
                         ;; 无进展时间超过软阈值 → 周期性采集 SBCL 调用栈
                         (let ((stall-sec (sec-since last-progress-time))
                               ;; 三个督导采样参数均可被用户改配置，必须校验为合法数值，
                               ;; 否则下方 (>= stall-sec soft-limit) 等比较会抛类型错误，
                               ;; 直接冲垮 ESC 中断轮询循环，工具结果与诊断全部丢失
                               (soft-limit (let ((v (and (boundp '*supervisor-soft-stall-seconds*)
                                                         *supervisor-soft-stall-seconds*)))
                                             (if (and (realp v) (plusp v)) v 6.0)))
                               (sample-int (let ((v (and (boundp '*supervisor-sample-interval*)
                                                         *supervisor-sample-interval*)))
                                             (if (and (realp v) (plusp v)) v 2.0)))
                               (need-samples (let ((v (and (boundp '*supervisor-sample-count*)
                                                           *supervisor-sample-count*)))
                                               (if (and (integerp v) (plusp v)) v 3))))
                           (when (and (>= stall-sec soft-limit)
                                      (or (zerop last-sample-time)
                                          (>= (sec-since last-sample-time) sample-int)))
                             (setf last-sample-time (get-internal-real-time))
                             ;; 采样本身可能因线程已退出/符号缺失而抛错，
                             ;; 必须吞掉异常，否则整个取消轮询循环中断、工具结果与诊断全部丢失
                             (let ((bt (ignore-errors (funcall 'sample-worker-backtrace thread))))
                               (when bt (push bt samples)))
                             (when (>= (length samples) need-samples)
                               (let ((ordered-samples (nreverse (copy-list samples)))
                                     (total-sec (sec-since start-time)))
                                 (multiple-value-bind (decision reason)
                                     (funcall 'supervisor-decide-action
                                              tool-name args-summary total-sec
                                              ordered-samples extensions-used)
                                   (cond
                                     ((eq decision :extend)
                                      (incf extensions-used)
                                      (setf samples nil
                                            last-progress-time (get-internal-real-time))
                                      (format t "    ~A 观察窗口顺延 (#~D): ~A~%"
                                              (if (fboundp 'ui-dim) (or (ignore-errors (funcall 'ui-dim "[督导]")) "[督导]") "[督导]")
                                              extensions-used reason)
                                      (finish-output))
                                     ((eq decision :rollback-code)
                                      (when (boundp '*supervisor-stall-count*)
                                        (incf *supervisor-stall-count*))
                                      (stop-worker-thread thread)
                                      (let ((rolled (and (fboundp 'rollback-unverified-lisp-files)
                                                         (funcall 'rollback-unverified-lisp-files reason))))
                                        (setf status :rollback
                                              diagnostic (format nil "~A~%已自动回滚未验证文件: ~{~A~^, ~}~%卡死位置调用栈:~%~A"
                                                                 reason (or rolled '("(无)"))
                                                                 (funcall 'format-backtrace-samples ordered-samples))))
                                      (return))
                                     (t
                                      (when (boundp '*supervisor-stall-count*)
                                        (incf *supervisor-stall-count*))
                                      (stop-worker-thread thread)
                                      (setf status :timeout
                                            diagnostic (format nil "~A~%卡死位置实时 SBCL 调用栈:~%~A"
                                                               reason
                                                               (funcall 'format-backtrace-samples ordered-samples)))
                                      (return)))))))))))

                  ;; 3) 未启用督导器时的传统固定超时兜底
                  ;; TIMEOUT 参数非法（nil / 非数值 / 非正数）时不能因 safe-timeout 为 NIL 而整体跳过本分支，
                  ;; 否则在未启用督导的场景下该工具既无督导接管也无固定超时，一旦阻塞就永久挂起；
                  ;; 与督导硬上限分支保持一致，退回 fallback-timeout 兜底
                  ((> (sec-since start-time) (or safe-timeout fallback-timeout))
                   (setf status :timeout
                         diagnostic (format nil "执行超过固定超时阈值 ~A 秒~:[（调用方传入的 TIMEOUT 非法，已退回默认值）~;~]"
                                            (or safe-timeout fallback-timeout)
                                            safe-timeout))
                   (stop-worker-thread thread)
                   (return)))

                (sleep poll-interval))

              (cond
                ((eq status :cancelled)
                 ;; 与 call-with-cancel-polling 的中断提示保持一致：工具级中断原先完全静默，
                 ;; 用户只看到工具没有结果，无法判断是中断生效还是执行出错
                 (notify-user-cancel
                  (format nil "  已中断工具调用 ~A（~A，本轮结果丢弃，上下文保留）"
                          tool-name (cancel-source-label *agent-cancel-source*)))
                 (values nil :cancelled nil))
                ((eq status :rollback)
                 (values nil :rollback diagnostic))
                ((eq status :timeout)
                 (values nil :timeout diagnostic))
                (failure
                 (error failure))
                (t
                 #+sb-thread (ignore-errors (sb-thread:join-thread thread :timeout 1))
                 (values value :done nil)))))))))
