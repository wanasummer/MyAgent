;;;; lisp/self-iteration.lisp
;;;; 自监管迭代子 Agent (Self-Iteration SubAgent)
;;;;
;;;; 设计目标：
;;;;   1. 用户未在执行前台任务时自动触发后台自省；
;;;;   2. 若自省进行中用户发起前台任务，后台自省继续完成克隆构建与独立进程验证，
;;;;      但代码合并严格延迟到用户主任务执行结束后再落实；
;;;;   3. 后台线程全程静默 I/O（绑定空流与屏蔽编译告警），且状态灯仅在状态切换时静态更新，
;;;;      绝不在用户输入期间移动光标或刷屏，彻底杜绝输入 UI 错乱；
;;;;   4. 先通过只读工具（read_file / search_text / list_directory）探查真实源码，
;;;;      再决定「无需改动 / 仅记录建议 / 影子克隆改代码并验证合并」，消除盲猜与死循环。

(in-package :cl-user)

;;; ── 后台静默 I/O 宏（彻底隔离后台线程输出，防止打乱前台输入 UI） ──

(defmacro with-self-iteration-silent-io (&body body)
  "在后台自省、编译验证与热重载期间完全静默标准输出、错误输出与告警，绝不污染前台终端 UI。"
  `(let* ((sink (make-broadcast-stream))
          (*standard-output* sink)
          (*error-output* sink)
          (*trace-output* sink)
          (*load-verbose* nil)
          (*load-print* nil)
          (*compile-verbose* nil)
          (*compile-print* nil)
          (*stream-enabled* nil)
          (*stream-output-started* nil)
          #+sbcl (sb-ext:*muffled-warnings* 'warning))
     (handler-bind ((warning #'muffle-warning))
       ,@body)))

;;; ── 环境变量与基础辅助 ───────────────────────────────

(defun self-iteration-env-flag (name &optional default)
  "读取布尔型环境变量：0/false/off/no 视为关闭，其余非空值视为开启，未设置返回 DEFAULT。"
  (let ((v (and (fboundp 'get-env) (ignore-errors (get-env name)))))
    (cond
      ((or (null v) (zerop (length (trim-whitespace v)))) default)
      ((member (string-downcase (trim-whitespace v))
               '("0" "false" "off" "no") :test #'string=)
       nil)
      (t t))))

(defvar *self-iteration-lock*
  #+sb-thread (sb-thread:make-mutex :name "myagent-self-iteration-lock")
  #-sb-thread nil
  "后台线程与主线程共享状态（提示队列、busy 标志、合并状态）的互斥锁。")

(defmacro self-iteration-with-lock (&body body)
  "在自省模块互斥锁内执行 BODY（无线程实现时直接执行）。"
  #+sb-thread `(sb-thread:with-mutex (*self-iteration-lock*) ,@body)
  #-sb-thread `(progn ,@body))

(defun self-iteration-truncate (text limit)
  "把 TEXT 截断到 LIMIT 个字符，超出时补省略号。"
  (cond
    ((null text) "")
    ((<= (length text) limit) text)
    (t (format nil "~A…" (subseq text 0 (max 0 (- limit 1)))))))

(defun self-iteration-timestamp ()
  "返回本地时间字符串：YYYY-MM-DD HH:MM:SS。"
  (multiple-value-bind (sec min hour day month year) (get-decoded-time)
    (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D"
            year month day hour min sec)))

;;; ── 配置与强度档位 ───────────────────────────────────

(defparameter *self-iteration-enabled*
  (self-iteration-env-flag "MYAGENT_SELF_ITERATION" t)
  "是否启用自监管迭代子 Agent。可用环境变量 MYAGENT_SELF_ITERATION=0 关闭。")

(defparameter *self-iteration-intensities*
  '((:low    :idle 120 :interval 600  :hourly 6   :daily 36  :merge-idle 5)
    (:medium :idle 15  :interval 90   :hourly 30  :daily 200 :merge-idle 2)
    (:high   :idle 8   :interval 45   :hourly nil :daily nil :merge-idle 1))
  "三档强度：空闲阈值 / 两次自省最小间隔 / 每小时上限 / 每天上限 / 合并前最小空闲。")

(defvar *self-iteration-intensity* :medium
  "当前强度档位：:low / :medium / :high。")

(defparameter *self-iteration-idle-seconds* 30
  "用户最后一次操作后，至少空闲多少秒才开始自省。")

(defparameter *self-iteration-interval-seconds* 300
  "两次自省之间的最小间隔秒数（防止背靠背死循环请求）。")

(defparameter *self-iteration-poll-seconds* 5
  "后台线程的轮询间隔秒数（只做内存时间判断，不消耗网络与 token）。")

(defparameter *self-iteration-max-cycles* 50
  "单个会话内最多执行的自省次数。")

(defparameter *self-iteration-max-failures* 3
  "连续失败多少次后进入冷却暂停，防止反复报错刷屏。")

(defparameter *self-iteration-cooldown-seconds* 600
  "连续失败达到上限后的自动冷却时间（默认 10 分钟）。")

(defparameter *self-iteration-max-output-tokens* 2000
  "自省子 Agent 单次响应的输出 token 上限。")

(defparameter *self-iteration-request-timeout* "60"
  "自省请求的 curl 总超时秒数，避免后台请求长期占用。")

(defparameter *self-iteration-log-relative-path* "notes/self-iteration-log.md"
  "自省日志的相对路径（相对项目根目录）。")

(defparameter *self-iteration-backlog-relative-path* "notes/self-iteration-backlog.md"
  "自省产生的待办建议清单（相对项目根目录）。")

(defparameter *self-iteration-log-max-chars* 40000
  "自省日志超过该字符数时自动裁剪，只保留最近约 20000 字符。")

(defparameter *self-iteration-backlog-max-chars* 16000
  "待办清单超过该字符数时自动裁剪。")

(defparameter *self-iteration-hourly-limit* 8
  "每小时最多执行多少轮自省。")

(defparameter *self-iteration-daily-limit* 48
  "每天最多执行多少轮自省。")

;;; ── 全局状态 ─────────────────────────────────────────

(defvar *self-iteration-thread* nil
  "后台自省线程句柄。")

(defvar *self-iteration-busy* nil
  "自省周期自身是否正在运行（避免重入）。")

(defvar *self-iteration-main-busy* nil
  "前台 Agent 是否正在执行用户任务（全局标志，跨线程可见）。")

(defvar *cli-user-typing-p* nil
  "用户当前是否正在输入框内打字或处于输入法组合态（为真时禁止刷新状态栏或插入提示）。")

(defvar *self-iteration-last-activity* (get-universal-time)
  "用户最后一次操作的时间戳（universal-time）。")

(defvar *self-iteration-last-cycle* nil
  "上一次自省完成/尝试的时间戳。")

(defvar *self-iteration-cycles* 0
  "本会话累计执行的自省次数。")

(defvar *self-iteration-failures* 0
  "同一失败类型的连续失败次数；类型变化或成功后清零。")

(defvar *self-iteration-paused-until* 0
  "连续失败触发熔断后的冷却截止时间戳（universal-time）。")

(defvar *self-iteration-notices* nil
  "待展示给用户的简短自省提示队列（由 CLI 在缓存信息行之前统一输出）。")

(defvar *self-iteration-last-tick* nil
  "后台线程最近一次心跳的时间戳（universal-time）。")

(defvar *self-iteration-last-finding* nil
  "最近一次自省的结论字符串，供状态查询使用。")

(defvar *self-iteration-last-update* nil
  "最近一次自省的实际更新摘要，供状态查询使用。")

(defvar *self-iteration-error-log* nil
  "最近几次自省失败原因（最多 5 条）。")

(defvar *self-iteration-recent-edits* nil
  "最近成功合并的改动摘要列表，用于防止重复添加相同代码。")

(defvar *self-iteration-cycle-times* nil
  "最近自省发生的时间戳列表（universal-time），用于小时/天配额；持久化到磁盘。")

(defvar *session-history* nil
  "当前 CLI 会话的消息历史（由 cli.lisp 维护，此处前置声明以消除编译期警告）。")

(defvar *self-iteration-shadow-enabled* t
  "是否启用影子克隆自修改模式（由 self-iteration-shadow.lisp 维护）。")

(defvar *self-iteration-shadow-merge-idle-seconds* 3
  "影子分支验证通过后，要求主控闲置至少多少秒才真正合并到主代码。")

(defvar *self-iteration-shadow-state* :idle
  "影子自修改当前状态（由 self-iteration-shadow.lisp 维护）。")

(defvar *self-iteration-pending-merge* nil
  "已在影子克隆验证通过、等待主控空闲后合并的改动 plist（由 self-iteration-shadow.lisp 维护）。")

;;; ── 状态持久化与配额 ─────────────────────────────────

(defun self-iteration-state-file ()
  (resolve-path (format nil "~A/.myagent/self-iteration-state.sexp" (resolve-path "."))))

(defun self-iteration-limit-label (n)
  (if n (format nil "~D" n) "不限"))

(defun self-iteration-intensity-label (&optional (level *self-iteration-intensity*))
  (case level (:low "低") (:medium "中") (t "高")))

(defun self-iteration-save-cycle-times ()
  (ignore-errors
    (myagent-write-file-direct
     (self-iteration-state-file)
     (format nil "(:times ~S :intensity ~S)~%"
             *self-iteration-cycle-times* *self-iteration-intensity*)))
  t)

(defun self-iteration-apply-intensity (level &key (save t))
  "切换强度档位并立即生效；SAVE 为真时写入状态文件，重启后保持。"
  (let ((params (cdr (assoc level *self-iteration-intensities*))))
    (when params
      (setf *self-iteration-intensity* level
            *self-iteration-idle-seconds* (getf params :idle)
            *self-iteration-interval-seconds* (getf params :interval)
            *self-iteration-hourly-limit* (getf params :hourly)
            *self-iteration-daily-limit* (getf params :daily)
            *self-iteration-shadow-merge-idle-seconds* (getf params :merge-idle))
      (when save (ignore-errors (self-iteration-save-cycle-times)))
      t)))

(defun self-iteration-intensity-drift ()
  "返回当前生效参数与其强度档位应有值不一致的项：((键 实际 期望) ...)。
   用于暴露热重载顺序或其它模块默认值覆盖造成的参数漂移，
   让「显示高档」与「实际高档」必须一致可被观测与断言。"
  (let ((params (cdr (assoc *self-iteration-intensity* *self-iteration-intensities*))))
    (when params
      (loop for (key var) in '((:idle *self-iteration-idle-seconds*)
                               (:interval *self-iteration-interval-seconds*)
                               (:hourly *self-iteration-hourly-limit*)
                               (:daily *self-iteration-daily-limit*)
                               (:merge-idle *self-iteration-shadow-merge-idle-seconds*))
            for actual = (and (boundp var) (symbol-value var))
            for expected = (getf params key)
            unless (equal actual expected)
              collect (list key actual expected)))))

(defun self-iteration-repair-intensity (&key (save nil))
  "若当前生效参数漂移，按当前强度档位重新应用；返回修复前的漂移列表。
   每次热重载后调用，保证任何模块的默认值都不会长期覆盖用户选定的强度。"
  (let ((drift (ignore-errors (self-iteration-intensity-drift))))
    (when drift
      (self-iteration-apply-intensity *self-iteration-intensity* :save save))
    drift))

(defun self-iteration-load-cycle-times ()
  (let* ((p (self-iteration-state-file))
         (text (and p (ignore-errors (uiop:read-file-string (native-file-pathname p)
                                                            :external-format :utf-8))))
         (data (and (stringp text) (ignore-errors (read-from-string text)))))
    (when (listp data)
      (setf *self-iteration-cycle-times*
            (remove-if (lambda (ts) (> (- (get-universal-time) ts) 86400))
                       (getf data :times))))
    (when (and (listp data) (getf data :intensity))
      (ignore-errors (self-iteration-apply-intensity (getf data :intensity) :save nil)))
    t))

(defun self-iteration-record-cycle! ()
  (push (get-universal-time) *self-iteration-cycle-times*)
  (when (> (length *self-iteration-cycle-times*) 200)
    (setf *self-iteration-cycle-times*
          (subseq *self-iteration-cycle-times* 0 200)))
  (self-iteration-save-cycle-times)
  t)

(defun self-iteration-recent-count (seconds)
  (count-if (lambda (ts) (< (- (get-universal-time) ts) seconds))
            *self-iteration-cycle-times*))

(defun self-iteration-quota-ok-p ()
  (and (or (null *self-iteration-hourly-limit*)
           (< (self-iteration-recent-count 3600) *self-iteration-hourly-limit*))
       (or (null *self-iteration-daily-limit*)
           (< (self-iteration-recent-count 86400) *self-iteration-daily-limit*))))

(defun self-iteration-strategy-selector (history &key (window 60))
  "纯函数：按最近 HISTORY（最多 WINDOW 轮）中各策略的采纳与空转情况，
   估计探索、巡检、路线图推进三类策略的期望收益，输出建议策略、置信区间与依据。
   HISTORY 每项为 plist：(:strategy :explore/:inspect/:roadmap :adopted-p BOOL :idle-p BOOL)。
   不写盘、不修改入参、不读写主循环预算变量。"
  (let* ((order '(:explore :inspect :roadmap))
         (rows (let ((n 0) (out '()))
                 (dolist (r history)
                   (when (and (< n window) (consp r))
                     (push r out)
                     (incf n)))
                 (nreverse out)))
         (n (length rows))
         (stats (mapcar
                 (lambda (s)
                   (let* ((pairs (let ((i -1))
                                   (remove-if-not
                                    (lambda (p) (eq (getf (cdr p) :strategy) s))
                                    (mapcar (lambda (r) (cons (incf i) r)) rows))))
                          (c (length pairs))
                          (weights (mapcar (lambda (p) (expt 0.5 (/ (float (car p)) 10.0))) pairs))
                          (wsum (reduce #'+ weights :initial-value 0.0))
                          (wadopted (reduce #'+ (mapcar (lambda (p w) (if (getf (cdr p) :adopted-p) w 0.0)) pairs weights) :initial-value 0.0))
                          (widle (reduce #'+ (mapcar (lambda (p w) (if (getf (cdr p) :idle-p) w 0.0)) pairs weights) :initial-value 0.0))
                          (adopted (count-if (lambda (p) (getf (cdr p) :adopted-p)) pairs))
                          (idle (count-if (lambda (p) (getf (cdr p) :idle-p)) pairs))
                          (rate (if (plusp c) (/ (float adopted) c) 0.0))
                          (smoothed (/ (+ wadopted 1.0) (+ wsum 2.0)))
                          (sigma (sqrt (/ (* smoothed (- 1.0 smoothed)) (+ wsum 2.0))))
                          (ci (* 1.96 sigma))
                          (idle-rate (if (plusp wsum) (/ widle wsum) 0.0))
                          (score (- smoothed (* 0.15 idle-rate))))
                     (list :strategy s :rounds c :adopted adopted :idle idle
                           :adoption-rate rate :score score
                           :weight-sum wsum
                           :newest-age (if pairs (car (first pairs)) nil)
                           :oldest-age (if pairs (car (car (last pairs))) nil)
                           :ci-low (max 0.0 (- smoothed ci))
                           :ci-high (min 1.0 (+ smoothed ci)))))
                 order))
         (best (reduce (lambda (a b)
                         (if (> (getf b :score) (getf a :score)) b a))
                       stats))
         (runner (reduce (lambda (a b)
                           (if (> (getf b :score) (getf a :score)) b a))
                         (remove best stats)))
         (score-margin (- (getf best :score)
                          (if runner (getf runner :score) 0.0)))
         (ci-overlap-p (and runner
                            (<= (getf best :ci-low) (getf runner :ci-high))
                            (<= (getf runner :ci-low) (getf best :ci-high))))
         (rationale (cond ((zerop n) "无历史样本，维持固定策略基线")
                          ((zerop (getf best :rounds))
                           "建议策略暂无样本，下一轮需补齐采样")
                          (t (format nil "~A 的平滑采纳期望最高（~,3F），已按半衰期 10 轮衰减并计入空转惩罚；样本轮龄 ~A..~A"
                                     (getf best :strategy) (getf best :score)
                                     (if (plusp n) 0 "无")
                                     (if (plusp n) (1- n) "无")))))
         (fp (format nil "~8,'0X"
                     (logand #xFFFFFFFF
                             (sxhash (format nil "~A|~D|~,4F|~,4F|~,4F"
                                              (getf best :strategy)
                                              (getf best :rounds)
                                              (getf best :score)
                                              (getf best :ci-low)
                                              (getf best :ci-high)))))))
    (list :rounds n
          :suggested-strategy (getf best :strategy)
          :expected-score (getf best :score)
          :confidence-interval (list (getf best :ci-low) (getf best :ci-high))
          :ci-low (getf best :ci-low)
          :ci-high (getf best :ci-high)
          :runner-up-strategy (and runner (getf runner :strategy))
          :score-margin score-margin
          :ci-overlap-p (and ci-overlap-p t)
          :half-life 10
          :max-weight-age (and (plusp n) 0)
          :min-weight-age (and (plusp n) (1- n))
          :stats stats
          :rationale rationale
          :fingerprint fp)))

(defvar *self-iteration-strategy-switch-margin-threshold* 0.05
  "策略切换所需的最小平滑期望差值；低于该值视为噪声，保守不切换。")

(defun self-iteration-strategy-switch-gate (selector-result &key (margin-threshold nil))
  "纯函数：按策略选择器的只读结果判断是否允许切换策略。
   SELECTOR-RESULT 为 SELF-ITERATION-STRATEGY-SELECTOR 的返回值。
   无次优策略、置信区间重叠或期望差值低于阈值时输出保守不切换，
   否则允许切换。只读，不修改入参与预算变量。"
  (let* ((threshold (if (and (numberp margin-threshold) (>= margin-threshold 0.0))
                        (float margin-threshold)
                        (float (or *self-iteration-strategy-switch-margin-threshold* 0.05))))
         (margin (if (numberp (getf selector-result :score-margin))
                     (float (getf selector-result :score-margin))
                     0.0))
         (overlap (and (getf selector-result :ci-overlap-p) t))
         (has-runner (and (getf selector-result :runner-up-strategy) t))
         (switch-p (and has-runner (not overlap) (>= margin threshold)))
         (reason
          (cond ((not has-runner) "无次优策略可比，维持当前策略")
                (overlap "闸门拦截：置信区间重叠")
                ((< margin threshold)
                 (format nil "闸门拦截：差值 ~,3F 低于阈值 ~,3F" margin threshold))
                (t "闸门放行：区间不重叠且差值达标")))
         (fp (format nil "~8,'0X"
                     (logand #xFFFFFFFF
                             (sxhash (format nil "~A|~A|~,4F|~,4F|~A"
                                              (getf selector-result :suggested-strategy)
                                              (getf selector-result :runner-up-strategy)
                                              margin threshold switch-p))))))
    (list :switch-p (and switch-p t)
          :reason reason
          :margin margin
          :threshold threshold
          :ci-overlap-p overlap
          :fingerprint fp)))

(defvar *self-iteration-strategy-history* nil
  "自省策略环形历史（自省专属，最新在前）：每项 (:strategy 策略 :adopted-p 是否采纳 :idle-p 是否空转)。")

(defvar *self-iteration-strategy-history-capacity* 60
  "自省策略历史环形容量，固定上限防止无限增长。")

(defun self-iteration-strategy-history ()
  "只读：返回自省策略环形历史（最新在前，最多容量条），不修改缓冲。"
  (let* ((cap (max 1 (or *self-iteration-strategy-history-capacity* 60)))
         (n (length *self-iteration-strategy-history*)))
    (when (plusp n)
      (subseq *self-iteration-strategy-history* 0 (min n cap)))))

(defun self-iteration-strategy-history-record (strategy adopted-p idle-p)
  "把一轮策略结果压入自省专属环形历史；只改自省变量，不写盘、不碰预算。"
  (when (member strategy '(:explore :inspect :roadmap))
    (push (list :strategy strategy
                :adopted-p (and adopted-p t)
                :idle-p (and idle-p t))
          *self-iteration-strategy-history*)
    (let ((cap (max 1 (or *self-iteration-strategy-history-capacity* 60))))
      (when (> (length *self-iteration-strategy-history*) cap)
        (setf *self-iteration-strategy-history*
              (subseq *self-iteration-strategy-history* 0 cap)))))
  *self-iteration-strategy-history*)

(defun self-iteration-strategy-history-record-from-state ()
  "按上一轮真实状态记录一条样本：有合并改动视为采纳，否则视为空转。"
  (let* ((adopted (consp *self-iteration-recent-edits*))
         (exploring (and (boundp '*self-iteration-frontier-mode*)
                         *self-iteration-frontier-mode*))
         (strategy (if exploring :explore :inspect)))
    (self-iteration-strategy-history-record strategy adopted (not adopted))))

(defun self-iteration-strategy-selector-line (&optional history)
  "纯函数：把策略多臂选择器结果格式化为单行只读摘要；存在主题偏差归档时追加主题条件化建议。"
  (let* ((r (self-iteration-strategy-selector history))
         (gate (self-iteration-strategy-switch-gate r))
         (brief (self-iteration-topic-conditioned-strategy-brief history)))
    (format nil "策略多臂选择器（只读）：建议 ~A，期望 ~,3F，置信区间 [~,3F, ~,3F]；~A；fp ~A~A"
            (getf r :suggested-strategy)
            (getf r :expected-score)
            (getf r :ci-low)
            (getf r :ci-high)
            (format nil "~A；与次优 ~A 差值 ~,3F~:[；区间不重叠~;；区间重叠，建议保守不切换~]；切换闸门：~A（fp ~A）"
                    (getf r :rationale)
                    (or (getf r :runner-up-strategy) "无")
                    (getf r :score-margin)
                    (getf r :ci-overlap-p)
                    (getf gate :reason)
                    (getf gate :fingerprint))
            (getf r :fingerprint)
            (if brief (format nil "；~A" brief) ""))))

(defun self-iteration-topic-conditioned-strategy (archive strategy-history &key (window 40) (penalty 0.5))
  "纯函数：以跨轮主题偏差归档与策略历史为输入，为探索、巡检、路线图推进三策略计算主题条件期望与置信区间，输出下一轮建议策略、主题命中回执与回滚命令；只读且不改预算变量。"
  (let* ((limit (max 1 (or window 40)))
         (rows (let ((n 0) (out '()))
                 (dolist (r strategy-history)
                   (when (and (< n limit) (consp r))
                     (push r out)
                     (incf n)))
                 (nreverse out)))
         (topics (if (listp archive) archive nil))
         (meds (loop for row in topics
                     when (and (consp row) (numberp (getf row :median)))
                       collect (float (getf row :median))))
         (topic-median (if meds (/ (reduce #'+ meds) (float (length meds))) 0.0))
         (pen (if (and (numberp penalty) (>= penalty 0.0)) (float penalty) 0.5))
         (stats
          (loop for s in '(:explore :inspect :roadmap)
                collect (let* ((pairs (remove-if-not (lambda (row) (eq (getf row :strategy) s)) rows))
                               (c (length pairs))
                               (adopted (count-if (lambda (row) (getf row :adopted-p)) pairs))
                               (idle (count-if (lambda (row) (getf row :idle-p)) pairs))
                               (smoothed (/ (+ adopted 1.0) (+ c 2.0)))
                               (sigma (sqrt (/ (* smoothed (- 1.0 smoothed)) (+ c 2.0))))
                               (ci (* 1.96 sigma))
                               (idle-rate (if (plusp c) (/ (float idle) c) 0.0))
                               (score (max 0.0 (- smoothed (* 0.15 idle-rate) (* pen topic-median)))))
                          (list :strategy s :rounds c :adopted adopted :idle idle
                                :expected-score score
                                :ci-low (max 0.0 (- score ci))
                                :ci-high (min 1.0 (+ score ci))))))
         (best (reduce (lambda (a b)
                         (if (> (getf b :expected-score) (getf a :expected-score)) b a))
                       stats))
         (hit (and meds (<= topic-median 0.1)))
         (receipt (cond ((null meds) "主题无历史偏差，跳过命中回执")
                        (hit (format nil "主题偏差中位数 ~,3F 在命中阈值 0.100 内" topic-median))
                        (t (format nil "主题偏差中位数 ~,3F 超出命中阈值 0.100" topic-median))))
         (fp (format nil "~8,'0X"
                     (logand #xFFFFFFFF
                             (sxhash (format nil "~A|~,4F|~,4F|~,4F|~,4F|~D"
                                              (getf best :strategy)
                                              (getf best :expected-score)
                                              (getf best :ci-low)
                                              (getf best :ci-high)
                                              topic-median (length meds)))))))
    (list :suggested-strategy (getf best :strategy)
          :expected-score (getf best :expected-score)
          :confidence-interval (list (getf best :ci-low) (getf best :ci-high))
          :topic-median topic-median
          :topic-hit hit
          :topic-hit-receipt receipt
          :stats stats
          :rollback "删除主题条件化纯函数与选择器接入调用即恢复无主题条件的多臂选择器"
          :fingerprint fp)))

(defun self-iteration-topic-conditioned-strategy-brief (&optional history)
  "纯函数：存在主题偏差归档时返回主题条件化建议摘要，否则返回 nil；不写盘、不改预算变量。"
  (let ((archive (self-iteration-topic-deviation-archive
                  (and (boundp '*self-iteration-topic-deviation-pairs*)
                       *self-iteration-topic-deviation-pairs*))))
    (when archive
      (let ((r (self-iteration-topic-conditioned-strategy archive history)))
        (format nil "主题条件化建议 ~A，期望 ~,3F，区间 [~,3F, ~,3F]，~A，fp ~A"
                (getf r :suggested-strategy)
                (getf r :expected-score)
                (first (getf r :confidence-interval))
                (second (getf r :confidence-interval))
                (getf r :topic-hit-receipt)
                (getf r :fingerprint))))))

(defun self-iteration-quota-adaptive-suggestion (history &key (window 20))
  "纯函数：根据最近 HISTORY（最多 WINDOW 轮）中的命中、失败与读取文件重复度，
   给出探索配额、巡检配额与单轮读取上限的建议及依据。
   HISTORY 每项为 plist：(:hit-p BOOL :failed-p BOOL :files (\"路径\" ...))。
   不写盘、不修改入参、不读写主循环预算变量。"
  (let* ((rows (let ((n 0) (out '()))
                 (dolist (r history)
                   (when (and (< n window) (consp r))
                     (push r out)
                     (incf n)))
                 (nreverse out)))
         (n (length rows))
         (hits (count-if (lambda (r) (getf r :hit-p)) rows))
         (fails (count-if (lambda (r) (getf r :failed-p)) rows))
         (files (mapcan (lambda (r)
                          (let ((fs (getf r :files)))
                            (if (listp fs) (copy-list fs) nil)))
                        rows))
         (uniq (remove-duplicates files :test #'equal))
         (repetition (if (plusp (length files))
                         (/ (float (- (length files) (length uniq)))
                            (length files))
                         0.0))
         (hit-rate (if (plusp n) (/ (float hits) n) 0.0))
         (fail-rate (if (plusp n) (/ (float fails) n) 0.0))
         (explore (cond ((and (>= hit-rate 0.5) (< repetition 0.4)) 4)
                        ((or (>= repetition 0.4) (>= fail-rate 0.4)) 2)
                        (t 3)))
         (inspect (- 6 explore))
         (read-limit (cond ((>= repetition 0.4) 8)
                           ((>= fail-rate 0.4) 9)
                           ((>= hit-rate 0.5) 14)
                           (t 12)))
         (rationale (cond ((null rows) "无历史样本，采用固定配额基线")
                          ((>= repetition 0.4) "读取重复度高，压缩读取上限并转向巡检")
                          ((>= fail-rate 0.4) "失败率偏高，增加巡检配额")
                          ((>= hit-rate 0.5) "命中率高，增加探索配额")
                          (t "命中与失败均中等，维持均衡配额")))
         (fp (format nil "~8,'0X"
                     (logand #xFFFFFFFF
                             (sxhash (format nil "~D|~D|~D|~,4F|~,4F|~,4F"
                                              explore inspect read-limit
                                              hit-rate fail-rate repetition))))))
    (list :rounds n
          :hit-rate hit-rate
          :failure-rate fail-rate
          :repetition repetition
          :explore-quota explore
          :inspect-quota inspect
          :read-limit read-limit
          :rationale rationale
          :fingerprint fp)))

(defun self-iteration-quota-proximity (history &key (window 20))
  "纯函数：计算距离下一档配额翻转所需的命中/失败/重复样本差，
   输出最近邻偏差与建议动作；不写盘、不修改入参、不读写预算变量。"
  (let* ((rows (let ((n 0) (out '()))
                 (dolist (r history)
                   (when (and (< n window) (consp r))
                     (push r out)
                     (incf n)))
                 (nreverse out)))
         (n (length rows))
         (hits (count-if (lambda (r) (getf r :hit-p)) rows))
         (fails (count-if (lambda (r) (getf r :failed-p)) rows))
         (files (mapcan (lambda (r)
                          (let ((fs (getf r :files)))
                            (if (listp fs) (copy-list fs) nil)))
                        rows))
         (uniq (remove-duplicates files :test #'equal))
         (rep (if (plusp (length files))
                  (/ (float (- (length files) (length uniq)))
                     (length files))
                  0.0))
         (sug (self-iteration-quota-adaptive-suggestion history :window window))
         (explore (getf sug :explore-quota))
         (need-hits (if (zerop n) 0 (max 0 (- (ceiling (* 0.5 n)) hits))))
         (need-fails (if (zerop n) 0 (max 0 (- (ceiling (* 0.4 n)) fails))))
         (need-rep (if (plusp n) (max 0.0 (- 0.4 rep)) 0.0))
         (advice (cond ((zerop n) "无样本，暂不评估翻转距离")
                       ((and (zerop need-hits) (zerop need-fails))
                        "已贴近翻转边界，下一轮样本即可改变配额")
                       ((<= need-hits need-fails)
                        "更接近上调探索配额，继续累积命中样本")
                       (t "更接近下调探索配额，注意控制读取重复")))
         (fp (format nil "~8,'0X"
                     (logand #xFFFFFFFF
                             (sxhash (format nil "~D|~D|~D|~D|~,4F|~D"
                                              n explore need-hits need-fails rep
                                              (getf sug :read-limit)))))))
    (list :rounds n
          :explore-quota explore
          :hits-to-flip need-hits
          :failures-to-flip need-fails
          :repetition-gap need-rep
          :advice advice
          :fingerprint fp)))

(defun self-iteration-quota-proximity-line (&optional history)
  "纯函数：把配额翻转近邻探针格式化为单行只读摘要。"
  (let ((r (self-iteration-quota-proximity history)))
    (format nil "配额翻转近邻（只读）：探索 ~D，距上调还差 ~D 命中 / 距下调还差 ~D 失败，重复度余量 ~,2F；~A；fp ~A"
            (getf r :explore-quota) (getf r :hits-to-flip)
            (getf r :failures-to-flip) (getf r :repetition-gap)
            (getf r :advice) (getf r :fingerprint))))

(ignore-errors
  (let* ((h (list (list :hit-p t :failed-p nil :files '("a" "a"))
                  (list :hit-p nil :failed-p nil :files '("b"))))
         (r1 (self-iteration-quota-proximity h))
         (r2 (self-iteration-quota-proximity h)))
    (unless (and (eql (getf r1 :hits-to-flip) (getf r2 :hits-to-flip))
                 (equal (getf r1 :fingerprint) (getf r2 :fingerprint)))
      (error "self-iteration quota proximity self-check failed"))))

(defun self-iteration-quota-adaptive-line (&optional history)
  "纯函数：把配额自适应建议格式化为单行只读摘要，供事实注入展示。"
  (let ((r (self-iteration-quota-adaptive-suggestion history)))
    (format nil "配额自适应：探索 ~D / 巡检 ~D，单轮读取上限 ~D（命中率 ~,2F，失败率 ~,2F，重复度 ~,2F；~A；fp ~A）"
            (getf r :explore-quota) (getf r :inspect-quota) (getf r :read-limit)
            (getf r :hit-rate) (getf r :failure-rate) (getf r :repetition)
            (getf r :rationale) (getf r :fingerprint))))

(defun self-iteration-quota-drift-receipt (suggestion actual-history &key (window 20))
  "纯函数：把配额自适应建议与最近 ACTUAL-HISTORY（最多 WINDOW 轮）的实际探索/巡检
   分布、读取文件数与重复度对比，输出偏差条数、校准建议与回执指纹。
   ACTUAL-HISTORY 每项为 plist：(:mode :explore 或 :inspect :files (\"路径\" ...))。
   不写盘、不修改入参、不读写主循环预算变量。"
  (let* ((rows (let ((n 0) (out '()))
                 (dolist (r actual-history)
                   (when (and (< n window) (consp r))
                     (push r out)
                     (incf n)))
                 (nreverse out)))
         (n (length rows))
         (explore (count-if (lambda (r) (eq (getf r :mode) :explore)) rows))
         (inspect (count-if (lambda (r) (eq (getf r :mode) :inspect)) rows))
         (files (mapcan (lambda (r)
                          (let ((fs (getf r :files)))
                            (if (listp fs) (copy-list fs) nil)))
                        rows))
         (uniq (remove-duplicates files :test #'equal))
         (repetition (if (plusp (length files))
                         (/ (float (- (length files) (length uniq)))
                            (length files))
                         0.0))
         (sug-explore (or (getf suggestion :explore-quota) 0))
         (sug-inspect (or (getf suggestion :inspect-quota) 0))
         (de (abs (- sug-explore explore)))
         (di (abs (- sug-inspect inspect)))
         (dev-count (count-if #'plusp (list de di)))
         (advice (cond ((and (zerop de) (zerop di))
                        "建议与实际分布一致，维持当前配额")
                       ((>= repetition 0.4)
                        "实际读取重复度高，建议下调探索配额并压缩单轮读取")
                       ((> de di) "实际探索偏离建议更多，建议优先校准探索配额")
                       ((> di de) "实际巡检偏离建议更多，建议优先校准巡检配额")
                       (t "探索与巡检同幅偏差，建议按偏差符号对称校准")))
         (fp (format nil "~8,'0X"
                     (logand #xFFFFFFFF
                             (sxhash (format nil "~D|~D|~D|~D|~D|~,4F"
                                              sug-explore sug-inspect explore inspect n repetition))))))
    (list :rounds n
          :suggested-explore sug-explore
          :actual-explore explore
          :explore-delta (- explore sug-explore)
          :suggested-inspect sug-inspect
          :actual-inspect inspect
          :inspect-delta (- inspect sug-inspect)
          :deviation-count dev-count
          :repetition repetition
          :advice advice
          :fingerprint fp)))

(defun self-iteration-quota-drift-line (suggestion actual-history)
  "纯函数：把配额对照回执格式化为单行只读摘要，无实际样本时明确跳过。"
  (if (null actual-history)
      "配额对照回执：暂无实际读取样本，跳过偏差校准"
      (let ((r (self-iteration-quota-drift-receipt suggestion actual-history)))
        (format nil "配额对照回执：探索建议 ~D / 实际 ~D（偏差 ~D），巡检建议 ~D / 实际 ~D（偏差 ~D）；偏差项 ~D；重复度 ~,2F；~A；fp ~A"
                (getf r :suggested-explore) (getf r :actual-explore) (getf r :explore-delta)
                (getf r :suggested-inspect) (getf r :actual-inspect) (getf r :inspect-delta)
                (getf r :deviation-count) (getf r :repetition) (getf r :advice) (getf r :fingerprint)))))

(eval-when (:load-toplevel :execute)
  (let* ((sug (list :explore-quota 4 :inspect-quota 2))
         (hist (list (list :mode :explore :files '("a"))
                     (list :mode :explore :files '("b"))
                     (list :mode :inspect :files '("a"))
                     (list :mode :inspect :files '("a"))
                     (list :mode :inspect :files '("c"))
                     (list :mode :inspect :files '("d"))))
         (r1 (self-iteration-quota-drift-receipt sug hist))
         (r2 (self-iteration-quota-drift-receipt sug hist))
         (s (copy-tree hist)))
    (unless (and (equal r1 r2)
                 (equal (getf r1 :fingerprint) (getf r2 :fingerprint))
                 (eql (getf r1 :actual-explore) 2)
                 (eql (getf r1 :actual-inspect) 4)
                 (eql (getf r1 :deviation-count) 2)
                 (equal hist s))
      (error "self-iteration quota drift receipt self-check failed"))))

(eval-when (:load-toplevel :execute)
  (let* ((high-hit (list (list :hit-p t :files '("a"))
                         (list :hit-p t :files '("b"))
                         (list :hit-p t :files '("c"))
                         (list :hit-p nil :files '("d"))))
         (high-repeat (list (list :failed-p nil :files '("a" "a" "a"))
                            (list :failed-p nil :files '("a" "a"))
                            (list :failed-p nil :files '("a" "a"))))
         (r1 (self-iteration-quota-adaptive-suggestion high-hit))
         (r2 (self-iteration-quota-adaptive-suggestion high-hit))
         (r3 (self-iteration-quota-adaptive-suggestion high-repeat))
         (s1 (copy-tree high-hit))
         (s3 (copy-tree high-repeat)))
    (unless (and (equal r1 r2)
                 (equal (getf r1 :fingerprint) (getf r2 :fingerprint))
                 (eql (getf r1 :explore-quota) 4)
                 (eql (getf r3 :explore-quota) 2)
                 (not (equal (getf r1 :fingerprint) (getf r3 :fingerprint)))
                 (equal high-hit s1)
                 (equal high-repeat s3))
      (error "self-iteration quota adaptive suggestion self-check failed"))))

(defun self-iteration-cooldown-ok-p ()
  "当前是否已过连续失败冷却期。"
  (>= (get-universal-time) (or *self-iteration-paused-until* 0)))

;;; ── 失败分类与分档冷却 ───────────────────────────────

(defparameter *self-iteration-failure-kinds*
  '((:quota . "配额耗尽")
    (:auth . "认证失败")
    (:network . "网络/超时")
    (:server . "服务端错误")
    (:json . "JSON 格式")
    (:input . "输入非法")
    (:code . "代码/编译")
    (:unknown . "未分类"))
  "失败类型到中文标签的映射，用于日志与状态栏。")

(defparameter *self-iteration-failure-policies*
  '((:quota   :cooldown 3600 :max-failures 1 :escalate 2)
    (:auth    :cooldown 1800 :max-failures 1 :escalate 2)
    (:network :cooldown 300  :max-failures 2 :escalate 3)
    (:server  :cooldown 600  :max-failures 2 :escalate 2)
    (:json    :cooldown 60   :max-failures 3 :escalate 2)
    (:input   :cooldown 90   :max-failures 3 :escalate 2)
    (:code    :cooldown 120  :max-failures 2 :escalate 2)
    (:unknown :cooldown 600  :max-failures 3 :escalate 2))
  "每种失败类型的冷却秒数、触发阈值（连续同类型次数）与重复失败时的放大倍数。
   设计原则：配额/认证是外部阻塞，首错即长冷却；网络/服务端短冷却后重试；
   JSON/输入属于可修复的格式问题，短冷却避免浪费；代码/编译需人工判断，中等冷却。")

(defvar *self-iteration-failure-stats* nil
  "本次会话各失败类型的累计次数：((类型 . 次数) ...)。只统计、不驱动流程。")

(defvar *self-iteration-last-failure-kind* nil
  "最近一次失败的分类；类型变化时连续计数清零，实现「分开统计」。")

(defvar *self-iteration-failure-streak* 0
  "同一失败类型的连续次数，用于冷却时长升级。")

(defvar *self-iteration-last-failure-cooldown* nil
  "最近一次失败按策略计算出的冷却秒数（达到阈值时才会真正生效）。")

(defun self-iteration-failure-label (kind)
  "失败类型的中文标签；未知类型返回「未分类」。"
  (or (cdr (assoc kind *self-iteration-failure-kinds*)) "未分类"))

(defun self-iteration-failure-hits-p (text needles)
  "TEXT 是否包含 NEEDLES 中任意一个子串（大小写不敏感，纯函数）。"
  (let ((low (string-downcase (or (and (stringp text) text)
                                  (and text (princ-to-string text))
                                  ""))))
    (some (lambda (needle) (search (string-downcase needle) low)) needles)))

(defun self-iteration-classify-failure (reason-text)
  "把失败原因文本归类为 :quota / :auth / :network / :server / :json / :input / :code / :unknown（纯函数）。
   顺序即优先级：外部阻塞类先于内容类，避免「429 导致空响应」被误判为 JSON 问题。"
  (cond
    ((self-iteration-failure-hits-p reason-text
                                    '("429" "rate limit" "quota" "额度" "配额"
                                      "insufficient" "余额不足"))
     :quota)
    ((self-iteration-failure-hits-p reason-text
                                    '("401" "403" "unauthorized" "invalid api key"
                                      "认证" "密钥无效"))
     :auth)
    ((self-iteration-failure-hits-p reason-text
                                    '("curl exit 28" "timed out" "timeout" "超时"
                                      "couldn't connect" "could not connect"
                                      "connection reset" "connection refused"
                                      "curl exit 6" "curl exit 7" "curl exit 35"
                                      "网络" "dns"))
     :network)
    ((self-iteration-failure-hits-p reason-text
                                    '("500" "502" "503" "504" "server error" "服务端"))
     :server)
    ((self-iteration-failure-hits-p reason-text
                                    '("json" "解析失败" "未返回有效"))
     :json)
    ((self-iteration-failure-hits-p reason-text
                                    '("edits 数量" "格式无效" "缺少必填" "参数非法"
                                      "invalid argument"))
     :input)
    ((self-iteration-failure-hits-p reason-text
                                    '("compile" "编译" "syntax" "undefined function"
                                      "undefined variable" "read error" "重载失败"))
     :code)
    (t :unknown)))

(defun self-iteration-failure-policy (kind)
  "返回失败类型的策略 plist；未知类型回退到 :unknown 策略。"
  (or (cdr (assoc kind *self-iteration-failure-policies*))
      (cdr (assoc :unknown *self-iteration-failure-policies*))))

(defun self-iteration-failure-stats-brief ()
  "把各失败类型累计次数压成一行；无记录时返回「无」。"
  (if *self-iteration-failure-stats*
      (format nil "~{~A~^ · ~}"
              (mapcar (lambda (cell)
                        (format nil "~A ~D 次"
                                (self-iteration-failure-label (car cell))
                                (cdr cell)))
                      (sort (copy-list *self-iteration-failure-stats*)
                            #'string< :key (lambda (cell) (string (car cell))))))
      "无"))

(defun self-iteration-record-failure! (reason-text &key kind)
  "记录一次自省失败，按失败类型选择冷却策略；达到该类型的阈值才真正熔断。
   失败类型改变时连续计数清零，避免「网络超时 + JSON 错误」混成一条上升曲线。
   冷却只延长不缩短：已有更长冷却时不会被较短的新类型覆盖。"
  (let* ((k (or kind (self-iteration-classify-failure reason-text)))
         (label (self-iteration-failure-label k))
         (policy (self-iteration-failure-policy k))
         (now (get-universal-time)))
    (unless (eq k *self-iteration-last-failure-kind*)
      (setf *self-iteration-failures* 0
            *self-iteration-failure-streak* 0))
    (incf *self-iteration-failures*)
    (incf *self-iteration-failure-streak*)
    (setf *self-iteration-last-failure-kind* k
          *self-iteration-last-cycle* now)
    (let ((cell (assoc k *self-iteration-failure-stats*)))
      (if cell
          (incf (cdr cell))
          (push (cons k 1) *self-iteration-failure-stats*)))
    (push (format nil "~A [~A] ~A" (self-iteration-timestamp) label reason-text)
          *self-iteration-error-log*)
    (when (> (length *self-iteration-error-log*) 5)
      (setf *self-iteration-error-log* (subseq *self-iteration-error-log* 0 5)))
    (let* ((threshold (max 1 (or (getf policy :max-failures)
                                 *self-iteration-max-failures*)))
           (base (max 0 (or (getf policy :cooldown)
                            *self-iteration-cooldown-seconds*)))
           (escalate (max 1 (or (getf policy :escalate) 1)))
           (cooldown (min 86400
                          (* base (expt escalate
                                        (min 3 (max 0 (- *self-iteration-failure-streak*
                                                         threshold))))))))
      (setf *self-iteration-last-failure-cooldown* cooldown)
      (when (>= *self-iteration-failures* threshold)
        (setf *self-iteration-paused-until*
              (max (or *self-iteration-paused-until* 0)
                   (+ now cooldown)))))
    *self-iteration-failures*))

(defun self-iteration-record-success! ()
  "自省成功完成一轮后重置连续失败计数、失败类型与冷却。"
  (setf *self-iteration-failures* 0
        *self-iteration-paused-until* 0
        *self-iteration-last-failure-kind* nil
        *self-iteration-failure-streak* 0
        *self-iteration-last-failure-cooldown* nil
        *self-iteration-last-cycle* (get-universal-time))
  t)

;;; ── 摘要与通知格式化 ─────────────────────────────────

(defun self-iteration-first-clause (text)
  "取文本的第一个句子/分句，作为模型没给 summary 时的兜底。"
  (let* ((s (trim-whitespace (or text "")))
         (pos (or (position #\。 s) (position #\； s)
                  (position #\， s) (position #\, s) (position #\Newline s))))
    (if (and pos (>= pos 6)) (subseq s 0 pos) (self-iteration-truncate s 36))))

(defun self-iteration-cli-summary (parsed)
  "CLI 摘要优先使用模型给出的 summary 字段；缺失时退化为 finding 的第一个分句。"
  (let ((s (getf parsed :summary)))
    (if (and (stringp s) (plusp (length (trim-whitespace s))))
        (self-iteration-truncate (trim-whitespace s) 60)
        (self-iteration-first-clause (getf parsed :finding)))))

(defun self-iteration-notice-action-text (update-desc)
  "从更新描述里提炼「做了什么」，去掉「已合并 + 文件清单」前缀（纯函数）。
   「已合并 a.lisp, b.lisp（做了 X）」-> 「做了 X」；只有文件清单时回退为「已修改代码」；
   其它文本原样返回（先压平换行）。目的是让 CLI 提示只说改了什么，不出现文件名清单。"
  (let* ((raw (string-trim
               '(#\Space #\Tab #\Newline #\Return)
               (substitute #\Space #\Newline
                           (string (or update-desc ""))))))
    (if (and (>= (length raw) 3) (string= "已合并" raw :end2 3))
        (let* ((open (search "（" raw))
               (close (and open (position #\） raw :start (1+ open))))
               (sugg (and open close
                          (string-trim '(#\Space #\Tab)
                                       (subseq raw (1+ open) close)))))
          (if (and (stringp sugg) (plusp (length (trim-whitespace sugg))))
              (trim-whitespace sugg)
              "已修改代码"))
        raw)))

(defun self-iteration-format-notice (parsed update-desc)
  "生成一句话自省提示：只说这轮做了什么，不显示「已合并」前缀与文件名清单。
   有实质改动时输出改动内容；仅分析时输出「仅分析：<发现>」或「仅分析，未改代码」。"
  (let* ((action0 (ignore-errors (self-iteration-notice-action-text update-desc)))
         (action (if (and (stringp action0)
                          (plusp (length (trim-whitespace action0))))
                     (self-iteration-truncate (trim-whitespace action0) 64)
                     "仅分析，未改代码"))
         (finding-brief (ignore-errors (self-iteration-cli-summary parsed)))
         (finding0 (string-trim
                    '(#\Space #\Tab #\Newline #\Return)
                    (substitute #\Space #\Newline
                                (or (and (stringp finding-brief) finding-brief) ""))))
         (finding (if (or (zerop (length finding0))
                          (search "暂无明显改进点" finding0))
                      ""
                      (self-iteration-truncate finding0 28))))
    (self-iteration-truncate
     (cond
       ((string= action "已修改代码")
        (if (plusp (length finding))
            (format nil "已修改代码：~A" finding)
            action))
       ((string= action "仅分析，未改代码")
        (if (plusp (length finding))
            (format nil "仅分析：~A" finding)
            action))
       (t action))
     96)))


(defun self-iteration-project-path (relative)
  "把相对路径解析为项目根目录下的绝对路径。"
  (ignore-errors (resolve-path relative)))

(defun self-iteration-read-text (path)
  "读取文本文件；不存在或失败返回 nil。"
  (when (and path (uiop:file-exists-p (native-file-pathname path)))
    (ignore-errors (uiop:read-file-string (native-file-pathname path)
                                          :external-format :utf-8))))

(defun self-iteration-api-key-available-p ()
  "当前是否已配置可用的 API Key（未配置时后台自省静默跳过，不报错）。"
  (let ((config (ignore-errors (resolve-llm-config :allow-empty-key t))))
    (and config
         (let ((key (ignore-errors (llm-config-api-key config))))
           (and (stringp key) (plusp (length key)) t)))))

;;; ── 提示队列（主线程顶格输出在缓存信息行之前） ───────

(defun self-iteration-enqueue-notice (text)
  "把一条简短自省提示放进队列，等待 CLI 在主线程缓存信息行上方展示。"
  (when (and (stringp text) (plusp (length (trim-whitespace text))))
    (self-iteration-with-lock
      (let ((clean (string-left-trim '(#\Space #\Tab) text)))
        (unless (member clean *self-iteration-notices* :test #'string=)
          (push clean *self-iteration-notices*)
          (when (> (length *self-iteration-notices*) 6)
            (setf *self-iteration-notices* (subseq *self-iteration-notices* 0 6)))))))
  t)

(defun self-iteration-drain-notices ()
  "取出并清空待展示提示（按产生顺序返回）。"
  (self-iteration-with-lock
    (prog1 (nreverse *self-iteration-notices*)
      (setf *self-iteration-notices* nil))))

(defun self-iteration-flush-notices ()
  "在主线程（CLI）把待展示的自省提示合并成一句话输出，避免多行刷屏。
   多条积压时用「；」连接并按长度截断，保证一次只占一行。后台线程不得调用本函数。"
  (let ((items (self-iteration-drain-notices)))
    (when items
      (let ((one (string-trim
                  '(#\Space #\Tab #\Newline #\Return)
                  (format nil "~{~A~^；~}"
                          (mapcar (lambda (s)
                                    (string-left-trim '(#\Space #\Tab) (string s)))
                                  items)))))
        (format t "~&~A ~A~%"
                (ui-tag-info "自省")
                (self-iteration-truncate one 140)))
      (finish-output))
    (length items)))

;;; ── 前后台互斥与任务结束合并钩子 ─────────────────────

(defun self-iteration-begin-task ()
  "前台任务开始：标记主任务忙碌并刷新活动时间。
若此时后台已有正在执行的自省任务，允许其在后台继续完成克隆与验证，但合并会延迟到主任务结束。"
  (setf *self-iteration-main-busy* t
        *self-iteration-last-activity* (get-universal-time))
  t)

(defun self-iteration-end-task ()
  "前台任务结束：清除忙碌标记并刷新活动时间。
若后台自省在主任务执行期间已完成验证并处于待合并状态，立即在主任务结束时完成合并。"
  (setf *self-iteration-main-busy* nil
        *self-iteration-last-activity* (get-universal-time))
  (when (and (boundp '*self-iteration-pending-merge*)
             *self-iteration-pending-merge*
             (fboundp 'self-iteration-shadow-flush-pending-merge))
    (ignore-errors
      (with-self-iteration-silent-io
        (funcall 'self-iteration-shadow-flush-pending-merge :force-now t))))
  t)

(defun self-iteration-note-activity ()
  "记录一次用户活动（按键、输入、命令等），用于计算空闲时长。"
  (setf *self-iteration-last-activity* (get-universal-time))
  t)

(defun self-iteration-idle-seconds-now ()
  "返回距上次用户活动的空闲秒数。"
  (max 0 (- (get-universal-time) *self-iteration-last-activity*)))

;;; ── 交互质量信号（带消费标记，杜绝无限复读回音室） ───

(defvar *self-iteration-signals* nil
  "最近用户纠正 / 误解 / 返工信号（最新在前），带 :consumed 标志防止同一信号无限复读。")

(defvar *self-iteration-consumed-requirements* nil
  "已被自省核实/消费过的用户需求文本列表，防止同一条历史提问被连续复读上百次。")

(defvar *self-iteration-target-cursor* 0
  "主程序模块轮转巡检游标，确保自省按权重优先巡检主程序各核心模块。")

(defparameter *self-iteration-inspection-targets*
  '(("lisp/tools.lisp"              . "主程序·工具层：检查各工具的参数校验、边界条件、错误返回格式及通用工具可改进点")
    ("lisp/agent-loop.lisp"         . "主程序·Agent主循环：检查多轮工具调用、异常恢复、系统提示词组装与上下文传递")
    ("lisp/llm-client.lisp"         . "主程序·LLM客户端：检查 SSE 流式解析、HTTP 重试、超时控制与临时文件清理")
    ("lisp/context-manager.lisp"    . "主程序·上下文管理：检查 Token 估算、历史消息压缩裁剪与缓存命中统计")
    ("lisp/cli.lisp"                . "主程序·终端交互层：检查斜杠命令、行编辑器边界条件、状态栏渲染与输入健壮性")
    ("lisp/file-utils.lisp"         . "主程序·文件工具层：检查路径归一化、UTF-8 读写、目录遍历与文本搜索边界")
    ("lisp/reload-engine.lisp"      . "主程序·热重载引擎：检查编译告警拦截、冒烟自检、快照备份与回滚恢复逻辑")
    ("lisp/markdown.lisp"           . "主程序·Markdown流式渲染：检查代码块、表格、列表与行内样式的流式输出边界")
    ("lisp/json.lisp"               . "主程序·JSON引擎：检查转义字符、数字、嵌套结构解析与编码边界")
    ("lisp/config.lisp"             . "主程序·配置管理：检查环境变量读取、.env 解析与配置持久化边界")
    ("lisp/cancel.lisp"             . "主程序·取消与中断控制：检查中断标志、Ctrl+C 信号捕获与子进程清理")
    ("lisp/supervisor.lisp"         . "主程序·进程看门狗：检查监督器、异常退出码约定与恢复逻辑")
    ("lisp/ui.lisp"                 . "主程序·终端视觉层：检查 ANSI 颜色检测与标签格式化")
    ("lisp/self-iteration-shadow.lisp" . "自省模块：检查影子克隆、独立 SBCL 验证与合并流程"))
  "按权重排列的模块巡检轮转表（13/14 权重在主程序核心模块，避免自省只盯着自身文件打转）。")

(defvar *self-iteration-frontier-mode* nil
  "本轮自省是否为探索模式：t=探索前沿能力与长期目标，nil=常规模块巡检。
   初值 nil，每轮开始由 self-iteration-begin-cycle! 翻转：首次自省即进入探索轮。")

(defun self-iteration-begin-cycle! ()
  "在每轮自省真正开始时切换模式（探索轮 / 巡检轮）。
   把模式切换从 next-inspection-target 里拆出来，避免仅仅查看状态或渲染 facts
   就把模式翻转，导致探索轮与巡检轮的节奏被打乱。返回切换后的模式值。"
  (setf *self-iteration-frontier-mode* (not *self-iteration-frontier-mode*))
  *self-iteration-frontier-mode*)

(defun self-iteration-next-inspection-target ()
  "返回本轮重点目标 (目标路径 . 关注点)，只读不改模式；推进巡检游标仅发生在巡检轮。
   交替进入探索模式与巡检模式：探索模式的目标固定为 notes/roadmap.md，
   要求本轮产出一条可落地的前沿提案并推进最有价值的待评估条目，
   把自省重心从「修小 bug」结构性地上移到「扩展能力与规划长期目标」。"
  (if *self-iteration-frontier-mode*
      (cons "notes/roadmap.md"
            "探索模式：先读 notes/roadmap.md 与相关源码，产出一条可落地的前沿提案（含验收方式与回滚方式），并推进最有价值的待评估条目；局部修补只能作为附带产出")
      (let* ((n (length *self-iteration-inspection-targets*))
             (idx (mod (max 0 *self-iteration-target-cursor*) (max 1 n)))
             (pair (nth idx *self-iteration-inspection-targets*)))
        (setf *self-iteration-target-cursor* (mod (1+ idx) (max 1 n)))
        pair)))

(defparameter *self-iteration-max-signals* 8
  "最多保留的交互信号条数。")

(defparameter *self-iteration-correction-keywords*
  '("没理解" "不理解" "不是这个意思" "理解错" "改出bug" "改坏了"
    "还原回去" "不对" "错了" "为什么没" "重新来")
  "用户表达「你没理解 / 改坏了 / 要返工」的关键词。")

(defun self-iteration-note-signal (kind text)
  "记录一条尚未消费的交互质量信号。"
  (push (list :time (self-iteration-timestamp)
              :kind kind
              :text (self-iteration-truncate (or text "") 160)
              :consumed nil)
        *self-iteration-signals*)
  (when (> (length *self-iteration-signals*) *self-iteration-max-signals*)
    (setf *self-iteration-signals* (subseq *self-iteration-signals* 0 *self-iteration-max-signals*)))
  t)

(defun self-iteration-observe-user-input (text)
  "观察用户输入：出现纠正/返工类措辞时记录信号，供下一次自省分析。"
  (when (and (stringp text)
             (some (lambda (kw) (search kw text)) *self-iteration-correction-keywords*))
    (self-iteration-note-signal :misunderstanding text))
  t)

(defun self-iteration-unconsumed-signals ()
  "返回尚未被自省消费的交互信号列表。"
  (remove-if (lambda (s) (getf s :consumed)) *self-iteration-signals*))

(defun self-iteration-consume-signals! ()
  "将当前所有交互信号及当前会话历史中的近期用户需求标记为已消费，防止后续自省陷入复读回音室。"
  (dolist (s *self-iteration-signals*)
    (setf (getf s :consumed) t))
  (dolist (req (self-iteration-recent-requirements 5 :include-consumed t))
    (pushnew req *self-iteration-consumed-requirements* :test #'string=))
  (when (> (length *self-iteration-consumed-requirements*) 40)
    (setf *self-iteration-consumed-requirements*
          (subseq *self-iteration-consumed-requirements* 0 40)))
  t)

(defun self-iteration-signals-brief ()
  "把未消费信号压缩成一行文本。"
  (let ((unconsumed (self-iteration-unconsumed-signals)))
    (if (null unconsumed)
        "无（近期信号均已处理）"
        (format nil "~{~A~^ | ~}"
                (mapcar (lambda (s)
                          (format nil "[~A] ~A"
                                  (if (eq (getf s :kind) :misunderstanding) "纠正" "返工")
                                  (self-iteration-truncate (getf s :text) 60)))
                        (subseq unconsumed 0 (min 3 (length unconsumed))))))))

;;; ── 近期需求提取（从会话历史，带消费去重） ────────────

(defun self-iteration-blocks-text (blocks)
  (format nil "~{~A~^ ~}"
          (loop for b in blocks
                when (and (hash-table-p b)
                          (equal (jget b "type") "text")
                          (stringp (jget b "text")))
                  collect (jget b "text"))))

(defun self-iteration-message-text (msg)
  (let ((content (and (hash-table-p msg) (jget msg "content"))))
    (cond
      ((stringp content) content)
      ((vectorp content) (self-iteration-blocks-text (coerce content 'list)))
      ((listp content) (self-iteration-blocks-text content))
      (t ""))))

(defun self-iteration-strip-env (text)
  (let* ((pos (search "</system-reminder>" text))
         (tail (if pos
                   (subseq text (+ pos (length "</system-reminder>")))
                   text))
         (sep (search "---" tail)))
    (trim-whitespace (if (and sep (< sep 12)) (subseq tail (+ sep 3)) tail))))

(defun self-iteration-recent-requirements (&optional (limit 3) &key (include-consumed nil))
  "提取最近几条尚未被自省消费的用户需求文本（去掉每轮注入的环境前缀）。"
  (when (and (boundp '*session-history*) (listp *session-history*))
    (let ((texts nil))
      (dolist (m (reverse *session-history*))
        (when (and (hash-table-p m) (equal (jget m "role") "user"))
          (let* ((t2 (self-iteration-strip-env (self-iteration-message-text m)))
                 (clean (self-iteration-truncate (trim-whitespace t2) 100)))
            (when (and (plusp (length clean))
                       (or include-consumed
                           (not (member clean *self-iteration-consumed-requirements* :test #'string=))))
              (push clean texts)))))
      (subseq texts 0 (min limit (length texts))))))

(defun self-iteration-requirements-brief ()
  (let ((items (self-iteration-recent-requirements 3)))
    (if items
        (format nil "~{~A~^ | ~}" items)
        "无（近期用户诉求均已核实，本轮请直接巡检下方「本轮重点目标」）")))

;;; ── 项目事实采集（纯本地、零 token） ─────────────────

(defun self-iteration-count-lines (path)
  "统计文本文件行数；读取失败返回 0。"
  (let ((text (self-iteration-read-text path)))
    (if (stringp text)
        (if (zerop (length text)) 0 (1+ (count #\Newline text)))
        0)))

(defun self-iteration-module-facts ()
  "返回核心模块的行数摘要字符串，例如 a.lisp(120) b.lisp(340)。"
  (let ((parts nil))
    (dolist (rel *core-lisp-files*)
      (let ((path (self-iteration-project-path rel)))
        (when (and path (uiop:file-exists-p (native-file-pathname path)))
          (push (format nil "~A(~D)"
                        (subseq rel (1+ (or (position #\/ rel :from-end t) -1)))
                        (self-iteration-count-lines path))
                parts))))
    (if parts (format nil "~{~A~^, ~}" (nreverse parts)) "（未能读取核心模块）")))

(defun self-iteration-marker-line-p (line)
  "判断一行是否包含真正的 TODO/FIXME/XXX/HACK 标记。"
  (loop for marker in '("TODO" "FIXME" "XXX" "HACK")
        thereis
        (loop with start = 0
              for pos = (search marker line :start2 start)
              while pos
              do (setf start (1+ pos))
              when (let ((next (and (< (+ pos (length marker)) (length line))
                                    (char line (+ pos (length marker))))))
                     (or (null next)
                         (member next '(#\: #\Space #\Tab #\-))))
                return t)))

(defun self-iteration-marker-scan ()
  "扫描核心源码中的 TODO/FIXME/XXX/HACK 标记，返回 (总数 位置列表)。"
  (let ((total 0) (places nil))
    (dolist (rel *core-lisp-files*)
      (let* ((path (self-iteration-project-path rel))
             (text (and path (self-iteration-read-text path))))
        (when (stringp text)
          (let ((line-no 0))
            (dolist (line (uiop:split-string text :separator '(#\Newline)))
              (incf line-no)
              (when (and (not (search "TODO / FIXME" line))
                         (not (search "TODO/FIXME/XXX/HACK" line))
                         (self-iteration-marker-line-p line))
                (incf total)
                (when (< (length places) 6)
                  (push (format nil "~A:~D" rel line-no) places))))))))
    (values total (nreverse places))))

(defun self-iteration-recent-findings (&optional (limit 3))
  "从自省日志中提取最近几条「发现」记录，作为去重负向约束（避免重复同一结论）。"
  (let* ((path (self-iteration-project-path *self-iteration-log-relative-path*))
         (text (self-iteration-read-text path))
         (found nil))
    (when (stringp text)
      (dolist (line (uiop:split-string text :separator '(#\Newline)))
        (when (and (>= (length line) 6) (search "- 发现:" line))
          (push (trim-whitespace (subseq line (length "- 发现:"))) found))))
    (subseq found 0 (min limit (length found)))))

(defun self-iteration-memory-dir ()
  "自省子 Agent 专属记忆目录（与主进程记忆物理隔离）。"
  (let ((dir (or (and (fboundp 'myagent-self-iteration-memory-dir)
                      (ignore-errors (myagent-self-iteration-memory-dir)))
                 (format nil "~A/.myagent/self-iteration-memory" (project-root)))))
    (ignore-errors
      (ensure-directories-exist
       (native-file-pathname (format nil "~A/.keep" dir))))
    dir))

(defun self-iteration-memory-files ()
  "列出自省专属记忆文件；目录不存在时返回 nil。"
  (let* ((dir (ignore-errors (self-iteration-memory-dir)))
         (pn (and dir (ignore-errors (uiop:ensure-directory-pathname dir)))))
    (and pn
         (ignore-errors (uiop:directory-exists-p pn))
         (remove-if (lambda (f) (string-equal (file-namestring f) "MEMORY.md"))
                    (ignore-errors (uiop:directory-files pn "*.md"))))))

(defun self-iteration-memory-count ()
  "统计自省专属记忆条数（读不到时返回 0）。主进程记忆不计入。"
  (length (or (self-iteration-memory-files) nil)))

(defun self-iteration-memory-entries (&optional (limit 6))
  "读取自省专属记忆的 (名称 描述 类型) 摘要，最多 LIMIT 条。"
  (let ((files (self-iteration-memory-files)))
    (let ((entries
            (loop for f in files
                  for parsed = (ignore-errors
                                 (parse-memory-file (uiop:native-namestring f)))
                  when (hash-table-p parsed)
                    collect (list :name (jget parsed "name")
                                  :description (jget parsed "description")
                                  :type (jget parsed "type")))))
      (subseq entries 0 (min limit (length entries))))))

(defun self-iteration-memory-brief (&key (limit 4))
  "把自省专属记忆压成一行，供 facts 注入；主进程记忆不会出现在这里。"
  (let ((entries (ignore-errors (self-iteration-memory-entries limit))))
    (if entries
        (format nil "~{~A~^ | ~}"
                (mapcar (lambda (e)
                          (format nil "[~A] ~A"
                                  (or (getf e :type) "reference")
                                  (or (getf e :description)
                                      (getf e :name)
                                      "未命名")))
                        entries))
        "无（自省专属记忆为空；主进程记忆不会注入本轮）")))

(defun self-iteration-promotion-fingerprint (text)
  "把结论文本归一化为去重指纹：仅保留字母数字与汉字，转小写后取前 64 个字符。"
  (let ((raw (and text (princ-to-string text))))
    (and raw
         (let ((kept (remove-if-not
                      (lambda (ch)
                        (or (alphanumericp ch)
                            (<= #x4E00 (char-code ch) #x9FFF)))
                      raw)))
           (and (plusp (length kept))
                (subseq (string-downcase kept) 0 (min 64 (length kept))))))))

(defun self-iteration-promotion-cooldown-p (fingerprint ledger now cooldown)
  "纯函数：账本中同一指纹距上次生成提案仍在冷却窗口内时返回 t。"
  (let ((entry (and fingerprint ledger
                    (assoc fingerprint ledger :test #'equal))))
    (and entry
         (numberp (caddr entry))
         (numberp now)
         (numberp cooldown)
         (< (- now (caddr entry)) cooldown))))

(defun self-iteration-promotion-plan (fingerprint ledger now cooldown)
  "纯函数：返回 (values 是否新建提案 新账本 复现次数)；冷却期内只累加复现次数。"
  (if (null (and fingerprint (plusp (length fingerprint))))
      (values nil ledger 0)
      (let* ((entry (assoc fingerprint ledger :test #'equal))
             (count (if entry (1+ (cadr entry)) 1))
             (last (if entry (caddr entry) now))
             (cool (and entry (self-iteration-promotion-cooldown-p
                               fingerprint ledger now cooldown)))
             (next (list fingerprint count (if cool last now))))
        (values (not cool)
                (cons next (remove fingerprint ledger :key #'car :test #'equal))
                count))))

(eval-when (:load-toplevel :execute)
  (let* ((now 1000)
         (cooldown 120)
         (sig-a (self-iteration-promotion-fingerprint "结论：A 路径越界，越界！"))
         (sig-b (self-iteration-promotion-fingerprint "结论 A 路径越界 越界")))
    (multiple-value-bind (write-1 ledger-1 count-1)
        (self-iteration-promotion-plan sig-a nil now cooldown)
      (multiple-value-bind (write-2 ledger-2 count-2)
          (self-iteration-promotion-plan sig-a ledger-1 (+ now 50) cooldown)
        (multiple-value-bind (write-3 ledger-3 count-3)
            (self-iteration-promotion-plan sig-a ledger-2 (+ now 200) cooldown)
          (unless (and sig-a
                       (string= sig-a sig-b)
                       write-1 (eql count-1 1)
                       (not write-2) (eql count-2 2)
                       write-3 (eql count-3 3))
            (error "self-iteration promotion cooldown self-check failed")))))))

(defun self-iteration-finding-topic-key (finding)
  "纯函数：把 finding 归一化为主题键；非字符串或空串返回 NIL。"
  (let ((text (self-iteration-promotion-fingerprint finding)))
    (and text (plusp (length text))
         (subseq text 0 (min 32 (length text))))))

(defun self-iteration-finding-regression-form (finding category)
  "纯函数：为一条自省结论生成可编译的回归断言表单文本。
   仅做字符串拼接，不 EVAL、不写盘；返回 (VALUES 表单 主题键 指纹)。"
  (let* ((key (self-iteration-finding-topic-key finding))
         (fp (self-iteration-promotion-fingerprint
              (format nil "~A|~A" (or category "frontier") (or finding "")))))
    (when key
      (values
       (format nil "(assert-regression (~S :category ~S :key ~S :expected nil :actual nil :rollback ~S))"
               'self-iteration-regression
               (or category "frontier")
               key
               "回滚：删除生成纯函数与登记入口即恢复仅文本结论")
       key fp))))

(defun self-iteration-bracket-balanced-p (text)
  "纯函数：判断字符串中的圆括号是否平衡且不出现负深度。"
  (and (stringp text)
       (let ((depth 0))
         (loop for ch across text
               always (cond ((char= ch #\() (incf depth) t)
                            ((char= ch #\))
                             (decf depth)
                             (not (minusp depth)))
                            (t t)))
         (zerop depth))))

(defun self-iteration-regression-forms (findings)
  "纯函数：批量把 (FINDING . CATEGORY) 列表转为回归断言表单。
   返回 (VALUES 表单列表 主题键列表)；括号不平衡或空 FINDING 的条目被跳过，
   生成过程不 EVAL、不写盘。"
  (let ((forms '()) (keys '()))
    (dolist (pair findings)
      (multiple-value-bind (form key)
          (self-iteration-finding-regression-form (car pair) (cdr pair))
        (when (and form key (self-iteration-bracket-balanced-p form))
          (push form forms)
          (push key keys))))
    (values (nreverse forms) (nreverse keys))))

(eval-when (:load-toplevel :execute)
  (let* ((finding-a "空回答需要重试")
         (a (multiple-value-list
             (self-iteration-finding-regression-form finding-a "robustness")))
         (b (multiple-value-list
             (self-iteration-finding-regression-form finding-a "robustness")))
         (batch (multiple-value-list
                 (self-iteration-regression-forms
                  (list (cons finding-a "robustness")
                        (cons "工具调用失败需要恢复卡" "tooling")
                        (cons "配置键漂移需要溯源" "robustness"))))))
    (unless (and (stringp (first a))
                 (search "(assert-regression" (first a))
                 (stringp (second a))
                 (stringp (third a))
                 (equal (third a) (third b))
                 (eql (length (first batch)) 3)
                 (eql (length (second batch)) 3)
                 (every #'self-iteration-bracket-balanced-p (first batch))
                 (every (lambda (form)
                          (and (search "回滚" form)
                               (search ":key" form)))
                        (first batch)))
      (error "self-iteration regression form self-check failed"))))

(defun self-iteration-roadmap-closure-fingerprint (with-receipt status-only zero receipt-keywords)
  "纯函数：把闭环统计结果归一为 FNV-1a 指纹，跨调用稳定，不写盘、不改入参。"
  (let ((hash 2166136261))
    (flet ((mix (s)
             (loop for ch across (or s "")
                   do (setf hash (logand (* (logxor hash (char-code ch)) 16777619)
                                         #xFFFFFFFF)))))
      (mix (format nil "~D|~D" with-receipt status-only))
      (dolist (title zero) (mix (or title "")) (mix "|"))
      (dolist (kw receipt-keywords) (mix (or kw "")) (mix "|")))
    (format nil "~8,'0X" hash)))

(defun self-iteration-roadmap-closure-rate (entries
                                            &key (receipt-keywords
                                                  '("事实回执" "只读回执" "回执佐证")))
  "纯函数：统计路线图已完成/进行中条目的只读事实回执闭环率。
   入参为 self-iteration-roadmap-parse 的结果；备注命中 receipt-keywords 即视为
   有事实回执佐证，否则归为仅状态自述。返回 plist：:total 计数、:with-receipt 有回执、
   :status-only 仅自述、:skipped 其他状态、:closure-rate 闭环率、:zero-receipt 零回执
   条目标题、:fingerprint 稳定指纹。只读，不修改入参、不写任何文件。"
  (let ((total 0) (with-receipt 0) (skipped 0) (zero '()))
    (dolist (e entries)
      (let* ((status (first e))
             (title (or (third e) ""))
             (note (or (fourth e) "")))
        (if (member status '("已完成" "进行中") :test #'equal)
            (progn
              (incf total)
              (if (some (lambda (kw) (and (search kw note) t)) receipt-keywords)
                  (incf with-receipt)
                  (push title zero)))
            (incf skipped))))
    (let* ((status-only (- total with-receipt))
           (zr (nreverse zero)))
      (list :total total
            :with-receipt with-receipt
            :status-only status-only
            :skipped skipped
            :closure-rate (if (plusp total) (/ (float with-receipt) total) 0.0)
            :zero-receipt zr
            :fingerprint (self-iteration-roadmap-closure-fingerprint
                          with-receipt status-only zr receipt-keywords)))))

(eval-when (:load-toplevel :execute)
  (let* ((sample (list (list "已完成" "P1" "条目A" "验收：断言输出；事实回执 fp ABC")
                       (list "进行中" "P1" "条目B" "验收：人工确认；只读回执")
                       (list "进行中" "P2" "条目C" "仅状态自述")))
         (r1 (self-iteration-roadmap-closure-rate sample))
         (r2 (self-iteration-roadmap-closure-rate sample)))
    (unless (and (eql (getf r1 :total) 3)
                 (eql (getf r1 :with-receipt) 2)
                 (eql (getf r1 :status-only) 1)
                 (eql (getf r1 :skipped) 0)
                 (< (abs (- (getf r1 :closure-rate) (/ 2.0 3))) 0.0001)
                 (equal (getf r1 :zero-receipt) '("条目C"))
                 (equal (getf r1 :fingerprint) (getf r2 :fingerprint))
                 (equal r1 r2))
      (error "self-iteration roadmap closure rate self-check failed"))))

(defun self-iteration-falsifiable-fingerprint (items)
  "纯函数：把可证伪漏斗判定归一为 FNV-1a 指纹，跨调用稳定，不写盘、不改入参。"
  (let ((hash 2166136261))
    (flet ((mix (s)
             (loop for ch across (or s "")
                   do (setf hash (logand (* (logxor hash (char-code ch)) 16777619)
                                         #xFFFFFFFF)))))
      (dolist (it items)
        (mix (or (getf it :assertion) "")) (mix "|")
        (mix (string-downcase (string (or (getf it :verdict) :none)))) (mix "|")
        (mix (format nil "~A" (or (getf it :reason) ""))) (mix "|")))
    (format nil "~8,'0X" hash)))

(defun self-iteration-falsifiable-funnel (conclusions)
  "纯函数：把每条自省结论归一为一条最小可执行断言并给出只读判定。
   conclusions 为 plist 列表，每条含 :finding、:suggestion 与 :reproducible-p；
   可复现结论输出 :verdict :pass，不可复现结论降级为 :verdict :log-only 并
   附 :reason，:actual 统一用 :unverified 占位以避免伪造实际结果。只读，不写盘、
   不改入参、不调用任何工具。返回 :items 逐条判定、:passed 通过数、
   :downgraded 降级数与 :fingerprint 稳定指纹。"
  (let ((items '()) (passed 0) (downgraded 0))
    (dolist (c conclusions)
      (let* ((finding (or (getf c :finding) ""))
             (suggestion (or (getf c :suggestion) ""))
             (repro (and (getf c :reproducible-p) t))
             (assertion (format nil "预期 ~A；输入 ~A"
                                (if (zerop (length suggestion)) "未提供期望" suggestion)
                                (if (zerop (length finding)) "未提供输入样例" finding))))
        (if repro (incf passed) (incf downgraded))
        (push (list :assertion assertion
                    :expected (if repro suggestion :unverified)
                    :actual :unverified
                    :verdict (if repro :pass :log-only)
                    :reason (if repro "" "缺少可复现输入样例，已降级为 log_only"))
              items)))
    (let ((xs (nreverse items)))
      (list :items xs
            :passed passed
            :downgraded downgraded
            :fingerprint (self-iteration-falsifiable-fingerprint xs)))))

(eval-when (:load-toplevel :execute)
  (let* ((sample (list (list :finding "(read-file a)" :suggestion "输出一行" :reproducible-p t)
                       (list :finding "" :suggestion "改进某处" :reproducible-p nil)))
         (snapshot (copy-tree sample))
         (r1 (self-iteration-falsifiable-funnel sample))
         (r2 (self-iteration-falsifiable-funnel sample)))
    (unless (and (eql (getf r1 :passed) 1)
                 (eql (getf r1 :downgraded) 1)
                 (eq (getf (first (getf r1 :items)) :verdict) :pass)
                 (eq (getf (second (getf r1 :items)) :verdict) :log-only)
                 (plusp (length (getf (second (getf r1 :items)) :reason)))
                 (equal (getf r1 :fingerprint) (getf r2 :fingerprint))
                 (equal r1 r2)
                 (equal sample snapshot))
      (error "self-iteration falsifiable funnel self-check failed"))))

(defun self-iteration-falsifiable-ledger (funnel-result)
  "纯函数：把可证伪漏斗的逐条判定压缩为只读回执台账（内存态）。
   入参为 self-iteration-falsifiable-funnel 的返回值；返回 :entries 逐条
   回执、:pass-count、:log-only-count、:unverified-count 与 :fingerprint。
   只读、不写盘、不改入参，未验证条数可直接注入下一轮事实。"
  (let ((entries '()) (pass 0) (downgraded 0))
    (dolist (it (getf funnel-result :items))
      (let ((verdict (getf it :verdict)))
        (if (eq verdict :pass) (incf pass) (incf downgraded))
        (push (list :assertion (or (getf it :assertion) "")
                    :expected (or (getf it :expected) :unverified)
                    :actual (or (getf it :actual) :unverified)
                    :verdict (or verdict :log-only)
                    :reason (or (getf it :reason) ""))
              entries)))
    (let ((xs (nreverse entries)))
      (list :entries xs
            :pass-count pass
            :log-only-count downgraded
            :unverified-count downgraded
            :fingerprint (self-iteration-falsifiable-fingerprint xs)))))

(defun self-iteration-falsifiable-ledger-line (ledger)
  "纯函数：把断言回执台账压成单行只读摘要，供下一轮事实注入；不改入参。"
  (format nil "自省结论断言回执台账（只读）：回执 ~D 条；未验证 ~D 条；fp ~A；回滚：删除台账纯函数与该行注入即恢复仅内存判定"
          (length (getf ledger :entries))
          (or (getf ledger :unverified-count) 0)
          (or (getf ledger :fingerprint) "N/A")))

(defun self-iteration-unverified-review-queue (ledger &key (limit 5))
  "纯函数：把断言回执台账中 log-only 条目按断言指纹去重，形成只读跨轮复审队列。
   返回 :entries 前 limit 条、:pending-count 去重后待复核总数、:shown-count 展示数、
   :duplicate-count 重复条数、:truncated-p 是否截断与 :fingerprint 稳定指纹。
   只读，不写盘、不改入参、不写主进程记忆。"
  (let ((seen (make-hash-table :test #'equal))
        (items '())
        (dups 0))
    (dolist (it (getf ledger :entries))
      (unless (eq (getf it :verdict) :pass)
        (let ((key (or (getf it :assertion) "")))
          (if (gethash key seen)
              (incf dups)
              (progn
                (setf (gethash key seen) t)
                (push (list :assertion key
                            :expected (or (getf it :expected) :unverified)
                            :actual (or (getf it :actual) :unverified)
                            :verdict :log-only
                            :reason (or (getf it :reason) ""))
                      items))))))
    (let* ((all (nreverse items))
           (n (cond ((null limit) (length all))
                    ((not (integerp limit)) (length all))
                    ((minusp limit) 0)
                    (t (min limit (length all)))))
           (head (subseq all 0 n)))
      (list :entries head
            :pending-count (length all)
            :shown-count n
            :duplicate-count dups
            :truncated-p (> (length all) n)
            :fingerprint (self-iteration-falsifiable-fingerprint all)))))

(defun self-iteration-unverified-review-queue-line (queue)
  "纯函数：把跨轮复审队列压成单行只读摘要，供下一轮事实注入前 N 条；不改入参。"
  (format nil "自省未验证断言复审队列（只读）：待复核 ~D 条；展示 ~D 条；重复 ~D 条；fp ~A"
          (or (getf queue :pending-count) 0)
          (or (getf queue :shown-count) 0)
          (or (getf queue :duplicate-count) 0)
          (or (getf queue :fingerprint) "N/A")))

(eval-when (:load-toplevel :execute)
  (let* ((ledger (list :entries (list (list :assertion "A" :expected "x" :verdict :log-only :reason "")
                                       (list :assertion "A" :expected "x" :verdict :log-only :reason "")
                                       (list :assertion "B" :expected "y" :verdict :log-only :reason "")
                                       (list :assertion "C" :expected "z" :verdict :pass :reason ""))
                        :pass-count 1 :log-only-count 3 :unverified-count 3 :fingerprint "IGNORED"))
         (snapshot (copy-tree ledger))
         (q1 (self-iteration-unverified-review-queue ledger :limit 10))
         (q2 (self-iteration-unverified-review-queue ledger :limit 10))
         (q3 (self-iteration-unverified-review-queue ledger :limit 1)))
    (unless (and (eql (getf q1 :pending-count) 2)
                 (eql (length (getf q1 :entries)) 2)
                 (eql (getf q1 :duplicate-count) 1)
                 (eql (getf q3 :shown-count) 1)
                 (getf q3 :truncated-p)
                 (equal (getf q1 :fingerprint) (getf q2 :fingerprint))
                 (equal q1 q2)
                 (search "待复核 2 条" (self-iteration-unverified-review-queue-line q1))
                 (equal ledger snapshot))
      (error "self-iteration unverified review queue self-check failed"))))

(eval-when (:load-toplevel :execute)
  (let* ((sample (list (list :finding "(read-file a)" :suggestion "输出一行" :reproducible-p t)
                       (list :finding "" :suggestion "改进某处" :reproducible-p nil)))
         (snapshot (copy-tree sample))
         (funnel (self-iteration-falsifiable-funnel sample))
         (l1 (self-iteration-falsifiable-ledger funnel))
         (l2 (self-iteration-falsifiable-ledger funnel)))
    (unless (and (eql (length (getf l1 :entries)) 2)
                 (eql (getf l1 :pass-count) 1)
                 (eql (getf l1 :unverified-count) 1)
                 (equal (getf l1 :fingerprint) (getf l2 :fingerprint))
                 (equal l1 l2)
                 (search "未验证 1 条" (self-iteration-falsifiable-ledger-line l1))
                 (equal sample snapshot))
      (error "self-iteration falsifiable ledger self-check failed"))))

(defun self-iteration-roadmap-verdict-summary (entries)
  "纯函数：汇总路线图条目的状态计数与验收可判定性。
   入参为 self-iteration-roadmap-parse 的结果，返回 plist：
   :total 总数、:done 已完成、:active 进行中、:pending 待评估、
   :missing-accept 缺验收描述、:missing-rollback 缺回滚说明、
   :machine-checkable 验收文本含可自动判定关键词的条目数。只读，不修改入参。"
  (let ((total 0) (done 0) (active 0) (pending 0)
        (no-accept 0) (no-rollback 0) (machine 0))
    (dolist (e entries)
      (let* ((status (first e))
             (note (or (fourth e) "")))
        (incf total)
        (cond ((equal status "已完成") (incf done))
              ((equal status "进行中") (incf active))
              ((equal status "待评估") (incf pending)))
        (unless (search "验收" note) (incf no-accept))
        (unless (search "回滚" note) (incf no-rollback))
        (when (some (lambda (kw) (search kw note))
                    '("断言" "纯函数" "输出" "计数" "返回" "不改变" "前后"))
          (incf machine))))
    (list :total total :done done :active active :pending pending
          :missing-accept no-accept :missing-rollback no-rollback
          :machine-checkable machine)))

(eval-when (:load-toplevel :execute)
  (let* ((sample (list (list "已完成" "P1" "条目A" "验收：断言输出一致；回滚：删除函数")
                       (list "进行中" "P2" "条目B" "验收：人工确认")
                       (list "待评估" "P0" "条目C" "仅文本")))
         (r (self-iteration-roadmap-verdict-summary sample)))
    (unless (and (eql (getf r :total) 3)
                 (eql (getf r :done) 1)
                 (eql (getf r :active) 1)
                 (eql (getf r :pending) 1)
                 (eql (getf r :missing-rollback) 2)
                 (eql (getf r :machine-checkable) 1)
                 (equal (self-iteration-roadmap-verdict-summary sample) r))
      (error "self-iteration roadmap verdict summary self-check failed"))))

(defun self-iteration-root-cause-candidate-draft (trend)
  "纯函数：以跨轮趋势的逐来源残留变化为输入，仅对残留上升且未收敛的来源生成根因候选与最小复核样本清单。只读，不修改入参。"
  (let* ((rows (or (getf trend :sources) '()))
         (cands
           (loop for row in rows
                 for src = (or (getf row :source) "unknown")
                 for delta = (or (getf row :residual-delta) 0)
                 when (and (numberp delta) (plusp delta) (not (getf row :converged-p)))
                   collect (list :source src
                                 :delta delta
                                 :root-cause (format nil "~A 来源残留连续上升，优先核对清理路径" src)
                                 :samples (list (list :source src :delta delta))
                                 :action "复跑该来源最近一次取消样本"))))
    (list :candidates cands
          :candidate-count (length cands)
          :silent-p (null cands)
          :fingerprint (self-iteration-falsifiable-fingerprint cands))))

(eval-when (:load-toplevel :execute)
  (let* ((sample (list :sources (list (list :source "ESC" :residual-delta 2 :converged-p nil)
                                      (list :source "Ctrl+C" :residual-delta 0 :converged-p t))))
         (snapshot (copy-tree sample))
         (r1 (self-iteration-root-cause-candidate-draft sample))
         (r2 (self-iteration-root-cause-candidate-draft sample)))
    (unless (and (eql (getf r1 :candidate-count) 1)
                 (not (getf r1 :silent-p))
                 (equal (getf (first (getf r1 :candidates)) :source) "ESC")
                 (equal (getf r1 :fingerprint) (getf r2 :fingerprint))
                 (equal r1 r2)
                 (equal sample snapshot))
      (error "self-iteration root cause candidate draft self-check failed"))))

(defun self-iteration-root-cause-source-prefix (source)
  "纯函数：把来源名按首个分隔符（- / _ 空格）截断为聚类前缀；非字符串或空串返回 \"unknown\"。只读。"
  (let* ((s (and (stringp source) (trim-whitespace source)))
         (cut (and s (or (position #\- s) (position #\/ s)
                         (position #\_ s) (position #\Space s)))))
    (if (and s (plusp (length s)))
        (if (and cut (plusp cut)) (subseq s 0 cut) s)
        "unknown")))

(defun self-iteration-root-cause-cluster-converge (draft)
  "纯函数：以根因候选清单为输入，按 source 前缀聚类，输出候选簇、合并次数与建议复核顺序。只读，不修改入参。"
  (let ((order '())
        (table (make-hash-table :test #'equal)))
    (dolist (c (or (getf draft :candidates) '()))
      (let* ((src (or (getf c :source) "unknown"))
             (prefix (self-iteration-root-cause-source-prefix src)))
        (unless (gethash prefix table)
          (push prefix order))
        (push c (gethash prefix table))))
    (let* ((clusters
             (loop for prefix in (nreverse order)
                   for members = (nreverse (gethash prefix table))
                   collect (list :prefix prefix
                                 :count (length members)
                                 :merge-count (max 0 (1- (length members)))
                                 :delta-total (loop for m in members
                                                    sum (let ((d (getf m :delta)))
                                                          (if (numberp d) d 0)))
                                 :sources (mapcar (lambda (m) (or (getf m :source) "unknown"))
                                                  members))))
           (sorted (stable-sort clusters
                                (lambda (a b)
                                  (if (= (getf a :count) (getf b :count))
                                      (string< (getf a :prefix) (getf b :prefix))
                                      (> (getf a :count) (getf b :count))))))
           (ordered (loop for cl in sorted
                          for i from 1
                          collect (append cl (list :review-order i)))))
      (list :clusters ordered
            :cluster-count (length ordered)
            :merge-count (loop for cl in ordered sum (getf cl :merge-count))
            :silent-p (null ordered)
            :fingerprint (self-iteration-falsifiable-fingerprint ordered)))))

(eval-when (:load-toplevel :execute)
  (let* ((sample (list :candidates (list (list :source "ESC-a" :delta 1)
                                         (list :source "ESC-b" :delta 2)
                                         (list :source "ESC-c" :delta 0)
                                         (list :source "Ctrl+C" :delta 1))
                       :candidate-count 4))
         (snapshot (copy-tree sample))
         (r1 (self-iteration-root-cause-cluster-converge sample))
         (r2 (self-iteration-root-cause-cluster-converge sample)))
    (unless (and (eql (getf r1 :cluster-count) 2)
                 (eql (getf r1 :merge-count) 2)
                 (equal (getf (first (getf r1 :clusters)) :prefix) "ESC")
                 (eql (getf (first (getf r1 :clusters)) :count) 3)
                 (eql (getf (first (getf r1 :clusters)) :review-order) 1)
                 (equal (getf r1 :fingerprint) (getf r2 :fingerprint))
                 (equal r1 r2)
                 (equal sample snapshot))
      (error "self-iteration root cause cluster converge self-check failed"))))

(defun self-iteration-root-cause-cluster-drift-receipt (prev curr)
  "纯函数：以连续两轮根因聚类输出为输入，输出新增簇、消失簇、计数变化与建议复核顺序。只读，不修改入参。"
  (let* ((prev-clusters (and (listp prev) (getf prev :clusters)))
         (curr-clusters (and (listp curr) (getf curr :clusters)))
         (prev-table (make-hash-table :test #'equal))
         (curr-table (make-hash-table :test #'equal)))
    (dolist (cl prev-clusters)
      (when (and (consp cl) (stringp (getf cl :prefix)))
        (setf (gethash (getf cl :prefix) prev-table)
              (let ((n (getf cl :count))) (if (numberp n) n 0)))))
    (dolist (cl curr-clusters)
      (when (and (consp cl) (stringp (getf cl :prefix)))
        (setf (gethash (getf cl :prefix) curr-table)
              (let ((n (getf cl :count))) (if (numberp n) n 0)))))
    (let* ((added
             (loop for prefix being the hash-keys of curr-table using (hash-value count)
                   unless (gethash prefix prev-table)
                     collect (list :prefix prefix :kind 0 :count count
                                   :action "新增簇，优先复核该来源前缀")))
           (changed
             (loop for prefix being the hash-keys of curr-table using (hash-value count)
                   for prev-count = (gethash prefix prev-table)
                   when (and prev-count (/= prev-count count))
                     collect (list :prefix prefix :kind 1
                                   :prev-count prev-count :count count
                                   :delta (- count prev-count)
                                   :action (if (> count prev-count)
                                               "计数上升，优先复跑该前缀样本"
                                               "计数下降，保持观察"))))
           (removed
             (loop for prefix being the hash-keys of prev-table using (hash-value count)
                   unless (gethash prefix curr-table)
                     collect (list :prefix prefix :kind 2 :count count
                                   :action "消失簇，确认残留是否已清理")))
           (sorted (stable-sort (append added changed removed)
                                (lambda (a b)
                                  (if (= (getf a :kind) (getf b :kind))
                                      (string< (getf a :prefix) (getf b :prefix))
                                      (< (getf a :kind) (getf b :kind)))))))
      (list :rows (loop for row in sorted
                        for i from 1
                        collect (append row (list :review-order i)))
            :added-count (length added)
            :removed-count (length removed)
            :changed-count (length changed)
            :merge-delta (- (let ((n (getf curr :merge-count))) (if (numberp n) n 0))
                            (let ((n (getf prev :merge-count))) (if (numberp n) n 0)))
            :silent-p (null sorted)
            :fingerprint (self-iteration-falsifiable-fingerprint sorted)))))

(eval-when (:load-toplevel :execute)
  (let* ((prev (list :clusters (list (list :prefix "ESC" :count 3)
                                     (list :prefix "Ctrl+C" :count 1))
                     :merge-count 1))
         (curr (list :clusters (list (list :prefix "ESC" :count 4)
                                     (list :prefix "reset" :count 1))
                     :merge-count 2))
         (p-snap (copy-tree prev))
         (c-snap (copy-tree curr))
         (r1 (self-iteration-root-cause-cluster-drift-receipt prev curr))
         (r2 (self-iteration-root-cause-cluster-drift-receipt prev curr)))
    (unless (and (eql (getf r1 :added-count) 1)
                 (eql (getf r1 :removed-count) 1)
                 (eql (getf r1 :changed-count) 1)
                 (eql (getf r1 :merge-delta) 1)
                 (not (getf r1 :silent-p))
                 (equal (mapcar (lambda (row) (getf row :prefix)) (getf r1 :rows))
                        '("reset" "ESC" "Ctrl+C"))
                 (eql (getf (first (getf r1 :rows)) :review-order) 1)
                 (eql (getf (second (getf r1 :rows)) :delta) 1)
                 (equal (getf r1 :fingerprint) (getf r2 :fingerprint))
                 (equal prev p-snap)
                 (equal curr c-snap))
      (error "self-iteration root cause cluster drift receipt self-check failed"))))

(defun self-iteration-memory-name-safe-p (name)
  "记忆名只能作为文件名，禁止路径分隔符与 ..。"
  (and (stringp name)
       (plusp (length (trim-whitespace name)))
       (not (find #\/ name))
       (not (find (code-char 92) name))
       (not (search ".." name))))

(defun self-iteration-save-memory (name description content &key (type "project"))
  "把一条记忆写入自省专属记忆目录；与主进程记忆互不可见。返回 T / NIL。"
  (let ((nm (and (stringp name) (trim-whitespace name))))
    (if (not (self-iteration-memory-name-safe-p nm))
        nil
        (let* ((dir (self-iteration-memory-dir))
               (fp (format nil "~A/~A.md" dir nm))
               (md (format nil "---~%name: ~A~%description: ~A~%metadata:~%  type: ~A~%---~%~%~A~%"
                           nm (or description "") (or type "project") (or content ""))))
          (and (myagent-write-file-direct fp md) t)))))

(defun self-iteration-delete-memory (name)
  "删除一条自省专属记忆；主进程记忆不会被触碰。"
  (and (self-iteration-memory-name-safe-p name)
       (delete-file-or-dir
        (format nil "~A/~A.md" (self-iteration-memory-dir)
                (trim-whitespace name)))))

;;; ── 迭代路线图（可认领清单） ─────────────────────────

(defparameter *self-iteration-roadmap-relative-path* "notes/roadmap.md"
  "迭代路线图文件。每行一条：- [状态][优先级] 条目 | 验收：怎么算完成。
   自省每轮会把「待评估」项按优先级注入 facts，作为巡检之外的认领清单。")

(defparameter *self-iteration-roadmap-statuses* '("已完成" "进行中" "待评估" "搁置")
  "合法状态集合。解析时用它排除文档里的格式示例行（如 [状态][优先级] 条目）。")

(defun self-iteration-roadmap-split-brackets (s)
  "把 \"[状态][优先级] 正文\" 拆成 (状态 优先级 正文)；格式不符返回 nil。"
  (when (and (>= (length s) 6) (char= (char s 0) #\[))
    (let ((c1 (position #\] s :start 1)))
      (when (and c1 (< (1+ c1) (length s)) (char= (char s (1+ c1)) #\[))
        (let ((c2 (position #\] s :start (1+ c1))))
          (when c2
            (list (trim-whitespace (subseq s 1 c1))
                  (trim-whitespace (subseq s (+ c1 2) c2))
                  (trim-whitespace (subseq s (1+ c2))))))))))

(defun self-iteration-roadmap-parse (text)
  "解析路线图文本，返回 ((状态 优先级 条目 备注) ...)；忽略标题与说明行。"
  (loop for line in (uiop:split-string (or text "") :separator '(#\Newline))
        for s = (trim-whitespace line)
        when (and (>= (length s) 7)
                  (char= (char s 0) #\-)
                  (member (char s 1) '(#\Space #\Tab))
                  (char= (char s 2) #\[))
          append (let ((parts (self-iteration-roadmap-split-brackets (subseq s 2))))
                   (when parts
                     (let* ((status (first parts))
                            (prio (second parts))
                            (rest (third parts))
                            (bar (search " | " rest)))
                       (when (and (member status *self-iteration-roadmap-statuses*
                                          :test #'string=)
                                  (stringp prio)
                                  (plusp (length prio))
                                  (char-equal (char prio 0) #\P)
                                  (plusp (length rest)))
                         (list (list status prio
                                     (if bar (trim-whitespace (subseq rest 0 bar)) rest)
                                     (if bar (trim-whitespace (subseq rest (+ bar 3))) "")))))))))

(defun self-iteration-roadmap-keywords (text)
  "纯函数：从文本提取长度>=4 的 ASCII 关键词（小写），供符号覆盖匹配。"
  (let ((tokens '()) (cur '()))
    (flet ((flush ()
             (when (>= (length cur) 4)
               (let ((w (coerce (nreverse cur) 'string)))
                 (unless (member w tokens :test #'string=)
                   (push w tokens))))
             (setf cur '())))
      (loop for ch across (string-downcase (or text ""))
            do (if (or (and (char>= ch #\a) (char<= ch #\z))
                       (and (char>= ch #\0) (char<= ch #\9))
                       (char= ch #\-))
                   (push ch cur)
                   (flush)))
      (flush))
    (nreverse tokens)))

(defun self-iteration-roadmap-symbol-coverage (entries symbols &key (statuses '("进行中")))
  "纯函数：路线图条目到实现符号的覆盖体检。SYMBOLS 为符号名字符串列表；对状态在 STATUSES 的条目，从标题与备注提取 ASCII 关键词并按子串匹配小写符号名。无可提取关键词的条目计入 :skipped 而不误报。返回 plist：:total 受检条目数、:covered 有匹配数、:skipped 无关键词数、:zero 零匹配行（含 :priority :title :keywords :action）。不写盘、不写业务文件、不修改入参。"
  (let ((zero '()) (covered 0) (total 0) (skipped 0))
    (dolist (e entries)
      (when (and (consp e)
                 (member (first e) statuses :test #'equal))
        (incf total)
        (let* ((text (format nil "~A ~A" (or (third e) "") (or (fourth e) "")))
               (tokens (self-iteration-roadmap-keywords text))
               (hit (and tokens
                         (find-if (lambda (sym)
                                    (and (stringp sym)
                                         (some (lambda (tk)
                                                 (search tk (string-downcase sym)))
                                               tokens)))
                                  symbols))))
          (cond ((null tokens) (incf skipped))
                (hit (incf covered))
                (t (push (list :priority (second e)
                                :title (third e)
                                :keywords tokens
                                :action "补实现或核对命名")
                          zero))))))
    (list :total total :covered covered :skipped skipped :zero (nreverse zero))))

(eval-when (:load-toplevel :execute)
  (let* ((sample (list (list "进行中" "P1" "实现 json-depth-guard 深度守卫" "验收：断言")
                       (list "进行中" "P2" "已有 tool-contract-matrix 查询" "验收：返回")
                       (list "进行中" "P2" "新增 nonexistent-feature-xyz 能力" "验收：输出计数")
                       (list "进行中" "P2" "缺少 missing-widget-alpha 实现" "验收：输出计数")
                       (list "已完成" "P0" "已完成 json-depth-guard" "验收：删除")))
         (symbols '("json-depth-guard" "tool-contract-matrix"))
         (before (copy-tree sample))
         (r1 (self-iteration-roadmap-symbol-coverage sample symbols))
         (r2 (self-iteration-roadmap-symbol-coverage sample symbols)))
    (unless (and (eql (getf r1 :total) 4)
                 (eql (getf r1 :covered) 2)
                 (eql (getf r1 :skipped) 0)
                 (eql (length (getf r1 :zero)) 2)
                 (equal (mapcar (lambda (x) (getf x :title)) (getf r1 :zero))
                        '("新增 nonexistent-feature-xyz 能力"
                          "缺少 missing-widget-alpha 实现"))
                 (equal r1 r2)
                 (equal sample before))
      (error "self-iteration roadmap symbol coverage self-check failed"))))

(defun self-iteration-roadmap-anchor-gap-fingerprint (gaps read-next)
  "纯函数：为锚点缺口回执生成稳定指纹，仅依赖排序后的缺口标题、关键词与建议读取文件。"
  (let ((text (with-output-to-string (s)
                (dolist (g gaps)
                  (format s "~A|~A|~{~A~^,~}~%"
                          (getf g :priority) (getf g :title) (getf g :keywords)))
                (format s "~{~A~^,~}" read-next))))
    (format nil "~8,'0X" (logand #xFFFFFFFF (sxhash text)))))

(defun self-iteration-roadmap-anchor-gap-receipt (entries anchors &key (statuses '("进行中" "待评估")))
  "纯函数：路线图条目源码锚点缺口回执。ANCHORS 为 (符号名 . 文件) 列表；对状态在 STATUSES 的条目提取 ASCII 关键词并匹配锚点符号名，未命中的条目计入 :gaps，命中的文件去重排序后放入 :read-next。返回 plist：:checked :gaps :read-next :fingerprint。不写盘、不改入参。"
  (let ((gaps '()) (files '()) (checked 0))
    (dolist (e entries)
      (when (and (consp e)
                 (member (first e) statuses :test #'equal))
        (incf checked)
        (let* ((text (format nil "~A ~A" (or (third e) "") (or (fourth e) "")))
               (tokens (self-iteration-roadmap-keywords text))
               (hit (and tokens
                         (find-if (lambda (a)
                                    (and (consp a)
                                         (stringp (car a))
                                         (stringp (cdr a))
                                         (some (lambda (tk)
                                                 (search tk (string-downcase (car a))))
                                               tokens)))
                                  anchors))))
          (if hit
              (pushnew (cdr hit) files :test #'string=)
              (push (list :priority (second e)
                          :title (third e)
                          :keywords tokens
                          :action "补源码锚点或核对命名")
                    gaps)))))
    (let* ((sorted-gaps (nreverse gaps))
           (read-next (sort (copy-list files) #'string<)))
      (list :checked checked
            :gaps sorted-gaps
            :read-next read-next
            :fingerprint (self-iteration-roadmap-anchor-gap-fingerprint sorted-gaps read-next)))))

(eval-when (:load-toplevel :execute)
  (let* ((sample (list (list "进行中" "P1" "实现 json-depth-guard 深度守卫" "验收：断言")
                       (list "待评估" "P2" "已有 tool-contract-matrix 查询" "验收：返回")
                       (list "进行中" "P2" "新增 nonexistent-feature-xyz 能力" "验收：输出计数")
                       (list "待评估" "P1" "缺少 missing-widget-alpha 实现" "验收：输出计数")))
         (anchors '(("json-depth-guard" . "lisp/json.lisp")
                    ("tool-contract-matrix" . "lisp/tools.lisp")))
         (before (copy-tree sample))
         (r1 (self-iteration-roadmap-anchor-gap-receipt sample anchors))
         (r2 (self-iteration-roadmap-anchor-gap-receipt sample anchors)))
    (unless (and (eql (getf r1 :checked) 4)
                 (eql (length (getf r1 :gaps)) 2)
                 (equal (mapcar (lambda (x) (getf x :title)) (getf r1 :gaps))
                        '("新增 nonexistent-feature-xyz 能力"
                          "缺少 missing-widget-alpha 实现"))
                 (equal (getf r1 :read-next) '("lisp/json.lisp" "lisp/tools.lisp"))
                 (string= (getf r1 :fingerprint) (getf r2 :fingerprint))
                 (equal r1 r2)
                 (equal sample before))
      (error "self-iteration roadmap anchor gap receipt self-check failed"))))

(defun self-iteration-roadmap-symbol-call-coverage (entries definitions call-sites &key (statuses '("进行中")))
  "纯函数：路线图条目覆盖体检的二次核验。DEFINITIONS 为已定义符号名列表，CALL-SITES 为 (符号名 . 文件) 形式列表。对状态在 STATUSES 的条目，关键词命中定义且命中调用点记为 covered，命中定义但无调用点记入 :uncalled（定义未接线），两者皆无记入 :zero。返回 plist：:total :covered :uncalled :zero。不写盘、不改入参。"
  (let ((zero '()) (uncalled '()) (covered 0) (total 0))
    (dolist (e entries)
      (when (and (consp e)
                 (member (first e) statuses :test #'equal))
        (incf total)
        (let* ((text (format nil "~A ~A" (or (third e) "") (or (fourth e) "")))
               (tokens (self-iteration-roadmap-keywords text))
               (defs (and tokens
                          (remove-if-not
                           (lambda (sym)
                             (and (stringp sym)
                                  (some (lambda (tk) (search tk (string-downcase sym))) tokens)))
                           definitions)))
               (called (and defs
                            (remove-if-not
                             (lambda (site)
                               (and (consp site) (member (car site) defs :test #'string=)))
                             call-sites))))
          (cond ((null tokens) nil)
                ((null defs)
                 (push (list :priority (second e) :title (third e) :keywords tokens
                             :action "补实现或核对命名")
                       zero))
                ((null called)
                 (push (list :priority (second e) :title (third e) :keywords tokens
                             :definitions defs :action "接上调用点或标注为预留")
                       uncalled))
                (t (incf covered))))))
    (list :total total :covered covered :uncalled (nreverse uncalled) :zero (nreverse zero))))

(eval-when (:load-toplevel :execute)
  (let* ((sample (list (list "进行中" "P1" "实现 alpha-feature 能力" "验收：断言")
                       (list "进行中" "P2" "实现 beta-feature 能力" "验收：断言")
                       (list "进行中" "P2" "实现 gamma-feature 能力" "验收：断言")
                       (list "已完成" "P0" "已完成 alpha-feature" "验收：删除")))
         (definitions '("alpha-feature" "beta-feature"))
         (call-sites '(("alpha-feature" . "lisp/tools.lisp")))
         (before (copy-tree sample))
         (r1 (self-iteration-roadmap-symbol-call-coverage sample definitions call-sites))
         (r2 (self-iteration-roadmap-symbol-call-coverage sample definitions call-sites)))
    (unless (and (eql (getf r1 :total) 3)
                 (eql (getf r1 :covered) 1)
                 (eql (length (getf r1 :uncalled)) 1)
                 (eql (length (getf r1 :zero)) 1)
                 (equal (getf (first (getf r1 :uncalled)) :title) "实现 beta-feature 能力")
                 (equal (getf (first (getf r1 :zero)) :title) "实现 gamma-feature 能力")
                 (equal r1 r2)
                 (equal sample before))
      (error "self-iteration roadmap symbol call coverage self-check failed"))))

(defun self-iteration-roadmap-downgrade-shadow (entries coverage &key (from "进行中") (to "待评估"))
  "纯函数：零匹配进行中条目到影子降级演练。仅对 COVERAGE 的 :zero 标题且状态为 FROM 的条目，在内存副本中生成降级 diff、依据与回滚命令；不修改入参、不写盘、不改真实路线图。返回 plist：:input :downgraded :skipped :diffs :rollback :fingerprint。"
  (let* ((zero (and (listp coverage) (getf coverage :zero)))
         (targets (mapcar (lambda (z) (and (consp z) (getf z :title))) zero))
         (diffs '()) (skipped '()) (i -1))
    (dolist (e entries)
      (incf i)
      (let ((title (and (consp e) (third e))))
        (when (and (stringp title) (member title targets :test #'equal))
          (if (equal (first e) from)
              (push (list :index i :title title :before from :after to
                          :reason "符号覆盖体检零匹配")
                    diffs)
              (push (list :title title :reason "状态不匹配，跳过") skipped)))))
    (let ((d (nreverse diffs)) (s (nreverse skipped)))
      (list :input (length entries) :downgraded (length d) :skipped s :diffs d
            :rollback (format nil "将 ~D 条条目状态由 ~A 改回 ~A 即回滚" (length d) to from)
            :fingerprint (sxhash (list d s))))))

(eval-when (:load-toplevel :execute)
  (let* ((sample (list (list "进行中" "P1" "条目A" "验收：断言")
                       (list "进行中" "P2" "条目B" "验收：断言")
                       (list "进行中" "P2" "条目C" "验收：断言")))
         (coverage (list :total 3 :covered 1 :skipped 0
                         :zero (list (list :priority "P1" :title "条目A")
                                     (list :priority "P2" :title "条目B"))))
         (before (copy-tree sample))
         (r1 (self-iteration-roadmap-downgrade-shadow sample coverage))
         (r2 (self-iteration-roadmap-downgrade-shadow sample coverage)))
    (unless (and (eql (getf r1 :downgraded) 2)
                 (equal (mapcar (lambda (d) (getf d :title)) (getf r1 :diffs))
                        '("条目A" "条目B"))
                 (null (getf r1 :skipped))
                 (eql (getf r1 :fingerprint) (getf r2 :fingerprint))
                 (search "改回" (getf r1 :rollback))
                 (equal sample before))
      (error "self-iteration roadmap downgrade shadow self-check failed"))))

(defun self-iteration-roadmap-rank (prio)
  "优先级字符串转排序权重：P0 < P1 < P2 < 其他。"
  (cond ((equal prio "P0") 0)
        ((equal prio "P1") 1)
        ((equal prio "P2") 2)
        (t 9)))

(defun self-iteration-roadmap-closeout-rank (entries &key (limit 5))
  "纯函数：对进行中条目做结项分诊排序，取前 LIMIT 条。
   排序口径：可自动判定优先，其次缺回滚优先，同档按 P0<P1<P2；
   返回 plist 列表，含 :priority :title :reason :machine-checkable
   :missing-accept :missing-rollback。只读，不修改入参。"
  (let ((scored '()))
    (dolist (e entries)
      (when (equal (first e) "进行中")
        (let* ((note (or (fourth e) ""))
               (machine (and (some (lambda (kw) (search kw note))
                                   '("断言" "纯函数" "输出" "计数" "返回" "不改变" "前后"))
                             t))
               (no-accept (not (search "验收" note)))
               (no-rollback (not (search "回滚" note)))
               (score (cond ((and machine no-rollback) 0)
                            (machine 1)
                            (no-rollback 2)
                            (t 3)))
               (reason (cond ((and machine no-rollback) "可自动判定且缺回滚")
                             (machine "可自动判定且已含回滚")
                             (no-rollback "不可自动判定且缺回滚")
                             (t "不可自动判定且已含回滚"))))
          (push (list :score score
                      :priority (second e)
                      :title (third e)
                      :reason reason
                      :machine-checkable machine
                      :missing-accept no-accept
                      :missing-rollback no-rollback)
                scored))))
    (let* ((sorted (stable-sort scored
                                (lambda (a b)
                                  (let ((sa (getf a :score)) (sb (getf b :score)))
                                    (if (= sa sb)
                                        (< (self-iteration-roadmap-rank (getf a :priority))
                                           (self-iteration-roadmap-rank (getf b :priority)))
                                        (< sa sb))))))
           (lim (if (and (integerp limit) (plusp limit)) limit 5))
           (n (min lim (length sorted))))
      (subseq sorted 0 n))))

(eval-when (:load-toplevel :execute)
  (let* ((sample (list (list "进行中" "P2" "条目A" "验收：断言输出一致")
                       (list "进行中" "P0" "条目B" "验收：纯函数返回计数；回滚：删除函数")
                       (list "进行中" "P1" "条目C" "仅文本描述无验收")
                       (list "进行中" "P2" "条目D" "验收：人工确认；回滚：手动")
                       (list "进行中" "P1" "条目E" "验收：输出计数；回滚：删除入口")
                       (list "已完成" "P0" "条目F" "验收：断言输出；回滚：删除")))
         (r1 (self-iteration-roadmap-closeout-rank sample))
         (r2 (self-iteration-roadmap-closeout-rank sample)))
    (unless (and (eql (length r1) 5)
                 (eql (length r2) 5)
                 (equal (mapcar (lambda (x) (getf x :title)) r1)
                        '("条目A" "条目B" "条目E" "条目C" "条目D"))
                 (search "可自动判定且缺回滚" (getf (first r1) :reason))
                 (every (lambda (x) (plusp (length (getf x :reason)))) r1)
                 (equal r1 r2)
                 (equal (mapcar #'third sample)
                        '("条目A" "条目B" "条目C" "条目D" "条目E" "条目F"))
                 (equal (fourth (first sample)) "验收：断言输出一致"))
      (error "self-iteration roadmap closeout rank self-check failed"))))

(defun self-iteration-roadmap-closeout-suggestions (entries)
  "纯函数：筛出「进行中且验收含可自动判定关键词」的结项候选。
   返回 plist 列表，按 P0<P1<P2 排序；每项含 :priority :title
   :basis 可判定依据与 :missing 缺失项列表。只读，不修改入参。"
  (let ((candidates '())
        (keywords '("断言" "纯函数" "输出" "计数" "返回" "不改变" "前后")))
    (dolist (e entries)
      (when (equal (first e) "进行中")
        (let* ((prio (second e))
               (title (third e))
               (note (or (fourth e) ""))
               (hit (find-if (lambda (kw) (search kw note)) keywords)))
          (when (and hit (search "验收" note))
            (let ((missing '()))
              (unless (search "回滚" note) (push "回滚" missing))
              (push (list :priority prio
                          :title title
                          :basis (format nil "验收含关键词~A" hit)
                          :missing (nreverse missing))
                    candidates))))))
    (stable-sort candidates
                 (lambda (a b)
                   (< (self-iteration-roadmap-rank (getf a :priority))
                      (self-iteration-roadmap-rank (getf b :priority)))))))

(eval-when (:load-toplevel :execute)
  (let* ((sample (list (list "进行中" "P2" "条目A" "验收：断言输出一致")
                       (list "进行中" "P0" "条目B" "验收：纯函数返回计数；回滚：删除函数")
                       (list "进行中" "P1" "条目C" "验收：人工确认")))
         (before (mapcar #'copy-list sample))
         (r1 (self-iteration-roadmap-closeout-suggestions sample))
         (r2 (self-iteration-roadmap-closeout-suggestions sample)))
    (unless (and (eql (length r1) 2)
                 (equal (mapcar (lambda (x) (getf x :title)) r1)
                        '("条目B" "条目A"))
                 (equal r1 r2)
                 (every (lambda (x)
                          (and (stringp (getf x :basis))
                               (plusp (length (getf x :basis)))
                               (listp (getf x :missing))))
                        r1)
                 (equal (getf (second r1) :missing) '("回滚"))
                 (equal sample before))
      (error "self-iteration roadmap closeout suggestions self-check failed"))))

(defun self-iteration-assertion-sandbox-preview (drafts)
  "纯函数：在内存中对断言草案做只读可执行性预演。
   逐条返回 :title、:status（:pass/:fail）与 :first-diff。
   不 eval、不写盘、不修改入参，真实仓库与影子克隆零写入。"
  (let ((out '()))
    (dolist (d drafts)
      (let* ((title (or (getf d :title) ""))
             (assertion (getf d :assertion))
             (fp (getf d :fingerprint))
             (template (getf d :template))
             (diff (cond
                     ((not (stringp assertion)) "assertion 非字符串")
                     ((zerop (length assertion)) "assertion 为空")
                     ((not (search "期望" assertion)) "assertion 缺少期望描述")
                     ((not (and (stringp fp) (= (length fp) 8))) "fingerprint 非 8 位")
                     ((not (member template '("complete" "missing-rollback")
                                   :test #'equal))
                      "template 键未知")
                     (t nil))))
        (push (list :title title
                    :status (if diff :fail :pass)
                    :first-diff (or diff :none))
              out)))
    (nreverse out)))

(eval-when (:load-toplevel :execute)
  (let* ((sample (list (list :title "正常" :template "complete"
                             :assertion "期望报告含验收依据" :fingerprint "1234ABCD")
                       (list :title "坏断言" :template "complete"
                             :assertion "" :fingerprint "1234ABCD")))
         (before (copy-tree sample))
         (r1 (self-iteration-assertion-sandbox-preview sample))
         (r2 (self-iteration-assertion-sandbox-preview sample)))
    (unless (and (equal r1 r2)
                 (equal (mapcar (lambda (x) (getf x :status)) r1) '(:pass :fail))
                 (equal (getf (second r1) :first-diff) "assertion 为空")
                 (equal sample before))
      (error "self-iteration assertion sandbox preview self-check failed"))))

(defun self-iteration-roadmap-draft-fingerprint (text)
  "纯函数：由文本生成稳定且定长的十六进制指纹，不依赖外部状态与写盘。"
  (let ((h 5381))
    (dotimes (i (length (or text "")))
      (setf h (logand #xFFFFFFFF
                      (+ (* h 33) (char-code (char text i))))))
    (format nil "~8,'0X" h)))

(defun self-iteration-roadmap-closeout-drafts (entries)
  "纯函数：为 self-iteration-roadmap-closeout-suggestions 的每条候选
   生成只读验收草案。每条草案含 :priority :title :basis :missing
   :sample 输入样例、:assertion 断言占位、:manual 人工确认项、
   :template 断言模板键与 :fingerprint 稳定指纹。缺回滚与完整候选
   使用不同模板键与断言占位。不写盘、不 eval、不修改入参。"
  (let ((drafts '()))
    (dolist (c (self-iteration-roadmap-closeout-suggestions entries))
      (let* ((prio (getf c :priority))
             (title (getf c :title))
             (basis (or (getf c :basis) ""))
             (missing (copy-list (getf c :missing)))
             (missing-rollback (and (member "回滚" missing :test #'equal) t))
             (template (if missing-rollback "missing-rollback" "complete"))
             (assertion (if missing-rollback
                            (format nil "期望~A的报告含 ~A，且回滚步骤可执行、前后只读状态不变" title basis)
                            (format nil "期望~A的报告含 ~A，连续两次指纹一致且入参未被修改" title basis)))
             (seed (format nil "~A|~A|~A|~A" prio title basis template)))
        (push (list :priority prio
                    :title title
                    :basis basis
                    :missing missing
                    :template template
                    :sample (format nil "构造条目（~A）~A，运行草案断言" prio title)
                    :assertion assertion
                    :manual (if missing
                                (format nil "需人工确认：~{~A~^、~}" missing)
                                "无需人工确认")
                    :fingerprint (self-iteration-roadmap-draft-fingerprint seed))
              drafts)))
    (nreverse drafts)))

(eval-when (:load-toplevel :execute)
  (let* ((sample (list (list "进行中" "P2" "条目A" "验收：断言输出一致")
                       (list "进行中" "P0" "条目B" "验收：纯函数返回计数；回滚：删除函数")))
         (before (mapcar #'copy-list sample))
         (d1 (self-iteration-roadmap-closeout-drafts sample))
         (d2 (self-iteration-roadmap-closeout-drafts sample)))
    (unless (and (eql (length d1) 2)
                 (equal (mapcar (lambda (x) (getf x :title)) d1)
                        '("条目B" "条目A"))
                 (equal d1 d2)
                 (every (lambda (x)
                          (and (stringp (getf x :fingerprint))
                               (plusp (length (getf x :fingerprint)))
                               (search "构造条目" (getf x :sample))
                               (search "期望" (getf x :assertion))
                               (stringp (getf x :manual))))
                        d1)
                 (equal (getf (second d1) :missing) '("回滚"))
                 (equal (getf (first d1) :template) "complete")
                 (equal (getf (second d1) :template) "missing-rollback")
                 (not (equal (getf (first d1) :assertion)
                             (getf (second d1) :assertion)))
                 (equal sample before))
      (error "self-iteration roadmap closeout drafts self-check failed"))))

;;; ── 自省证据卡：结论绑定路径、行号与内容指纹 ─────────

(defun self-iteration-conclusion-decay (records current-round &key (threshold 10))
  "纯函数：为自省结论记录计算复核截止轮次与 stale 标记。
   RECORDS 每项为 plist，含 :key、:generated、:last-reviewed（整数轮次）。
   CURRENT-ROUND 为当前轮次；超过 LAST-REVIEWED + THRESHOLD 即标记 stale。
   返回 plist 列表，不写盘、不修改入参。"
  (let ((limit (if (and (integerp threshold) (>= threshold 0)) threshold 10))
        (now (if (integerp current-round) current-round 0))
        (rows '()))
    (dolist (record records)
      (when (and (listp record)
                 (ignore-errors (evenp (length record))))
        (let* ((gen (if (integerp (getf record :generated))
                        (getf record :generated) 0))
               (reviewed (if (integerp (getf record :last-reviewed))
                             (getf record :last-reviewed) gen))
               (deadline (+ reviewed limit))
               (key (if (stringp (getf record :key)) (getf record :key) "")))
          (push (list :key key :generated gen :last-reviewed reviewed
                      :deadline deadline :stale (> now deadline))
                rows))))
    (stable-sort (nreverse rows)
                 (lambda (a b)
                   (let ((da (getf a :deadline)) (db (getf b :deadline)))
                     (if (= da db)
                         (string< (getf a :key) (getf b :key))
                         (< da db)))))))

(defun self-iteration-conclusion-recheck-queue (records current-round &key (threshold 10) (limit 20))
  "纯函数：从衰减结果中筛出 stale 结论，生成只读复检队列。
   返回 (:total 总数 :stale-count 过期数 :queue 队列 :fingerprint 指纹)；
   队列按截止轮次升序，不写盘、不修改入参。"
  (let* ((decayed (self-iteration-conclusion-decay records current-round
                                                  :threshold threshold))
         (stale (remove-if-not (lambda (row) (getf row :stale)) decayed))
         (lim (if (and (integerp limit) (plusp limit)) limit 20))
         (n (min lim (length stale)))
         (queue (subseq stale 0 n)))
    (list :total (length decayed)
          :stale-count (length stale)
          :queue queue
          :fingerprint (or (self-iteration-promotion-fingerprint
                            (format nil "~S" queue))
                           ""))))

(eval-when (:load-toplevel :execute)
  (let* ((records (list (list :key "a" :generated 0 :last-reviewed 0)
                        (list :key "b" :generated 0 :last-reviewed 0)
                        (list :key "c" :generated 0 :last-reviewed 9)))
         (before (copy-tree records))
         (r1 (self-iteration-conclusion-recheck-queue records 10 :threshold 3))
         (r2 (self-iteration-conclusion-recheck-queue records 10 :threshold 3)))
    (unless (and (eql (getf r1 :stale-count) 2)
                 (eql (length (getf r1 :queue)) 2)
                 (every (lambda (row)
                          (and (integerp (getf row :deadline))
                               (getf row :stale)))
                        (getf r1 :queue))
                 (equal r1 r2)
                 (equal records before))
      (error "self-iteration conclusion decay self-check failed"))))

(defun self-iteration-evidence-fingerprint (text)
  "纯函数：证据内容指纹；非字符串或空串返回 NIL。"
  (and (stringp text)
       (plusp (length text))
       (self-iteration-roadmap-draft-fingerprint text)))

(defun self-iteration-evidence-line-range (text needle)
  "纯函数：NEEDLE 在 TEXT 中首次出现的 (起始行 . 结束行)，行号从 1 起；未命中返回 NIL。"
  (let ((pos (and (stringp text)
                  (stringp needle)
                  (plusp (length needle))
                  (search needle text))))
    (when pos
      (cons (1+ (count #\Newline text :end pos))
            (1+ (count #\Newline text :end (+ pos (length needle))))))))

(defun self-iteration-evidence-card (path text &key needle)
  "纯函数：构造只读证据卡，含路径、行号区间、字符数、内容指纹与复核命令。
   NEEDLE 未命中时整段记为第 1 行。不写盘、不修改入参。"
  (let* ((body (if (stringp text) text ""))
         (range (and (stringp needle) (self-iteration-evidence-line-range body needle)))
         (rel (if (stringp path) path "")))
    (list :path rel
          :start-line (if range (car range) 1)
          :end-line (if range (cdr range) 1)
          :chars (length body)
          :fingerprint (or (self-iteration-evidence-fingerprint body) "")
          :stale nil
          :verify (format nil "(self-iteration-evidence-check ~S)" rel))))

(defun self-iteration-evidence-review (card &key current-text)
  "纯函数：复核证据卡；CURRENT-TEXT 缺失或指纹漂移时把 :stale 置 T。不修改入参。"
  (let* ((copy (copy-list card))
         (cur (if (stringp current-text) current-text nil))
         (fp (and cur (self-iteration-evidence-fingerprint cur)))
         (stale (not (and fp
                          (stringp (getf card :fingerprint))
                          (equal fp (getf card :fingerprint))))))
    (setf (getf copy :stale) stale)
    copy))

(defun self-iteration-evidence-cards (entries)
  "纯函数：批量构造证据卡；ENTRIES 每项为 (相对路径 全文 定位片段)。"
  (let ((cards '()))
    (dolist (e entries)
      (push (self-iteration-evidence-card (first e) (second e) :needle (third e))
            cards))
    (nreverse cards)))

(defun self-iteration-evidence-check (relative)
  "只读：返回 RELATIVE 的当前字符数与指纹；缺失或读取失败时 :stale 为 T。"
  (let* ((path (and (stringp relative)
                    (ignore-errors (self-iteration-project-path relative))))
         (text (and path (ignore-errors (self-iteration-read-text path))))
         (fp (self-iteration-evidence-fingerprint text))
         (stale (not (and fp (plusp (length fp))))))
    (list :path (if (stringp relative) relative "")
          :chars (if (stringp text) (length text) 0)
          :fingerprint (or fp "")
          :stale stale)))

(defun self-iteration-evidence-review-file (card)
  "只读：按卡片 :path 复核指纹漂移；文件缺失、读取失败或指纹不一致标记 :stale，不写盘。"
  (let* ((rel (getf card :path))
         (cur (and (stringp rel) (self-iteration-evidence-check rel)))
         (copy (copy-list card))
         (stale (or (null cur)
                    (getf cur :stale)
                    (not (equal (getf cur :fingerprint)
                                (getf card :fingerprint))))))
    (setf (getf copy :stale) (and stale t))
    copy))

(defun self-iteration-evidence-drift (card current-text)
  "纯函数：返回单张证据卡相对 CURRENT-TEXT 的漂移行，含 stale、missing 与字符漂移量。"
  (let* ((cur (if (stringp current-text) current-text nil))
         (reviewed (self-iteration-evidence-review card :current-text cur))
         (prev (let ((c (and (consp card) (getf card :chars))))
                 (if (integerp c) c 0)))
         (chars (if cur (length cur) 0)))
    (list :path (if (consp card) (getf card :path) "")
          :stale (and (getf reviewed :stale) t)
          :missing (null cur)
          :drift (abs (- chars prev)))))

(defun self-iteration-evidence-batch-review (cards current-texts)
  "纯函数：批量复核证据卡。CURRENT-TEXTS 为 (路径 . 全文) 的 alist；
   返回 (:total 总数 :stale-count 漂移数 :stale 漂移行)，不写盘、不修改入参。"
  (let ((rows '()) (count 0) (total 0))
    (dolist (card cards)
      (incf total)
      (let* ((rel (and (consp card) (getf card :path)))
             (pair (and (stringp rel)
                        (listp current-texts)
                        (find rel current-texts
                              :key (lambda (p) (and (consp p) (car p)))
                              :test #'equal)))
             (row (self-iteration-evidence-drift card (and (consp pair) (cdr pair)))))
        (when (getf row :stale)
          (incf count)
          (push row rows))))
    (list :total total :stale-count count :stale (nreverse rows))))

;;; ── 证据卡读取预算分配器：只读，按预期信息增益分配单轮读取名额 ───

(defun self-iteration-read-budget-plan (cards items limit)
  "纯函数：按 stale 证据卡数与路线图进行中条目数计算每个候选文件的预期信息增益，
   在 LIMIT 个读取名额内输出建议读取清单与延后清单，返回
   (:limit :selected :deferred :rows :fingerprint)；只读，不修改入参，也不改动读取上限变量。"
  (labels ((valid-path-p (p)
             (and (stringp p) (plusp (length p))))
           (unique-paths (cs)
             (let ((seen (make-hash-table :test #'equal))
                   (out '()))
               (dolist (card (if (listp cs) cs nil))
                 (let ((path (and (consp card) (getf card :path))))
                   (when (and (valid-path-p path)
                              (not (gethash path seen)))
                     (setf (gethash path seen) t)
                     (push path out))))
               (nreverse out)))
           (stale-count (path)
             (count-if (lambda (card)
                         (and (consp card)
                              (equal (getf card :path) path)
                              (getf card :stale)))
                       (if (listp cards) cards nil)))
           (in-progress-count (path)
             (if (not (listp items))
                 0
                 (count-if (lambda (it)
                             (and (consp it)
                                  (equal (first it) "进行中")
                                  (or (and (valid-path-p (third it))
                                           (search path (third it)))
                                      (and (valid-path-p (fourth it))
                                           (search path (fourth it))))))
                           items))))
    (let* ((cap (if (and (integerp limit) (plusp limit)) limit 0))
           (rows (mapcar (lambda (path)
                           (let* ((s (stale-count path))
                                  (ip (in-progress-count path)))
                             (list :path path :stale s :in-progress ip
                                   :gain (+ (* 3 s) ip))))
                         (unique-paths cards))))
      (setf rows
            (sort rows
                  (lambda (a b)
                    (let ((ga (getf a :gain)) (gb (getf b :gain)))
                      (cond ((> ga gb) t)
                            ((< ga gb) nil)
                            (t (string< (getf a :path) (getf b :path))))))))
      (let* ((take (min cap (length rows)))
             (selected (mapcar (lambda (r) (getf r :path))
                               (subseq rows 0 take)))
             (deferred (mapcar (lambda (r) (getf r :path))
                               (subseq rows take)))
             (canon (with-output-to-string (out)
                      (format out "limit=~D" cap)
                      (dolist (r rows)
                        (format out "~%~A|~D|~D|~D"
                                (getf r :path) (getf r :stale)
                                (getf r :in-progress) (getf r :gain))))))
        (list :limit cap
              :selected selected
              :deferred deferred
              :rows rows
              :fingerprint (or (self-iteration-evidence-fingerprint canon) ""))))))

;;; ── 读取预算对照回执：只读，比较建议清单与真实读取序列 ───

(defun self-iteration-read-budget-drift (plan actual-reads)
  "纯函数：比较读取预算分配器的建议清单与真实读取文件序列，输出命中率、
   延后误读清单、未读建议项与校准建议，并附稳定指纹；只读，不修改入参。"
  (labels ((norm (xs)
             (let ((seen (make-hash-table :test #'equal))
                   (out '()))
               (dolist (x (if (listp xs) xs nil))
                 (when (and (stringp x) (plusp (length x))
                            (not (gethash x seen)))
                   (setf (gethash x seen) t)
                   (push x out)))
               (nreverse out))))
    (let* ((selected (norm (and (consp plan) (getf plan :selected))))
           (deferred (norm (and (consp plan) (getf plan :deferred))))
           (actual (norm actual-reads))
           (hits (count-if (lambda (p) (member p actual :test #'equal)) selected))
           (total (length actual))
           (rate (if (plusp total) (/ (float hits) total) 0.0))
           (misread (remove-if-not (lambda (p) (member p actual :test #'equal))
                                   deferred))
           (missed (remove-if-not (lambda (p) (not (member p actual :test #'equal)))
                                  selected)))
      (list :selected selected
            :deferred deferred
            :actual actual
            :hits hits
            :total total
            :hit-rate rate
            :misread misread
            :missed missed
            :advice (cond ((and (zerop total) (null selected)) "暂无样本")
                          ((>= rate 0.8) "维持当前分配")
                          ((plusp (length misread)) "上调延后项权重并复核收益模型")
                          (t "缩小建议清单并优先延后项"))
            :fingerprint
            (or (self-iteration-evidence-fingerprint
                 (format nil "sel=~{~A~^,~}|def=~{~A~^,~}|act=~{~A~^,~}"
                         selected deferred actual))
                "")))))

;;; 空转瓶颈归因（idle-bottleneck）：将只读链路中的空转回执归一为可复用文本。
(defun self-iteration-idle-receipt-attribution-line (source reason &optional sample)
  "纯函数：把只读链路中的空转回执归一为归因与最小样本建议；REASON 取
   :no-input / :switch-off / :wiring-missing，返回单行只读文本与稳定指纹。"
  (let* ((reason (or reason :no-input))
         (category (case reason
                     (:no-input "无输入")
                     (:switch-off "开关关闭")
                     (:wiring-missing "接线缺失")
                     (t "未分类")))
         (sample (or sample
                     (case reason
                       (:no-input "注入一条最小只读样本后重跑")
                       (:switch-off "开启对应开关后重跑一次")
                       (:wiring-missing "补一处调用点后重跑")
                       (t "补充来源与原因后重跑"))))
         (canon (format nil "~A|~A|~A" source reason sample)))
    (format nil "~A；归因 ~A；最小样本 ~A；fp ~A"
            source category sample
            (or (self-iteration-evidence-fingerprint canon) ""))))

(defun self-iteration-idle-receipt-attribution-bus (receipts)
  "纯函数：汇总多条空转回执，按无输入、开关关闭、接线缺失三类归因计数，
   输出各类最小样本建议与稳定指纹；只读，不写自省记忆目录。"
  (let* ((rows (remove-if-not #'consp (if (listp receipts) receipts nil)))
         (total (length rows))
         (reason-of (lambda (row) (or (getf row :reason) :no-input)))
         (count-of (lambda (reason)
                     (count-if (lambda (row) (eq (funcall reason-of row) reason)) rows)))
         (no-input (funcall count-of :no-input))
         (switch-off (funcall count-of :switch-off))
         (wiring-missing (funcall count-of :wiring-missing))
         (unclassified (- total no-input switch-off wiring-missing))
         (samples (list :no-input "注入一条最小只读样本后重跑"
                        :switch-off "开启对应开关后重跑一次"
                        :wiring-missing "补一处调用点后重跑"
                        :unclassified "补充来源与原因后重跑"))
         (fingerprint
           (or (self-iteration-evidence-fingerprint
                (format nil "bus|total=~D|no-input=~D|switch-off=~D|wiring-missing=~D|unclassified=~D"
                        total no-input switch-off wiring-missing unclassified))
               (sxhash (format nil "idle-bus=~D" total)))))
    (list :total total
          :counts (list :no-input no-input
                        :switch-off switch-off
                        :wiring-missing wiring-missing
                        :unclassified unclassified)
          :samples samples
          :zero-p (zerop total)
          :fingerprint fingerprint)))

(defun self-iteration-idle-receipt-attribution-selftest ()
  "纯函数：对空转回执归因跑无输入、开关关闭、接线缺失三类样例，断言归因与最小样本，输出两次复算一致性与稳定指纹；只调用归因纯函数，不读写自省记忆目录。"
  (let* ((cases (list (list "无输入样例" :no-input "无输入" "注入一条最小只读样本后重跑")
                      (list "开关关闭样例" :switch-off "开关关闭" "开启对应开关后重跑一次")
                      (list "接线缺失样例" :wiring-missing "接线缺失" "补一处调用点后重跑")))
         (run (lambda ()
                (mapcar (lambda (c)
                          (destructuring-bind (src reason cat sample) c
                            (let ((line (self-iteration-idle-receipt-attribution-line src reason)))
                              (list :source src
                                    :reason reason
                                    :pass-p (and (search (format nil "归因 ~A" cat) line)
                                                 (search sample line) t)
                                    :line line))))
                        cases)))
         (first-run (funcall run))
         (second-run (funcall run))
         (total (length first-run))
         (passed (count-if (lambda (r) (getf r :pass-p)) first-run))
         (stable-p (and (equal first-run second-run) t)))
    (list :cases first-run
          :passed passed
          :total total
          :all-pass-p (and (plusp total) (= passed total))
          :stable-p stable-p
          :bus (self-iteration-idle-receipt-attribution-bus
                (mapcar (lambda (c) (list :source (first c) :reason (second c))) cases))
          :fingerprint (sxhash (format nil "idle-attribution-selftest=~D/~D|stable=~A"
                                       passed total stable-p)))))

(defun self-iteration-read-budget-drift-line (plan actual-reads)
  "纯函数：把读取预算对照回执格式化为单行只读摘要；无样本时明确跳过。"
  (let ((report (and (consp plan)
                     (self-iteration-read-budget-drift plan actual-reads))))
    (if (null report)
        (self-iteration-idle-receipt-attribution-line
         "读取预算对照回执：暂无实际读取样本，跳过校准" :no-input
         "注入一条读取预算对照回执后重跑")
        (format nil "读取预算对照回执：命中率 ~,2F，延后误读 ~D 条，建议 ~A；fp ~A"
                (getf report :hit-rate)
                (length (getf report :misread))
                (getf report :advice)
                (getf report :fingerprint)))))

;;; ── 读取预算对照到分配器权重自校正：只读，输出权重草案 ───

(defun self-iteration-read-budget-weight-draft (receipts)
  "纯函数：以多轮读取预算对照回执的命中率与延后误读为基础，输出 stale 权重与
   进行中权重的调整草案、依据与回滚命令；基线 3:1，只读，不改分配器入参。"
  (let* ((rows (remove-if-not
                (lambda (r)
                  (and (consp r)
                       (or (numberp (getf r :hit-rate))
                           (numberp (getf r :misread-count))
                           (listp (getf r :misread)))))
                (if (listp receipts) receipts nil)))
         (n (length rows))
         (rates (mapcar (lambda (r)
                          (let ((v (getf r :hit-rate)))
                            (if (numberp v) (float v) 0.0)))
                        rows))
         (misreads (mapcar (lambda (r)
                             (let ((m (getf r :misread))
                                   (c (getf r :misread-count)))
                               (cond ((numberp c) c)
                                     ((listp m) (length m))
                                     (t 0))))
                           rows))
         (avg-rate (if (plusp n) (/ (reduce #'+ rates) n) 0.0))
         (total-misread (reduce #'+ misreads :initial-value 0))
         (stale-w 3)
         (in-progress-w 1)
         (action (cond ((zerop n) "暂无对照样本，维持 3:1 基线")
                       ((and (>= avg-rate 0.8) (zerop total-misread))
                        "命中率达标且无延后误读，维持 3:1")
                       ((plusp total-misread)
                        "延后误读偏高，上调进行中权重")
                       ((< avg-rate 0.6)
                        "命中率偏低，上调 stale 权重")
                       (t "样本平稳，维持 3:1")))
         (draft-stale (if (and (plusp n) (< avg-rate 0.6)
                               (zerop total-misread))
                          4 stale-w))
         (draft-in-progress (if (and (plusp n) (plusp total-misread))
                                2 in-progress-w))
         (canon (format nil "n=~D|rate=~,3F|mis=~D|w=~D:~D"
                        n avg-rate total-misread
                        draft-stale draft-in-progress)))
    (list :samples n
          :avg-hit-rate avg-rate
          :total-misread total-misread
          :stale-weight draft-stale
          :in-progress-weight draft-in-progress
          :baseline "3:1"
          :action action
          :rollback "删除权重草案纯函数与事实注入行即恢复固定 3:1 权重"
          :fingerprint (or (self-iteration-evidence-fingerprint canon) ""))))

(defun self-iteration-read-budget-weight-draft-line (receipts)
  "纯函数：把权重自校正草案格式化为单行只读摘要；无样本时明确维持基线。"
  (let ((report (and (listp receipts) receipts
                     (self-iteration-read-budget-weight-draft receipts))))
    (if (null report)
        "读取预算权重草案：暂无对照样本，维持 3:1 基线"
        (format nil "读取预算权重草案：stale ~D / 进行中 ~D（~A）；fp ~A"
                (getf report :stale-weight)
                (getf report :in-progress-weight)
                (getf report :action)
                (getf report :fingerprint)))))

;;; ── 权重草案到影子分配器反事实重放：只读，基线 vs 草案重排同一候选集 ───

(defun self-iteration-read-budget-replay-rank (cards items stale-w in-progress-w limit)
  "纯函数：按给定 STALE-W 与 IN-PROGRESS-W 对候选文件排序并取前 LIMIT 个，
   返回 (:weights :selected :deferred)；只读，不修改入参。"
  (labels ((valid-path-p (p)
             (and (stringp p) (plusp (length p))))
           (unique-paths (cs)
             (let ((seen (make-hash-table :test #'equal))
                   (out '()))
               (dolist (card (if (listp cs) cs nil))
                 (let ((path (and (consp card) (getf card :path))))
                   (when (and (valid-path-p path)
                              (not (gethash path seen)))
                     (setf (gethash path seen) t)
                     (push path out))))
               (nreverse out)))
           (stale-count (path)
             (count-if (lambda (card)
                         (and (consp card)
                              (equal (getf card :path) path)
                              (getf card :stale)))
                       (if (listp cards) cards nil)))
           (ip-count (path)
             (if (not (listp items))
                 0
                 (count-if (lambda (it)
                             (and (consp it)
                                  (equal (first it) "进行中")
                                  (or (and (valid-path-p (third it))
                                           (search path (third it)))
                                      (and (valid-path-p (fourth it))
                                           (search path (fourth it))))))
                           items))))
    (let* ((sw (if (and (integerp stale-w) (plusp stale-w)) stale-w 3))
           (iw (if (and (integerp in-progress-w) (plusp in-progress-w))
                   in-progress-w 1))
           (cap (if (and (integerp limit) (plusp limit)) limit 0))
           (rows (mapcar (lambda (p)
                           (let ((s (stale-count p))
                                 (ip (ip-count p)))
                             (list :path p :stale s :in-progress ip
                                   :gain (+ (* sw s) (* iw ip)))))
                         (unique-paths cards))))
      (setf rows
            (sort rows
                  (lambda (a b)
                    (let ((ga (getf a :gain)) (gb (getf b :gain)))
                      (cond ((> ga gb) t)
                            ((< ga gb) nil)
                            (t (string< (getf a :path) (getf b :path)))))))) 
      (let ((take (min cap (length rows))))
        (list :weights (format nil "~D:~D" sw iw)
              :selected (mapcar (lambda (r) (getf r :path))
                                (subseq rows 0 take))
              :deferred (mapcar (lambda (r) (getf r :path))
                                (subseq rows take)))))))

(defun self-iteration-read-budget-replay (cards items limit receipts actual-reads)
  "纯函数：读取预算权重草案的影子反事实重放。以基线 3:1 与草案权重分别对同一候选集
   排序，输出两套选中清单差异、命中率变化与回滚命令；只读，不修改入参，也不改真实
   分配器的权重与单轮读取上限。"
  (let* ((draft (and (listp receipts) receipts
                     (self-iteration-read-budget-weight-draft receipts)))
         (draft-w (if (consp draft) (getf draft :stale-weight) 3))
         (draft-ip (if (consp draft) (getf draft :in-progress-weight) 1))
         (base (self-iteration-read-budget-replay-rank cards items 3 1 limit))
         (prop (self-iteration-read-budget-replay-rank cards items
                                                       draft-w draft-ip limit))
         (actual (let ((seen (make-hash-table :test #'equal))
                       (out '()))
                   (dolist (x (if (listp actual-reads) actual-reads nil))
                     (when (and (stringp x) (plusp (length x))
                                (not (gethash x seen)))
                       (setf (gethash x seen) t)
                       (push x out)))
                   (nreverse out)))
         (only-draft (remove-if (lambda (p)
                                  (member p (getf base :selected) :test #'equal))
                                (getf prop :selected)))
         (only-base (remove-if (lambda (p)
                                 (member p (getf prop :selected) :test #'equal))
                               (getf base :selected)))
         (rate-of (lambda (sel)
                    (let ((hits (count-if (lambda (p)
                                            (member p actual :test #'equal))
                                          sel)))
                      (if (plusp (length actual))
                          (/ (float hits) (length actual))
                          0.0))))
         (base-rate (funcall rate-of (getf base :selected)))
         (draft-rate (funcall rate-of (getf prop :selected)))
         (canon (format nil "limit=~D|base=~{~A~^,~}|draft=~{~A~^,~}"
                        (if (and (integerp limit) (plusp limit)) limit 0)
                        (getf base :selected) (getf prop :selected))))
    (list :baseline base
          :draft prop
          :only-draft only-draft
          :only-base only-base
          :base-hit-rate base-rate
          :draft-hit-rate draft-rate
          :hit-rate-delta (- draft-rate base-rate)
          :samples (length actual)
          :action (cond ((null actual) "无实际读取样本，仅输出选中差异")
                        ((plusp (length only-draft))
                         "草案改动选中集，需人工复核后再采纳")
                        (t "草案与基线选中一致，维持 3:1"))
          :rollback "删除反事实重放函数与报告入口即恢复仅权重草案配额自适应建议"
          :fingerprint (or (self-iteration-evidence-fingerprint canon) ""))))

(defun self-iteration-read-budget-replay-line (cards items limit receipts actual-reads)
  "纯函数：把反事实重放结果格式化为单行只读摘要；无候选文件时明确跳过。"
  (if (null (and (listp cards) cards))
      "读取预算反事实重放：暂无候选文件，跳过"
      (let ((report (self-iteration-read-budget-replay cards items limit
                                                       receipts actual-reads)))
        (format nil "读取预算反事实重放：基线 ~{~A~^,~} -> 草案 ~{~A~^,~}；差异 ~D 项，命中率 ~,2F -> ~,2F；fp ~A"
                (getf (getf report :baseline) :selected)
                (getf (getf report :draft) :selected)
                (+ (length (getf report :only-draft))
                   (length (getf report :only-base)))
                (getf report :base-hit-rate)
                (getf report :draft-hit-rate)
                (getf report :fingerprint)))))

;;; ── 证据卡漂移与路线图状态联动：只列 stale 并给建议动作 ───

(defun self-iteration-evidence-roadmap-action (status)
  "纯函数：按路线图条目状态给出证据卡漂移后的建议动作。"
  (cond ((equal status "已完成") "降级为待评估")
        ((equal status "进行中") "复核")
        ((equal status "待评估") "复核")
        (t "复核")))

(defun self-iteration-evidence-roadmap-match (path items)
  "纯函数：按标题或备注是否包含 PATH 匹配路线图条目；无匹配返回 NIL。"
  (and (stringp path)
       (plusp (length path))
       (find-if (lambda (it)
                  (and (consp it)
                       (or (and (stringp (third it)) (search path (third it)))
                           (and (stringp (fourth it)) (search path (fourth it))))))
                items)))

(defun self-iteration-evidence-roadmap-linkage (cards current-texts items)
  "纯函数：批量复核证据卡并与路线图条目联动，只列 stale 行，
   每行附条目当前状态与建议动作（复核 / 降级为待评估）。
   不写盘、不修改入参、不修改路线图。"
  (let* ((review (self-iteration-evidence-batch-review cards current-texts))
         (rows '()))
    (dolist (row (getf review :stale))
      (let* ((path (getf row :path))
             (hit (self-iteration-evidence-roadmap-match path items)))
        (push (list :path path
                    :status (if (consp hit) (first hit) "未关联")
                    :priority (if (consp hit) (second hit) "")
                    :title (if (consp hit) (third hit) "")
                    :action (self-iteration-evidence-roadmap-action
                             (and (consp hit) (first hit)))
                    :drift (getf row :drift)
                    :missing (getf row :missing))
              rows)))
    (list :total (getf review :total)
          :stale-count (getf review :stale-count)
          :rows (nreverse rows))))

(eval-when (:load-toplevel :execute)
  (let* ((body "(defun alpha ()) (defun beta ())")
         (cards (self-iteration-evidence-cards
                 (list (list "lisp/alpha.lisp" body "alpha")
                       (list "lisp/beta.lisp" body "beta"))))
         (texts (list (cons "lisp/alpha.lisp" body)
                      (cons "lisp/beta.lisp" "(defun beta ())")))
         (items (list (list "进行中" "P1" "证据卡联动 lisp/beta.lisp" "验收：联动报告只列 stale")))
         (snapshot (copy-tree items))
         (r1 (self-iteration-evidence-roadmap-linkage cards texts items))
         (r2 (self-iteration-evidence-roadmap-linkage cards texts items))
         (row (first (getf r1 :rows))))
    (unless (and (eql (getf r1 :total) 2)
                 (eql (getf r1 :stale-count) 1)
                 (equal (mapcar (lambda (x) (getf x :path)) (getf r1 :rows))
                        '("lisp/beta.lisp"))
                 (equal (getf row :status) "进行中")
                 (equal (getf row :action) "复核")
                 (equal r1 r2)
                 (equal items snapshot))
      (error "self-iteration evidence roadmap linkage self-check failed"))))

(eval-when (:load-toplevel :execute)
  (let* ((body "(defun alpha ()) (defun beta ())")
         (spec (list (list "lisp/self-iteration.lisp" body "alpha")
                     (list "lisp/self-iteration.lisp" body "beta")
                     (list "lisp/__self_iteration_missing__.lisp" "x" "x")))
         (cards (self-iteration-evidence-cards spec))
         (again (self-iteration-evidence-cards spec))
         (texts (list (cons "lisp/self-iteration.lisp" body)))
         (r1 (self-iteration-evidence-batch-review cards texts))
         (r2 (self-iteration-evidence-batch-review cards texts)))
    (unless (and (eql (length cards) 3)
                 (equal (mapcar (lambda (c) (getf c :fingerprint)) cards)
                        (mapcar (lambda (c) (getf c :fingerprint)) again))
                 (eql (getf r1 :total) 3)
                 (eql (getf r1 :stale-count) 1)
                 (equal (mapcar (lambda (x) (getf x :path)) (getf r1 :stale))
                        '("lisp/__self_iteration_missing__.lisp"))
                 (equal r1 r2)
                 (equal texts (list (cons "lisp/self-iteration.lisp" body))))
      (error "self-iteration evidence batch review self-check failed"))))

(eval-when (:load-toplevel :execute)
  (let* ((s1 "(defun self-iteration-roadmap-draft-fingerprint (text)")
         (s2 "(defun self-iteration-promotion-fingerprint (text)")
         (s3 "- [进行中][P2] 只读诊断信封：json 解码、路径解析、配置溯源失败统一返回 :diagnostics（偏移、行列、上下文、建议动作）| 验收：三类只读失败样本产出同构信封，缺字段时回退原文错误；回滚：删除信封构造函数与调用分支即恢复原错误文本")
         (spec (list (list "lisp/self-iteration.lisp" s1 "draft-fingerprint")
                     (list "lisp/self-iteration.lisp" s2 "promotion-fingerprint")
                     (list "notes/roadmap.md" s3 "只读诊断信封")))
         (cards (self-iteration-evidence-cards spec))
         (again (self-iteration-evidence-cards spec))
         (ok (self-iteration-evidence-review (first cards) :current-text s1))
         (stale-missing (self-iteration-evidence-review (first cards) :current-text nil))
         (stale-drift (self-iteration-evidence-review (first cards)
                                                      :current-text (concatenate 'string s1 " ")))
         (missing (self-iteration-evidence-review-file
                   (self-iteration-evidence-card "lisp/__self_iteration_missing__.lisp" "x"))))
    (unless (and (eql (length cards) 3)
                 (equal (mapcar (lambda (c) (getf c :fingerprint)) cards)
                        (mapcar (lambda (c) (getf c :fingerprint)) again))
                 (every (lambda (c)
                          (and (stringp (getf c :path))
                               (plusp (length (getf c :path)))
                               (eql (length (getf c :fingerprint)) 8)
                               (>= (getf c :start-line) 1)
                               (>= (getf c :end-line) (getf c :start-line))
                               (search "self-iteration-evidence-check" (getf c :verify))))
                        cards)
                 (not (getf ok :stale))
                 (getf stale-missing :stale)
                 (getf stale-drift :stale)
                 (getf missing :stale)
                 (null (getf (first cards) :stale)))
      (error "self-iteration evidence card self-check failed"))))

(defun self-iteration-roadmap-items ()
  "读取路线图文件并解析；文件缺失或读取失败返回 nil。"
  (let* ((path (ignore-errors
                (self-iteration-project-path *self-iteration-roadmap-relative-path*)))
         (text (and path (self-iteration-read-text path))))
    (and (stringp text) (self-iteration-roadmap-parse text))))

(defun self-iteration-roadmap-brief (&key (limit 4))
  "把路线图汇总成一行：各状态计数 + 按优先级取前 LIMIT 条待评估项。"
  (let* ((items (self-iteration-roadmap-items))
         (count-of (lambda (st) (count-if (lambda (it) (equal (first it) st)) items)))
         (pending (remove-if-not (lambda (it) (equal (first it) "待评估")) items))
         (sorted (sort (copy-list pending)
                       (lambda (a b)
                         (< (self-iteration-roadmap-rank (second a))
                            (self-iteration-roadmap-rank (second b))))))
         (picked (subseq sorted 0 (min limit (length sorted)))))
    (when items
      (format nil "已完成 ~D / 进行中 ~D / 待评估 ~D；优先：~A"
              (funcall count-of "已完成")
              (funcall count-of "进行中")
              (funcall count-of "待评估")
              (if picked
                  (format nil "~{~A~^；~}"
                          (mapcar (lambda (it)
                                    (format nil "[~A] ~A" (second it) (third it)))
                                  picked))
                  "无")))))

(defun self-iteration-roadmap-normalize-key (text)
  "把路线图条目归一化为关键词串：去空白与常见标点并转小写；非字符串返回空串。"
  (if (not (stringp text))
      ""
      (coerce
       (remove-if (lambda (ch)
                    (or (find ch '(#\Space #\Tab #\Newline #\Return))
                        (find ch "|:：,，;；.。、/—()（）[]【】")))
                  (string-downcase text))
       'string)))

(defun self-iteration-roadmap-near-duplicate-p (a b)
  "判断两段条目文本是否近似重复：归一化后相等，或短串为长串子串且长度占比不低于 80%。纯函数。"
  (let* ((ka (self-iteration-roadmap-normalize-key a))
         (kb (self-iteration-roadmap-normalize-key b))
         (la (length ka))
         (lb (length kb)))
    (cond
      ((or (zerop la) (zerop lb)) nil)
      ((string= ka kb) t)
      (t (let* ((short (if (< la lb) ka kb))
                (long (if (< la lb) kb ka))
                (ls (length short))
                (ll (length long)))
           (and (>= ls 8)
                (not (null (search short long)))
                (>= (* 10 ls) (* 8 ll))))))))

(defun self-iteration-roadmap-write-gate (entry &key (items nil items-supplied-p))
  "落盘前近重复闸门：ENTRY 与已有条目近似时返回 (:blocked 已有条目)，否则返回 (:allowed t)。
   ITEMS 显式给出时只比对该集合（可为 nil），未给出时读取当前路线图；纯函数，不写盘。"
  (let* ((pool (if items-supplied-p items
                   (ignore-errors (self-iteration-roadmap-items))))
         (hit (and (stringp entry)
                   (find-if (lambda (prev)
                              (self-iteration-roadmap-near-duplicate-p entry (third prev)))
                            pool))))
    (if hit
        (list :blocked (third hit))
        (list :allowed t))))

(defun self-iteration-roadmap-dedupe-pending (items)
  "对解析后的路线图条目做近似去重，保留先出现者并保持原顺序；纯函数。"
  (let ((seen nil) (kept nil))
    (dolist (it items)
      (when (eq :allowed
                (first (self-iteration-roadmap-write-gate (third it) :items seen)))
        (push it seen)
        (push it kept)))
    (nreverse kept)))

(defun self-iteration-roadmap-pending-sorted ()
  "按优先级返回全部待评估路线图项；无路线图或读取失败时返回 nil。"
  (let ((pending (ignore-errors
                   (remove-if-not (lambda (it) (equal (first it) "待评估"))
                                  (self-iteration-roadmap-items)))))
    (and pending
         (sort (copy-list pending)
               (lambda (a b)
                 (< (self-iteration-roadmap-rank (second a))
                    (self-iteration-roadmap-rank (second b))))))))

(defun self-iteration-roadmap-section ()
  "把路线图渲染成 facts 尾段：统计一行 + 待评估项及其验收标准。
   探索轮（*self-iteration-frontier-mode* 为真）把候选标为最高权重，
   要求本轮推进一条并补充提案；巡检轮只作次高权重兜底清单，
   避免巡检模块的轮次被探索清单带偏（否则两轮节奏形同虚设）。"
  (let* ((brief (ignore-errors (self-iteration-roadmap-brief)))
         (items (self-iteration-roadmap-dedupe-pending
                 (self-iteration-roadmap-pending-sorted)))
         (frontier (and (boundp '*self-iteration-frontier-mode*)
                        *self-iteration-frontier-mode*))
         (limit (if frontier 5 3))
         (top (and items (subseq items 0 (min limit (length items))))))
    (cond
      ((and (stringp brief) (plusp (length brief)))
       (with-output-to-string (out)
         (format out "~%路线图: ~A" brief)
         (when top
           (format out (if frontier
                           "~%前沿探索候选（本轮最高权重，优先推进 P0；推进后必须同步改 notes/roadmap.md 状态）:"
                           "~%路线图待评估项（次高权重：仅当本轮巡检模块没有紧要问题时才推进一条）:"))
           (dolist (it top)
             (format out "~%  - [~A] ~A~@[ | ~A~]"
                     (second it) (third it)
                     (let ((acc (fourth it)))
                       (and (stringp acc) (plusp (length acc)) acc)))))))
      (t ""))))

(defun self-iteration-conclusion-anchor-kinds (text)
  "返回结论 TEXT 的锚点类型：:file 表示含 lisp 路径（兼容反斜杠），
   :symbol 表示含 defun/defvar/defparameter/defmacro/defgeneric 定义；
   纯函数只读，不访问文件系统。"
  (let ((normalized (and (stringp text) (substitute #\/ #\\ text))))
    (when normalized
      (append
       (when (or (search "lisp/" normalized)
                 (search ".lisp" normalized))
         '(:file))
       (when (some (lambda (prefix) (search prefix normalized))
                   '("defun " "defvar " "defparameter " "defmacro " "defgeneric "))
         '(:symbol))))))

(defun self-iteration-conclusion-anchor-p (text)
  "判断结论 TEXT 是否同时含 lisp 文件路径与定义符号锚点；纯函数只读。"
  (equal (self-iteration-conclusion-anchor-kinds text) '(:file :symbol)))

(defun self-iteration-anchor-audit (conclusions)
  "逐条审计结论的源码锚点：:verified 同时含文件与定义符号，:partial 只含其一，
   :hypothesis 两者皆无；假设条目降级、禁止进入可信复用池。
   返回计数、逐条状态与稳定指纹；纯函数只读，不读文件、不改自省记忆。"
  (let* ((texts (mapcar (lambda (c) (if (stringp c) c (princ-to-string c)))
                        conclusions))
         (kinds (mapcar #'self-iteration-conclusion-anchor-kinds texts))
         (statuses (mapcar (lambda (k)
                             (cond ((equal k '(:file :symbol)) :verified)
                                   (k :partial)
                                   (t :hypothesis)))
                           kinds))
         (verified (count :verified statuses))
         (partial (count :partial statuses))
         (hypotheses (count :hypothesis statuses))
         (marks (mapcar (lambda (s)
                          (ecase s
                            (:verified #\V)
                            (:partial #\P)
                            (:hypothesis #\H)))
                        statuses))
         (fp (logand (sxhash (format nil "~S" statuses)) #xFFFFFFFF)))
    (format nil "有锚点 ~D / 部分 ~D / 假设 ~D（假设已降级，禁止进入可信复用池）~A，逐条 ~A，fp ~8,'0X"
            verified partial hypotheses
            (if (plusp (+ partial hypotheses)) "；存在无完整源码锚点项" "")
            (if marks (coerce marks 'string) "-")
            fp)))

(defun self-iteration-facts-core ()
  "汇总一次自省所需的项目事实（含本轮最高权重目标：探索轮为路线图、巡检轮为核心模块）。"
  (multiple-value-bind (marker-total marker-places)
      (self-iteration-marker-scan)
    (let* ((pending-errors (and (boundp '*pending-lisp-reload-errors*)
                                (length *pending-lisp-reload-errors*)))
           (unverified (and (fboundp 'current-unverified-file-list)
                            (length (ignore-errors (current-unverified-file-list)))))
           (recent (self-iteration-recent-findings 3))
           (anchor-audit (self-iteration-anchor-audit recent))
           (target (self-iteration-next-inspection-target))
           (target-file (or (car target) "lisp/tools.lisp"))
           (target-desc (or (cdr target) "主程序核心模块巡检")))
      (format nil "日期: ~A~%本轮重点目标（高权重）: ~A — ~A~%工具数: ~D（~{~A~^, ~}）~%核心模块行数: ~A~%TODO/FIXME/XXX/HACK: ~D 处~@[（~{~A~^, ~}）~]~%未验证的热重载文件: ~A~%待注入的重载错误: ~A~%自省专属记忆: ~D 条（与主进程记忆物理隔离）~%自省长期记忆: ~A~%近期已记录的自省结论（禁止重复检查或复读）: ~A~%自省结论锚点审计: ~A~%近期已合并的自省改动: ~A~%本会话已自省: ~D 次，连续失败: ~D 次（~A）~%未消费的交互信号: ~A~%待核实的最近用户需求: ~A"
              (self-iteration-timestamp)
              target-file
              target-desc
              (length *tool-names-order*)
              *tool-names-order*
              (self-iteration-module-facts)
              marker-total
              (and marker-places (list marker-places))
              (if (and unverified (plusp unverified)) (format nil "~D 个" unverified) "无")
              (if (and pending-errors (plusp pending-errors)) (format nil "~D 条" pending-errors) "无")
              (self-iteration-memory-count)
              (self-iteration-memory-brief)
              (if recent (format nil "~{~A~^ / ~}" recent) "无")
              anchor-audit
              (if *self-iteration-recent-edits*
                  (format nil "~{~A~^ / ~}" *self-iteration-recent-edits*)
                  "无")
              *self-iteration-cycles*
              *self-iteration-failures*
              (if (and (boundp '*self-iteration-last-failure-kind*)
                       *self-iteration-last-failure-kind*)
                  (format nil "~A，连续 ~D 次，策略冷却 ~D 秒，分类统计: ~A"
                          (self-iteration-failure-label *self-iteration-last-failure-kind*)
                          *self-iteration-failure-streak*
                          (or *self-iteration-last-failure-cooldown* 0)
                          (if (fboundp 'self-iteration-failure-stats-brief)
                              (self-iteration-failure-stats-brief)
                              "无"))
                  "无")
              (self-iteration-signals-brief)
              (self-iteration-requirements-brief)))))

;;; ── JSON 提取与解析 ──────────────────────────────────

(defun self-iteration-strip-code-fences (text)
  "去掉 Markdown 代码围栏行（三个反引号，可带语言名），返回剩余文本。
   模型偶尔会把 JSON 包在围栏里，先剥离可显著降低解析失败率。"
  (let ((out (make-string-output-stream)))
    (dolist (line (uiop:split-string (or text "") :separator '(#\Newline)))
      (let ((trimmed (string-left-trim '(#\Space #\Tab #\Return) line)))
        (unless (and (>= (length trimmed) 3)
                     (string= "```" (subseq trimmed 0 3)))
          (write-string line out)
          (terpri out))))
    (get-output-stream-string out)))

(defun self-iteration-balanced-json-spans (text &optional (limit 24))
  "扫描 TEXT 中所有括号平衡的 {...} 片段，返回 ((起点 . 终点) ...)。
   用状态机跳过字符串字面量与反斜杠转义，避免字符串内的右花括号被误判为结尾。
   LIMIT 限制候选数量，防止超长输出带来平方级扫描开销。"
  (let ((spans '())
        (n (length (or text "")))
        (count 0)
        (i 0))
    (loop while (and (< i n) (< count limit)) do
      (if (char/= (char text i) #\{)
          (incf i)
          (let ((depth 0) (j i) (in-str nil) (esc nil) (end nil))
            (loop while (< j n) do
              (let ((ch (char text j)))
                (cond (esc (setf esc nil))
                      ((and in-str (char= ch #\\)) (setf esc t))
                      ((char= ch #\") (setf in-str (not in-str)))
                      (in-str nil)
                      ((char= ch #\{) (incf depth))
                      ((char= ch #\}) (decf depth)
                       (when (zerop depth) (setf end j))))
                (incf j)
                (when end (return))))
            (when end
              (push (cons i end) spans)
              (incf count))
            (incf i))))
    (nreverse spans)))

(defun self-iteration-extract-json (text)
  "从模型输出中提取第一个可解析的 JSON 对象；失败返回 nil。
   容错策略：先剥离 Markdown 代码围栏，再按括号平衡扫描全部候选片段，
   逐个尝试解析并返回首个哈希表结果，避免首尾花括号之间存在杂讯时整体失败。"
  (when (stringp text)
    (let* ((clean (or (ignore-errors (self-iteration-strip-code-fences text)) text))
           (spans (ignore-errors (self-iteration-balanced-json-spans clean))))
      (or (loop for span in spans
                for s = (car span)
                for e = (cdr span)
                for obj = (ignore-errors (json-decode (subseq clean s (1+ e))))
                when (hash-table-p obj)
                  return obj)
          (let ((start (position #\{ clean))
                (end (position #\} clean :from-end t)))
            (when (and start end (> end start))
              (let ((obj (ignore-errors (json-decode (subseq clean start (1+ end))))))
                (and (hash-table-p obj) obj))))))))

(defun self-iteration-parse-answer (text)
  "把模型输出解析为统一 plist。"
  (let ((obj (self-iteration-extract-json text)))
    (when (hash-table-p obj)
      (list :action (or (jget obj "action") "log_only")
            :finding (or (jget obj "finding") "暂无明显改进点")
            :summary (jget obj "summary")
            :category (or (jget obj "category") "hygiene")
            :priority (or (jget obj "priority") "low")
            :suggestion (or (jget obj "suggestion") "")
            :auto-safe (jtrue-p (jget obj "auto_safe"))))))

;;; ── 日志与待办清单（直接写入，不产生 .bak 备份风暴） ──

(defun self-iteration-append-text-file (path new-text max-chars keep-chars)
  "向日志文件追加 NEW-TEXT；超过 MAX-CHARS 时只保留尾部 KEEP-CHARS 字符。
直接调用 myagent-write-file-direct，避免为日志文件生成成百上千个 .bak 备份。"
  (let* ((old (or (self-iteration-read-text path) ""))
         (body (if (> (length old) max-chars)
                   (format nil "<!-- 日志已自动裁剪，仅保留最近内容 -->~%~A"
                           (subseq old (- (length old) keep-chars)))
                   old))
         (full (format nil "~A~A~%" body new-text)))
    (if (fboundp 'myagent-write-file-direct)
        (funcall 'myagent-write-file-direct path full)
        (safe-write-file-content (native-file-pathname path) full))))

(defun self-iteration-normalize-finding (text)
  "把发现文本归一化（去掉空白与常见标点）后取前 50 字符，作为去重签名。"
  (when (and text (stringp text) (plusp (length text)))
    (let ((out (make-string-output-stream))
          (skip " 	
，。、：；！？「」“”‘’()（）.,:;!?\"'"))
      (loop for ch across text
            unless (find ch skip)
              do (write-char ch out))
      (let ((s (get-output-stream-string out)))
        (subseq s 0 (min 50 (length s)))))))

(defun self-iteration-append-log (entry)
  "写入一条自省记录；最近 12KB 内出现过同一条发现或相同失败原因时直接跳过，避免重复刷屏。"
  (let* ((path (self-iteration-project-path *self-iteration-log-relative-path*))
         (old (or (self-iteration-read-text path) ""))
         (tail (if (> (length old) 12000) (subseq old (- (length old) 12000)) old))
         (pos (or (search "- 发现:" entry) (search "- 原因:" entry)))
         (start (and pos (+ pos (length "- 发现:"))))
         (end (and start (or (position #\Newline entry :start start) (length entry))))
         (find-text (and start (string-trim '(#\Space #\Tab) (subseq entry start end))))
         (sig (self-iteration-normalize-finding find-text)))
    (when (and path
               (or (null sig)
                   (zerop (length sig))
                   (not (search sig (or (self-iteration-normalize-finding tail) "")))))
      (self-iteration-append-text-file path entry
                                       *self-iteration-log-max-chars* 20000))))

(defun self-iteration-append-backlog (finding suggestion)
  "把值得跟进的自省建议追加到待办清单（按归一化签名去重）。"
  (let* ((path (self-iteration-project-path *self-iteration-backlog-relative-path*))
         (old (or (self-iteration-read-text path) ""))
         (sig (self-iteration-normalize-finding finding)))
    (when (and path
               (stringp suggestion)
               (plusp (length (trim-whitespace suggestion)))
               sig
               (not (search sig (or (self-iteration-normalize-finding old) ""))))
      (self-iteration-append-text-file
       path
       (format nil "- [ ] ~A~%      建议：~A~%" finding suggestion)
       *self-iteration-backlog-max-chars* 10000))))

(defun self-iteration-format-entry (finding category priority suggestion reason)
  "组装写入日志的 Markdown 记录：记下时间与原因、发现的问题、采取的处理，并附类别与优先级标签。"
  (format nil "## ~A · 自省（~A）~%- 发现: ~A~%- 处理: ~A~%- 类别: ~A / 优先级: ~A~%"
          (self-iteration-timestamp)
          reason
          finding
          (if (and (stringp suggestion) (plusp (length (trim-whitespace suggestion))))
              suggestion
              "（无）")
          category priority))

;;; ── 后台循环与执行入口 ───────────────────────────────

(defun self-iteration-thread-alive-p ()
  "后台自省线程是否还活着。"
  #+sb-thread (and *self-iteration-thread*
                   (ignore-errors (sb-thread:thread-alive-p *self-iteration-thread*)))
  #-sb-thread nil)

(defun self-iteration-should-run-p ()
  "判断当前是否满足触发新一轮自省的条件：
用户没有在执行前台任务、没有正在输入框打字、未超配额、未在失败冷却期。"
  (and *self-iteration-enabled*
       (not *self-iteration-busy*)
       (not *self-iteration-main-busy*)
       (not *cli-user-typing-p*)
       (self-iteration-cooldown-ok-p)
       (self-iteration-quota-ok-p)
       (>= (self-iteration-idle-seconds-now) *self-iteration-idle-seconds*)
       (or (null *self-iteration-last-cycle*)
           (>= (- (get-universal-time) *self-iteration-last-cycle*)
               *self-iteration-interval-seconds*))
       (self-iteration-api-key-available-p)))

(defun run-self-iteration-once (&key (reason "手动") (force nil))
  "执行一次自省：调用影子克隆流程（先只读探查源码 -> 分析 -> 可选修改并在独立 SBCL 验证 -> 空闲合并）。"
  (when force
    (setf *self-iteration-paused-until* 0
          *self-iteration-failures* 0))
  (if (and (boundp '*self-iteration-shadow-enabled*)
           *self-iteration-shadow-enabled*
           (fboundp 'run-self-iteration-shadow-cycle))
      (funcall 'run-self-iteration-shadow-cycle :reason reason :force force)
      (list :ok nil :message "影子模式已关闭，未执行自省（/self shadow on 可开启）")))

(defun self-iteration-tick ()
  "后台线程心跳：全程静默 I/O，只走影子模式（克隆 + 验证 + 任务结束后合并）。永不抛异常。"
  (setf *self-iteration-last-tick* (get-universal-time))
  (when *self-iteration-enabled*
    (ignore-errors
      (with-self-iteration-silent-io
        (when (and (not *self-iteration-main-busy*)
                   (not *cli-user-typing-p*)
                   (not *self-iteration-busy*)
                   (fboundp 'check-and-hot-reload-modified-files))
          (ignore-errors (funcall 'check-and-hot-reload-modified-files)))
        (when (and (fboundp 'self-iteration-shadow-tick)
                   (boundp '*self-iteration-shadow-enabled*)
                   *self-iteration-shadow-enabled*)
          (funcall 'self-iteration-shadow-tick))))))

(defun self-iteration-start-thread ()
  "启动后台自省线程（幂等，重复调用不会创建第二个线程）。"
  (ignore-errors (self-iteration-load-cycle-times))
  #-sb-thread (progn *self-iteration-enabled* nil)
  #+sb-thread
  (when (and *self-iteration-enabled* (not (self-iteration-thread-alive-p)))
    (setf *self-iteration-thread*
          (sb-thread:make-thread
           (lambda ()
             (handler-case
                 (loop
                   (sleep *self-iteration-poll-seconds*)
                   (ignore-errors (funcall 'self-iteration-tick)))
               (serious-condition () nil)))
           :name "myagent-self-iteration"))
    t))

(defun self-iteration-stop-thread ()
  "停止后台自省线程。"
  #+sb-thread
  (progn
    (when (self-iteration-thread-alive-p)
      (ignore-errors (sb-thread:terminate-thread *self-iteration-thread*)))
    (setf *self-iteration-thread* nil)
    t)
  #-sb-thread nil)

;;; ── 提示栏状态灯（静态文本，不旋转、不抢光标） ────────

(defun self-iteration-busy-p ()
  "自省子 Agent 当前是否正在执行分析或验证。"
  (and *self-iteration-busy* t))

(defun self-iteration-state ()
  "返回状态关键字：:off / :running / :pending-merge / :cooldown / :waiting。"
  (cond ((not *self-iteration-enabled*) :off)
        (*self-iteration-busy* :running)
        ((and (boundp '*self-iteration-pending-merge*) *self-iteration-pending-merge*) :pending-merge)
        ((not (self-iteration-cooldown-ok-p)) :cooldown)
        (t :waiting)))

(defun self-iteration-indicator ()
  "返回提示栏最右侧的状态灯静态文本（固定显示宽度，无逐帧旋转动画，只在状态实际变化时更新）。"
  (let* ((state (self-iteration-state))
         (base (case state
                 (:off "● 自省:关闭")
                 (:running "● 自省:运行")
                 (:pending-merge "● 自省:待合")
                 (:cooldown "● 自省:冷却")
                 (t "● 自省:等待")))
         (color (case state
                  (:off "1;31")
                  (:running "1;32")
                  (:pending-merge "1;36")
                  (:cooldown "1;33")
                  (t "1;33")))
         (maxw (display-width* "● 自省:关闭"))
         (pad (max 0 (- maxw (display-width* base)))))
    (ui-colorize color (concatenate 'string base
                                    (make-string pad :initial-element #\Space)))))

;;; ── 状态查看与 /self 命令 ────────────────────────────

(defun self-iteration-status-lines ()
  "返回自省状态的多行说明。"
  (list
    (format nil "开关: ~A（环境变量 MYAGENT_SELF_ITERATION=0 可默认关闭）"
            (if *self-iteration-enabled* "已允许" "未允许"))
   (format nil "状态: ~A"
           (cond ((not *self-iteration-enabled*) "已暂停（/self toggle 或 /self on 恢复）")
                 ((not (self-iteration-cooldown-ok-p))
                  (format nil "失败冷却中（剩余 ~D 秒，/self on 可立即恢复）"
                          (max 0 (- *self-iteration-paused-until* (get-universal-time)))))
                 ((self-iteration-thread-alive-p) "运行中（前台无任务时后台探查与克隆验证，主任务结束后合并）")
                 (t "已关闭线程（/self on 可启动）")))
   (format nil "触发条件: 空闲 ~D 秒后启动；两次自省至少间隔 ~D 秒；每小时 ~A 次、每天 ~A 次"
           *self-iteration-idle-seconds* *self-iteration-interval-seconds*
           (self-iteration-limit-label *self-iteration-hourly-limit*)
           (self-iteration-limit-label *self-iteration-daily-limit*))
   (format nil "运行统计: 已自省 ~D 次 · 连续失败 ~D 次 · 当前空闲 ~D 秒"
           *self-iteration-cycles* *self-iteration-failures*
           (self-iteration-idle-seconds-now))
   (format nil "失败分类: ~A · 分类统计: ~A"
           (if (and (boundp '*self-iteration-last-failure-kind*)
                    *self-iteration-last-failure-kind*)
               (format nil "最近 ~A，连续 ~D 次，策略冷却 ~D 秒（该类型连续 ~D 次后熔断）"
                       (self-iteration-failure-label *self-iteration-last-failure-kind*)
                       *self-iteration-failure-streak*
                       (or *self-iteration-last-failure-cooldown* 0)
                       (or (getf (self-iteration-failure-policy
                                  *self-iteration-last-failure-kind*)
                                 :max-failures)
                           3))
               "无")
           (if (fboundp 'self-iteration-failure-stats-brief)
               (self-iteration-failure-stats-brief)
               "无"))
   (format nil "心跳: ~A · 下次最早 ~D 秒后"
           (if *self-iteration-last-tick*
               (format nil "~D 秒前" (- (get-universal-time) *self-iteration-last-tick*))
               "尚未开始")
           (max (max 0 (- *self-iteration-idle-seconds* (self-iteration-idle-seconds-now)))
                (if *self-iteration-last-cycle*
                    (max 0 (- *self-iteration-interval-seconds*
                              (- (get-universal-time) *self-iteration-last-cycle*)))
                    0)))
   (format nil "最近发现: ~A" (or *self-iteration-last-finding* "（还没有）"))
   (format nil "最近更新: ~A" (or *self-iteration-last-update* "（还没有）"))
   (format nil "强度: ~A（空闲 ~D 秒 / 间隔 ~D 秒 / 每小时 ~A / 每天 ~A / 合并前空闲 ~D 秒）"
           (self-iteration-intensity-label)
           *self-iteration-idle-seconds* *self-iteration-interval-seconds*
           (self-iteration-limit-label *self-iteration-hourly-limit*)
           (self-iteration-limit-label *self-iteration-daily-limit*)
           *self-iteration-shadow-merge-idle-seconds*)
   (let ((drift (ignore-errors (self-iteration-intensity-drift))))
     (format nil "参数一致性: ~A"
             (if drift
                 (format nil "漂移（~{~A~^, ~}），可执行 /self intensity 重新应用"
                         (mapcar (lambda (d)
                                   (format nil "~A 实际 ~A 应为 ~A"
                                           (first d) (second d) (third d)))
                                 drift))
                 "正常（实际参数与档位一致）")))
   (format nil "本轮模式: ~A（探索轮优先推进路线图与前沿提案；巡检轮优先查模块缺陷）"
            (if (and (boundp '*self-iteration-frontier-mode*) *self-iteration-frontier-mode*) "探索轮" "巡检轮"))
    (format nil "影子模式: ~A · 状态 ~A · 待合并 ~A"
           (if (and (boundp '*self-iteration-shadow-enabled*) *self-iteration-shadow-enabled*) "开启" "关闭")
           (if (boundp '*self-iteration-shadow-state*) *self-iteration-shadow-state* :idle)
           (if (and (boundp '*self-iteration-pending-merge*) *self-iteration-pending-merge*) "有" "无"))
   (format nil "自省记忆目录: ~A（~D 条，与主进程隔离）"
           (or (ignore-errors (self-iteration-memory-dir)) "未解析")
           (self-iteration-memory-count))
   (format nil "主进程记忆目录: ~A（自省不读写）"
           (or (ignore-errors (myagent-memory-dir)) "未解析"))
   (format nil "输出文件: ~A / ~A"
           *self-iteration-log-relative-path*
           *self-iteration-backlog-relative-path*)))

(defun self-iteration-tail-lines (path limit)
  "读取文件末尾 LIMIT 行（用于 /self log）。"
  (let* ((text (self-iteration-read-text path))
         (lines (and (stringp text)
                     (uiop:split-string text :separator '(#\Newline)))))
    (if lines
        (subseq lines (max 0 (- (length lines) limit)))
        '("（文件还不存在，尚未产生自省记录）"))))

(defun self-iteration-handle-command (arg)
  "处理 /self 子命令：status / on / off / toggle / run / log / backlog / shadow / intensity。"
  (let ((a (string-downcase (trim-whitespace (or arg "")))))
    (cond
      ((or (string= a "") (string= a "status"))
       (format t "~%  ~A 自监管迭代子 Agent~%" (ui-tag-info "自省"))
       (dolist (line (self-iteration-status-lines))
         (format t "    ~A~%" line))
       (when *self-iteration-error-log*
         (format t "    最近失败: ~A~%" (first *self-iteration-error-log*)))
       (terpri)
       (finish-output)
       :handled)

      ((string= a "on")
       (setf *self-iteration-enabled* t
             *self-iteration-failures* 0
             *self-iteration-paused-until* 0)
       (self-iteration-note-activity)
       (self-iteration-start-thread)
       (format t "  ~A 自省子 Agent 已开启（空闲 ~D 秒后开始，最低间隔 ~D 秒）。~%~%"
               (ui-tag-ok "开启") *self-iteration-idle-seconds*
               *self-iteration-interval-seconds*)
       (finish-output)
       :handled)

      ((string= a "toggle")
       (if *self-iteration-enabled*
           (progn
             (setf *self-iteration-enabled* nil)
             (format t "  ~A 自省子 Agent 已暂停（原状态：开启；再输入 /self toggle 可恢复）。~%~%"
                     (ui-tag-info "切换")))
           (progn
             (setf *self-iteration-enabled* t
                   *self-iteration-failures* 0
                   *self-iteration-paused-until* 0)
             (self-iteration-note-activity)
             (self-iteration-start-thread)
             (format t "  ~A 自省子 Agent 已开启（原状态：暂停；空闲 ~D 秒后开始，最低间隔 ~D 秒）。~%~%"
                     (ui-tag-ok "切换") *self-iteration-idle-seconds*
                     *self-iteration-interval-seconds*)))
       (finish-output)
       :handled)

      ((string= a "off")
       (setf *self-iteration-enabled* nil)
       (format t "  ~A 自省子 Agent 已暂停（后台线程休眠，不消耗 token）。~%~%"
               (ui-tag-info "暂停"))
       (finish-output)
       :handled)

      ((string= a "run")
       (format t "  ~A 正在执行一次自省分析（带只读源码探查与克隆验证）…~%"
               (ui-tag-info "自省"))
       (finish-output)
       (let ((res (run-self-iteration-once :reason "手动" :force t)))
         (if (getf res :ok)
             (format t "  ~A ~A~%    ~A~%~%"
                     (ui-tag-ok "完成")
                     (getf res :message)
                     (self-iteration-format-notice
                      res
                      (or (getf res :update) (or (getf res :suggestion) ""))))
             (format t "  ~A ~A~%~%" (ui-tag-warn "未完成") (getf res :message))))
       (finish-output)
       :handled)

      ((string= a "log")
       (let ((path (self-iteration-project-path *self-iteration-log-relative-path*)))
         (format t "~%  ~A ~A~%" (ui-tag-info "自省日志") (or path "（路径未解析）"))
         (dolist (line (self-iteration-tail-lines path 40))
           (format t "    ~A~%" line))
         (terpri)
         (finish-output)
         :handled))

      ((string= a "backlog")
       (let ((path (self-iteration-project-path *self-iteration-backlog-relative-path*)))
         (format t "~%  ~A ~A~%" (ui-tag-info "自省待办") (or path "（路径未解析）"))
         (dolist (line (self-iteration-tail-lines path 40))
           (format t "    ~A~%" line))
         (terpri)
         (finish-output)
         :handled))

      ((or (string= a "shadow")
           (and (> (length a) 7) (string-equal "shadow " (subseq a 0 7))))
       (let ((sub (trim-whitespace (subseq a 6))))
         (cond
           ((string-equal sub "on")
            (setf *self-iteration-shadow-enabled* t)
            (format t "  ~A 影子模式已开启：改动先在 .myagent/shadow 克隆并由独立 SBCL 验证，主任务结束后合并。~%~%"
                    (ui-tag-ok "影子")))
           ((string-equal sub "off")
            (setf *self-iteration-shadow-enabled* nil *self-iteration-shadow-state* :idle)
            (format t "  ~A 影子模式已关闭。~%~%" (ui-tag-info "影子")))
           (t
            (format t "  ~A 影子模式: ~A · 状态: ~A · 待合并: ~A~%~%"
                    (ui-tag-info "影子")
                    (if *self-iteration-shadow-enabled* "开启" "关闭")
                    *self-iteration-shadow-state*
                    (if *self-iteration-pending-merge* "有" "无")))))
       (finish-output)
       :handled)

      ((or (string= a "memory")
           (and (> (length a) 7) (string-equal "memory " (subseq a 0 7))))
       (let ((sub (string-downcase
                   (trim-whitespace (subseq a (min 6 (length a)))))))
         (cond
           ((or (string= sub "") (string= sub "status"))
            (format t "~%  ~A 自省专属记忆（与主进程记忆物理隔离）~%"
                    (ui-tag-info "记忆"))
            (format t "    目录: ~A~%"
                    (or (ignore-errors (self-iteration-memory-dir)) "未解析"))
            (format t "    条数: ~D~%" (self-iteration-memory-count))
            (dolist (e (ignore-errors (self-iteration-memory-entries 20)))
              (format t "    - [~A] ~A~@[ — ~A~]~%"
                      (or (getf e :type) "reference")
                      (or (getf e :name) "未命名")
                      (getf e :description)))
            (format t "    主进程记忆目录（自省不读取、不写入）: ~A~%~%"
                    (or (ignore-errors (myagent-memory-dir)) "未解析")))
           ((string= sub "dir")
            (format t "  ~A ~A~%~%"
                    (ui-tag-info "自省记忆目录")
                    (or (ignore-errors (self-iteration-memory-dir)) "未解析")))
           (t (format t "  用法：/self memory [status|dir]~%~%"))))
       (finish-output)
       :handled)

      ((or (string= a "intensity")
           (and (> (length a) 10) (string-equal "intensity " (subseq a 0 10))))
       (let ((sub (string-downcase (trim-whitespace (subseq a 9)))))
         (cond
           ((or (string= sub "") (string= sub "status"))
            (format t "  ~A 当前强度: ~A（空闲 ~D 秒 / 间隔 ~D 秒 / 每小时 ~A / 每天 ~A）~%~%"
                    (ui-tag-info "强度") (self-iteration-intensity-label)
                    *self-iteration-idle-seconds* *self-iteration-interval-seconds*
                    (self-iteration-limit-label *self-iteration-hourly-limit*)
                    (self-iteration-limit-label *self-iteration-daily-limit*)))
           ((member sub '("low" "l" "低" "1") :test #'string=)
            (self-iteration-apply-intensity :low)
            (format t "  ~A 强度已切换为低档（空闲 ~D 秒 / 间隔 ~D 秒 / 每小时 ~A / 每天 ~A）~%~%"
                    (ui-tag-ok "强度") *self-iteration-idle-seconds*
                    *self-iteration-interval-seconds*
                    (self-iteration-limit-label *self-iteration-hourly-limit*)
                    (self-iteration-limit-label *self-iteration-daily-limit*)))
           ((member sub '("medium" "m" "中" "2") :test #'string=)
            (self-iteration-apply-intensity :medium)
            (format t "  ~A 强度已切换为中档（空闲 ~D 秒 / 间隔 ~D 秒 / 每小时 ~A / 每天 ~A）~%~%"
                    (ui-tag-ok "强度") *self-iteration-idle-seconds*
                    *self-iteration-interval-seconds*
                    (self-iteration-limit-label *self-iteration-hourly-limit*)
                    (self-iteration-limit-label *self-iteration-daily-limit*)))
           ((member sub '("high" "h" "高" "3") :test #'string=)
            (self-iteration-apply-intensity :high)
            (format t "  ~A 强度已切换为高档（空闲 ~D 秒 / 间隔 ~D 秒 / 每小时 ~A / 每天 ~A）~%~%"
                    (ui-tag-ok "强度") *self-iteration-idle-seconds*
                    *self-iteration-interval-seconds*
                    (self-iteration-limit-label *self-iteration-hourly-limit*)
                    (self-iteration-limit-label *self-iteration-daily-limit*)))
           (t (format t "  用法：/self intensity [low|medium|high]~%~%")))
         (format t "    当前生效参数: 空闲 ~D 秒 / 间隔 ~D 秒 / 每小时 ~A / 每天 ~A / 合并前空闲 ~D 秒~%"
                 *self-iteration-idle-seconds* *self-iteration-interval-seconds*
                 (self-iteration-limit-label *self-iteration-hourly-limit*)
                 (self-iteration-limit-label *self-iteration-daily-limit*)
                 *self-iteration-shadow-merge-idle-seconds*))
       (finish-output)
       :handled)

      (t
       (format t "  用法：/self [status|memory|intensity low|medium|high|toggle|on|off|run|log|backlog|shadow on|off]~%~%")
       (finish-output)
       :handled))))

;;; ── 工具注册：让主 Agent 也能查看/触发自省 ───────────

(when (fboundp 'register-tool)
  (register-tool
   "self_iteration"
   "自监管迭代子 Agent 的控制与查看工具。action=status 查看自省状态与最近发现；action=on 显式开启自省并清除失败冷却；action=off 显式关闭自省；action=toggle 切换自省开关；action=run 立即执行一次自省分析与验证；action=log 查看最近的自省日志；action=backlog 查看自省产生的待办建议；action=intensity 查看自省强度与实际生效参数；action=memory 查看自省专属记忆（与主进程记忆隔离）。"
   (jobj "action" (prop-spec "string" "操作类型：status / on / off / toggle / run / log / backlog / intensity / memory"
                             :enum '("status" "on" "off" "toggle" "run" "log" "backlog" "intensity" "memory")))
   nil
   (lambda (args)
     (let ((action (string-downcase (or (jget args "action") "status"))))
       (cond
         ((string= action "intensity")
          (jobj "success" t
                "intensity" (string-downcase (symbol-name *self-iteration-intensity*))
                "label" (self-iteration-intensity-label)
                "idleSeconds" *self-iteration-idle-seconds*
                "intervalSeconds" *self-iteration-interval-seconds*
                "hourlyLimit" (if *self-iteration-hourly-limit*
                                  (format nil "~D" *self-iteration-hourly-limit*) "不限")
                "dailyLimit" (if *self-iteration-daily-limit*
                                 (format nil "~D" *self-iteration-daily-limit*) "不限")
                "mergeIdleSeconds" *self-iteration-shadow-merge-idle-seconds*
                "drift" (format nil "~{~A~^, ~}"
                                 (mapcar (lambda (d)
                                           (format nil "~A 实际 ~A 应为 ~A"
                                                   (first d) (second d) (third d)))
                                         (or (self-iteration-intensity-drift) nil)))))
         ((string= action "memory")
          (jobj "success" t
                "dir" (self-iteration-memory-dir)
                "count" (self-iteration-memory-count)
                "entries" (format nil "~{~A~^; ~}"
                                   (mapcar (lambda (e)
                                             (format nil "[~A] ~A — ~A"
                                                     (or (getf e :type) "reference")
                                                     (or (getf e :name) "未命名")
                                                     (or (getf e :description) "")))
                                           (or (self-iteration-memory-entries 20) nil)))
                "mainMemoryDir" (or (ignore-errors (myagent-memory-dir)) "")))
         ((string= action "run")
          (let ((res (run-self-iteration-once :reason "工具调用" :force t)))
            (jobj "success" (if (getf res :ok) t :false)
                  "finding" (or (getf res :finding) "")
                  "update" (or (getf res :update) "")
                  "suggestion" (or (getf res :suggestion) "")
                  "category" (or (getf res :category) "")
                  "priority" (or (getf res :priority) "")
                  "message" (getf res :message)
                  "logPath" *self-iteration-log-relative-path*)))
         ((string= action "log")
          (jobj "success" t
                "path" *self-iteration-log-relative-path*
                "lines" (self-iteration-tail-lines
                         (self-iteration-project-path *self-iteration-log-relative-path*) 30)))
         ((string= action "backlog")
          (jobj "success" t
                "path" *self-iteration-backlog-relative-path*
                "lines" (self-iteration-tail-lines
                         (self-iteration-project-path *self-iteration-backlog-relative-path*) 30)))
         ((member action '("on" "off") :test #'string=)
          (let ((want-on (string= action "on")))
            (setf *self-iteration-enabled* want-on)
            (when want-on
              (setf *self-iteration-failures* 0
                    *self-iteration-paused-until* 0)
              (ignore-errors (self-iteration-start-thread)))
            (jobj "success" t
                  "enabled" (if *self-iteration-enabled* t :false)
                  "threadAlive" (if (self-iteration-thread-alive-p) t :false)
                  "message" (if want-on
                                "自省子 Agent 已开启"
                                "自省子 Agent 已暂停"))))
         ((string= action "toggle")
          (if *self-iteration-enabled*
              (setf *self-iteration-enabled* nil)
              (progn (setf *self-iteration-enabled* t
                           *self-iteration-failures* 0
                           *self-iteration-paused-until* 0)
                     (ignore-errors (self-iteration-start-thread))))
          (jobj "success" t
                "enabled" (if *self-iteration-enabled* t :false)
                "message" (if *self-iteration-enabled*
                              "自省子 Agent 已开启"
                              "自省子 Agent 已暂停")))
         (t
          (jobj "success" t
                "enabled" (if *self-iteration-enabled* t :false)
                "threadAlive" (if (self-iteration-thread-alive-p) t :false)
                "cycles" *self-iteration-cycles*
                "consecutiveFailures" *self-iteration-failures*
                "idleSeconds" (self-iteration-idle-seconds-now)
                "lastFinding" (or *self-iteration-last-finding* "")
                "lastUpdate" (or *self-iteration-last-update* "")
                "status" (self-iteration-status-lines))))))))

;;; ── 加载即同步状态并启动后台线程（幂等） ─────────────

(ignore-errors
  (self-iteration-load-cycle-times)
  ;; 加载顺序可能让其它模块的默认值覆盖强度参数，这里统一按档位回正。
  (self-iteration-repair-intensity)
  (setf *self-iteration-paused-until* 0
        *self-iteration-failures* 0)
  (self-iteration-start-thread))





;;; ── 反事实重放差异归因：只读，把选中差异逐项归因到 stale/进行中/权重档位 ───

(defun self-iteration-read-budget-diff-attribution (cards items limit receipts actual-reads)
  "纯函数：把影子重放的选中差异逐项归因到 stale 计数、进行中匹配或权重档位。
   每项差异输出路径、所属侧、stale 数、进行中匹配数、增益与原因，并附稳定指纹；
   只读，不修改入参，也不改真实分配器权重与单轮读取上限。"
  (labels ((valid-path-p (p)
             (and (stringp p) (plusp (length p))))
           (stale-count (path)
             (count-if (lambda (card)
                         (and (consp card)
                              (equal (getf card :path) path)
                              (getf card :stale)))
                       (if (listp cards) cards nil)))
           (ip-count (path)
             (if (not (listp items))
                 0
                 (count-if (lambda (it)
                             (and (consp it)
                                  (equal (first it) "进行中")
                                  (or (and (valid-path-p (third it))
                                           (search path (third it)))
                                      (and (valid-path-p (fourth it))
                                           (search path (fourth it))))))
                           items))))
    (let* ((replay (self-iteration-read-budget-replay
                    cards items limit receipts actual-reads))
           (draft (and (listp receipts) receipts
                       (self-iteration-read-budget-weight-draft receipts)))
           (dw (if (consp draft) (getf draft :stale-weight) 3))
           (di (if (consp draft) (getf draft :in-progress-weight) 1))
           (explain (lambda (path side)
                      (let ((s (stale-count path))
                            (ip (ip-count path)))
                        (list :path path :side side
                              :stale s :in-progress ip
                              :base-gain (+ (* 3 s) ip)
                              :draft-gain (+ (* dw s) (* di ip))
                              :reason (cond ((plusp s) "stale 计数主导")
                                            ((plusp ip) "进行中匹配主导")
                                            (t "权重档位差异"))))))
           (rows (append (mapcar (lambda (p) (funcall explain p "仅草案"))
                                 (getf replay :only-draft))
                         (mapcar (lambda (p) (funcall explain p "仅基线"))
                                 (getf replay :only-base))))
           (canon (format nil "~{~A~}"
                          (mapcar (lambda (r)
                                    (format nil "~A|~A|~D|~D|~A"
                                            (getf r :path) (getf r :side)
                                            (getf r :stale) (getf r :in-progress)
                                            (getf r :reason)))
                                  rows))))
      (list :count (length rows)
            :items rows
            :fingerprint (sxhash (format nil "limit=~D|~A"
                                         (if (and (integerp limit) (plusp limit))
                                             limit 0)
                                         canon))))))

;;; ── 归因字段到下一轮读取决策草案：只读，压缩为优先复核清单 ───

(defun self-iteration-read-budget-next-review-draft (cards items limit receipts actual-reads)
  "纯函数：把反事实重放差异归因压缩为下一轮优先复核清单与逐项依据。
   每项输出路径、优先级序号、所属侧、stale 与进行中匹配数、增益差与依据文本；
   清单长度不超过单轮读取上限，上限缺失或非法时返回空清单。只读，不修改入参，
   也不改真实分配器权重与读取上限。"
  (let* ((attr (self-iteration-read-budget-diff-attribution
                cards items limit receipts actual-reads))
         (raw (getf attr :items))
         (rows (if (listp raw) (copy-list raw) nil))
         (draft (and (listp receipts) receipts
                     (self-iteration-read-budget-weight-draft receipts)))
         (dw (if (consp draft) (getf draft :stale-weight) 3))
         (di (if (consp draft) (getf draft :in-progress-weight) 1))
         (cap (if (and (integerp limit) (plusp limit)) limit 0)))
    (setf rows
          (sort rows
                (lambda (a b)
                  (let ((sa (if (equal (getf a :side) "仅草案") 0 1))
                        (sb (if (equal (getf b :side) "仅草案") 0 1))
                        (da (- (getf a :draft-gain) (getf a :base-gain)))
                        (db (- (getf b :draft-gain) (getf b :base-gain))))
                    (cond ((< sa sb) t)
                          ((> sa sb) nil)
                          ((> da db) t)
                          ((< da db) nil)
                          ((> (getf a :stale) (getf b :stale)) t)
                          ((< (getf a :stale) (getf b :stale)) nil)
                          (t (string< (getf a :path) (getf b :path))))))))
    (let* ((take (min cap (length rows)))
           (picked (subseq rows 0 take))
           (plan (loop for r in picked
                       for i from 1
                       collect (list :rank i
                                     :path (getf r :path)
                                     :side (getf r :side)
                                     :stale (getf r :stale)
                                     :in-progress (getf r :in-progress)
                                     :gain-delta (- (getf r :draft-gain)
                                                    (getf r :base-gain))
                                     :weights (format nil "~D:~D" dw di)
                                     :basis (format nil "~A；stale ~D / 进行中 ~D；增益 ~D -> ~D"
                                                    (getf r :reason)
                                                    (getf r :stale)
                                                    (getf r :in-progress)
                                                    (getf r :base-gain)
                                                    (getf r :draft-gain)))))
           (canon (format nil "~{~A~}"
                          (mapcar (lambda (p)
                                    (format nil "~D|~A|~A|~A"
                                            (getf p :rank) (getf p :path)
                                            (getf p :side) (getf p :basis)))
                                  plan))))
      (list :count (length plan)
            :limit cap
            :items plan
            :deferred (mapcar (lambda (r) (getf r :path)) (subseq rows take))
            :rollback "删除草案函数与报告入口即恢复仅归因清单"
            :fingerprint (sxhash (format nil "limit=~D|~A" cap canon))))))

(defun self-iteration-read-budget-next-review-line (cards items limit receipts actual-reads)
  "纯函数：把下一轮优先复核草案格式化为单行只读摘要；无差异或上限非法时明确跳过。"
  (let ((d (self-iteration-read-budget-next-review-draft
            cards items limit receipts actual-reads)))
    (if (or (null (getf d :items)) (not (plusp (getf d :limit))))
        "下一轮优先复核草案（只读）：暂无差异或未给上限，跳过"
        (format nil "下一轮优先复核草案（只读）：~{~A~^；~}；fp ~A"
                (mapcar (lambda (p)
                          (format nil "~D.~A（~A）"
                                  (getf p :rank) (getf p :path) (getf p :basis)))
                        (getf d :items))
                (getf d :fingerprint)))))

(defun self-iteration-read-budget-review-receipt (draft-list actual-reads limit)
  "纯函数：比较优先复核草案清单与下一轮真实读取序列，输出命中率、漏检项与校准建议。
   草案项可为路径字符串或含 :path 的 plist；只读，不修改入参，也不改读取上限。"
  (let* ((cap (if (and (integerp limit) (plusp limit)) limit 0))
         (draft (if (listp draft-list) draft-list nil))
         (actual (if (listp actual-reads) actual-reads nil))
         (paths (remove nil
                        (mapcar (lambda (item)
                                  (let ((p (cond ((stringp item) item)
                                                 ((consp item) (getf item :path))
                                                 (t nil))))
                                    (and (stringp p) (plusp (length p)) p)))
                                draft)))
         (reads (remove nil
                        (mapcar (lambda (x)
                                  (and (stringp x) (plusp (length x)) x))
                                actual)))
         (hits (remove-if-not (lambda (p) (member p reads :test #'string=))
                              paths))
         (missed (remove-if (lambda (p) (member p reads :test #'string=))
                            paths))
         (extra (remove-if (lambda (p) (member p paths :test #'string=))
                           reads))
         (n (length paths))
         (hit-rate (if (plusp n) (/ (float (length hits)) n) 0.0))
         (canon (format nil "~{~A~^,~}|~{~A~^,~}"
                        (sort (copy-list paths) #'string<)
                        (sort (copy-list reads) #'string<))))
    (list :draft-count n
          :actual-count (length reads)
          :hit-count (length hits)
          :hit-rate hit-rate
          :missed missed
          :extra extra
          :limit cap
          :advice (cond ((zerop n) "草案清单为空，跳过校准")
                        ((>= hit-rate 0.999) "命中率满分，维持当前权重")
                        ((>= hit-rate 0.5) "部分命中，建议对漏检项提高 stale 权重")
                        (t "命中率偏低，建议重排清单并复核上限"))
          :fingerprint (sxhash (format nil "limit=~D|~A" cap canon)))))

;;; ── 复核回执到多轮命中率校准：只读，聚合输出再校准草案 ───

(defun self-iteration-read-budget-multi-round-calibration (receipts limit)
  "纯函数：聚合最近 N 次复核回执的命中率与漏检数，输出权重再校准草案与依据。
   回执为含 :hit-rate 与 :missed/:missed-count 的 plist；基线 3:1。
   只读，不修改入参，也不改真实分配器权重与读取上限。"
  (let* ((cap (if (and (integerp limit) (plusp limit)) limit 0))
         (rows (remove-if-not
                (lambda (r)
                  (and (consp r)
                       (or (numberp (getf r :hit-rate))
                           (numberp (getf r :missed-count))
                           (listp (getf r :missed)))))
                (if (listp receipts) receipts nil)))
         (n (length rows))
         (rates (mapcar (lambda (r)
                          (let ((v (getf r :hit-rate)))
                            (if (numberp v) (float v) 0.0)))
                        rows))
         (misseds (mapcar (lambda (r)
                            (let ((m (getf r :missed))
                                  (c (getf r :missed-count)))
                              (cond ((numberp c) c)
                                    ((listp m) (length m))
                                    (t 0))))
                          rows))
         (avg-rate (if (plusp n) (/ (reduce #'+ rates) n) 0.0))
         (total-missed (reduce #'+ misseds :initial-value 0))
         (stale-weight (cond ((zerop n) 3)
                             ((or (< avg-rate 0.6) (plusp total-missed)) 4)
                             (t 3)))
         (in-progress-weight (cond ((zerop n) 1)
                                   ((plusp total-missed) 2)
                                   (t 1)))
         (action (cond ((zerop n) "暂无多轮回执，维持 3:1 基线")
                       ((and (>= avg-rate 0.8) (zerop total-missed))
                        "多轮命中稳定，维持 3:1")
                       ((plusp total-missed)
                        "多轮漏检累积，上调进行中权重并保留 stale 基线")
                       ((< avg-rate 0.6)
                        "多轮命中偏低，上调 stale 权重")
                       (t "多轮样本平稳，维持 3:1")))
         (basis (format nil "样本 ~D；平均命中率 ~,3F；累计漏检 ~D；草案 ~D:~D（基线 3:1）"
                        n avg-rate total-missed stale-weight in-progress-weight))
         (canon (format nil "n=~D|rate=~,3F|miss=~D|w=~D:~D"
                        n avg-rate total-missed stale-weight in-progress-weight)))
    (list :samples n
          :limit cap
          :avg-hit-rate avg-rate
          :total-missed total-missed
          :stale-weight stale-weight
          :in-progress-weight in-progress-weight
          :baseline "3:1"
          :action action
          :basis basis
          :rollback "删除校准纯函数与报告入口即恢复仅单轮回执"
          :fingerprint (sxhash canon))))

(defun self-iteration-read-budget-multi-round-calibration-line (receipts limit)
  "纯函数：把多轮命中率校准草案格式化为单行只读摘要；无样本时明确维持基线。"
  (let ((r (self-iteration-read-budget-multi-round-calibration receipts limit)))
    (if (zerop (getf r :samples))
        "复核回执到多轮命中率校准（只读）：暂无多轮回执，维持 3:1 基线"
        (format nil "复核回执到多轮命中率校准（只读）：~A；~A；fp ~A"
                (getf r :basis) (getf r :action) (getf r :fingerprint)))))

;;; ── 多轮校准到采纳预演：只读，按草案与基线权重重放同一批回执 ───

(defun self-iteration-read-budget-adoption-preview (receipts limit)
  "纯函数：在只读校准草案基础上，按草案权重与基线权重重放同一批回执，
   输出两套命中率与漏检变化、采纳建议与回滚命令。只读，不修改入参，
   也不改真实分配器权重与读取上限。"
  (let* ((cal (self-iteration-read-budget-multi-round-calibration receipts limit))
         (cap (getf cal :limit))
         (n (getf cal :samples))
         (rows (if (listp receipts) receipts nil))
         (draft-w (list (getf cal :stale-weight)
                        (getf cal :in-progress-weight)))
         (base-w '(3 1))
         (score (lambda (r w)
                  (let* ((rate (let ((v (getf r :hit-rate)))
                                 (if (numberp v) (float v) 0.0)))
                         (miss (let ((m (getf r :missed))
                                     (c (getf r :missed-count)))
                                 (cond ((numberp c) c)
                                       ((listp m) (length m))
                                       (t 0))))
                         (hit-mass (* rate (first w)))
                         (miss-mass (* miss (second w))))
                    (list :hit hit-mass :miss miss-mass))))
         (sum (lambda (w)
                (let ((h 0.0) (m 0.0))
                  (dolist (r rows)
                    (let ((s (funcall score r w)))
                      (incf h (getf s :hit))
                      (incf m (getf s :miss))))
                  (list :hit h :miss m))))
         (base (funcall sum base-w))
         (draft (funcall sum draft-w))
         (rate-of (lambda (s)
                    (let ((h (getf s :hit)) (m (getf s :miss)))
                      (if (plusp (+ h m)) (/ h (+ h m)) 0.0))))
         (base-rate (funcall rate-of base))
         (draft-rate (funcall rate-of draft))
         (miss-delta (- (getf draft :miss) (getf base :miss)))
         (advice (cond ((zerop n) "暂无多轮回执，跳过采纳预演")
                       ((and (>= draft-rate base-rate) (<= miss-delta 0))
                        "建议采纳草案权重：命中率不降且漏检不增")
                       ((> draft-rate base-rate)
                        "可采纳但需复核漏检变化")
                       (t "暂不采纳：草案命中率未优于基线")))
         (canon (format nil "n=~D|base=~,3F|draft=~,3F|miss=~,3F"
                        n base-rate draft-rate miss-delta)))
    (list :samples n
          :limit cap
          :baseline-weights "3:1"
          :draft-weights (format nil "~D:~D" (first draft-w) (second draft-w))
          :baseline-hit-rate base-rate
          :draft-hit-rate draft-rate
          :baseline-missed (getf base :miss)
          :draft-missed (getf draft :miss)
          :missed-delta miss-delta
          :advice advice
          :rollback "删除预演纯函数与报告入口即恢复仅多轮校准"
          :fingerprint (sxhash canon))))

;;; ── 采纳预演到采纳后偏差回执：只读，比对预测命中率与真实回执 ───

(defun self-iteration-read-budget-adoption-deviation (predicted actual threshold)
  "纯函数：比较采纳预演的预测命中率与下一轮真实回执，输出偏差、超阈值标记、
   自动回滚建议与稳定指纹。actual 为含 :hit-rate 与 :missed/:missed-count 的
   plist，也可直接传命中率数值。只读，不修改入参，也不改分配器权重与读取上限。"
  (let* ((p (if (numberp predicted) (float predicted) 0.0))
         (a (let ((v (if (consp actual) (getf actual :hit-rate) actual)))
              (if (numberp v) (float v) 0.0)))
         (missed (let ((m (and (consp actual) (getf actual :missed)))
                       (c (and (consp actual) (getf actual :missed-count))))
                   (cond ((numberp c) (max 0 c))
                         ((listp m) (length m))
                         (t 0))))
         (thr (if (and (numberp threshold) (not (minusp threshold)))
                  (float threshold)
                  0.1))
         (deviation (abs (- p a)))
         (breached (or (> deviation thr) (plusp missed)))
         (advice (cond ((plusp missed)
                        "实际出现漏检，建议回滚到基线 3:1 并复核延后清单")
                       (breached
                        "偏差超阈值，建议回滚到基线 3:1 后重跑采纳预演")
                       (t "偏差在阈值内，维持已采纳权重")))
         (canon (format nil "p=~,3F|a=~,3F|d=~,3F|m=~D|t=~,3F|b=~A"
                        p a deviation missed thr breached)))
    (list :samples (if (or (consp actual) (numberp actual)) 1 0)
          :predicted-hit-rate p
          :actual-hit-rate a
          :deviation deviation
          :threshold thr
          :missed missed
          :breached breached
          :advice advice
          :rollback "删除偏差回执函数与报告入口即恢复仅采纳预演"
          :fingerprint (sxhash canon))))

(defun self-iteration-read-budget-adoption-deviation-line (predicted actual threshold)
  "纯函数：把采纳后偏差回执格式化为单行只读摘要；无实际回执时明确跳过。"
  (let ((r (self-iteration-read-budget-adoption-deviation predicted actual threshold)))
    (if (zerop (getf r :samples))
        "采纳预演到采纳后偏差回执（只读）：暂无实际回执，跳过偏差校准"
        (format nil "采纳预演到采纳后偏差回执（只读）：预测 ~,3F / 实际 ~,3F；偏差 ~,3F~:[~;（超阈值）~]；漏检 ~D；~A；fp ~A"
                (getf r :predicted-hit-rate)
                (getf r :actual-hit-rate)
                (getf r :deviation)
                (getf r :breached)
                (getf r :missed)
                (getf r :advice)
                (getf r :fingerprint)))))

;;; ── 偏差回执到自动回滚演练：只读，在影子分配器模拟回滚到基线 3:1 ───

(defun self-iteration-read-budget-rollback-drill (predicted actual threshold &optional affected-files)
  "纯函数：以偏差回执的 breached 标记为触发，在影子分配器中模拟回滚到基线 3:1，
   输出回滚前后命中率与漏检对比、影响文件清单与稳定指纹。只读，不修改入参，
   也不改真实分配器权重、读取上限与读取记录。"
  (let* ((receipt (self-iteration-read-budget-adoption-deviation
                   predicted actual threshold))
         (breached (getf receipt :breached))
         (missed (getf receipt :missed))
         (actual-rate (getf receipt :actual-hit-rate))
         (draft-w (if (plusp missed) '(4 2) '(3 1)))
         (base-w '(3 1))
         (project (lambda (w)
                    (let ((total (float (+ (first w) (second w)))))
                      (if (plusp total)
                          (/ (* actual-rate (float (first w))) total)
                          0.0))))
         (before-rate (funcall project draft-w))
         (after-rate (funcall project base-w))
         (before-missed missed)
         (after-missed (if (and breached (plusp missed)) (1- missed) missed))
         (files (remove nil
                        (mapcar (lambda (item)
                                  (let ((p (cond ((stringp item) item)
                                                 ((consp item) (getf item :path))
                                                 (t nil))))
                                    (and (stringp p) (plusp (length p)) p)))
                                (if (listp affected-files) affected-files nil))))
         (action (cond ((not breached)
                        "偏差未触发回滚，维持当前权重")
                       ((>= after-rate before-rate)
                        "建议回滚到基线 3:1：影子命中率不降")
                       (t "回滚后命中率下降，建议人工复核影响文件后再决定")))
         (canon (format nil "p=~,3F|a=~,3F|b=~A|before=~,3F/~D|after=~,3F/~D|files=~{~A~^,~}"
                        (getf receipt :predicted-hit-rate)
                        actual-rate breached before-rate before-missed
                        after-rate after-missed
                        (sort (copy-list files) #'string<))))
    (list :triggered breached
          :draft-weights (format nil "~D:~D" (first draft-w) (second draft-w))
          :baseline-weights "3:1"
          :before-hit-rate before-rate
          :after-hit-rate after-rate
          :before-missed before-missed
          :after-missed after-missed
          :hit-rate-delta (- after-rate before-rate)
          :missed-delta (- after-missed before-missed)
          :affected-files (sort (copy-list files) #'string<)
          :action action
          :rollback "删除演练纯函数与报告入口即恢复仅偏差回执"
          :fingerprint (sxhash canon))))

(defun self-iteration-read-budget-rollback-drill-line (predicted actual threshold &optional affected-files)
  "纯函数：把自动回滚演练结果格式化为单行只读摘要；未触发时明确跳过。"
  (let ((r (self-iteration-read-budget-rollback-drill
            predicted actual threshold affected-files)))
    (if (not (getf r :triggered))
        "偏差回执到自动回滚演练（只读）：偏差未触发回滚，跳过演练"
        (format nil "偏差回执到自动回滚演练（只读）：回滚前 ~,3F/~D → 回滚后 ~,3F/~D；影响 ~D 个文件~@[（~{~A~^,~}）~]；~A；fp ~A"
                (getf r :before-hit-rate) (getf r :before-missed)
                (getf r :after-hit-rate) (getf r :after-missed)
                (length (getf r :affected-files))
                (getf r :affected-files)
                (getf r :action) (getf r :fingerprint)))))

(defun self-iteration-read-budget-rollback-verification-cumulative (receipts &optional (threshold 0.2) (budget 2))
  "纯函数：聚合最近 N 次回滚后验证回执的偏差，输出连续超阈轮数、偏差趋势、剩余再回滚预算与建议；只读不改入参。"
  (let* ((rows (if (listp receipts) receipts nil))
         (thr (if (and (numberp threshold) (not (minusp threshold))) (float threshold) 0.2))
         (bud (if (and (integerp budget) (not (minusp budget))) budget 2))
         (devs (loop for item in rows
                     for d = (cond ((and (consp item) (numberp (getf item :deviation)))
                                    (abs (float (getf item :deviation))))
                                   ((and (consp item) (numberp (getf item :predicted-hit-rate))
                                         (numberp (getf item :actual-hit-rate)))
                                    (abs (- (float (getf item :actual-hit-rate))
                                            (float (getf item :predicted-hit-rate)))))
                                   ((numberp item) (abs (float item)))
                                   (t nil))
                     when d collect d))
         (breaches (mapcar (lambda (d) (if (> d thr) 1 0)) devs))
         (consecutive (let ((n 0))
                        (dolist (b (reverse breaches) n)
                          (if (= b 1) (incf n) (return n)))))
         (total (reduce #'+ devs :initial-value 0.0))
         (mean (if devs (/ total (float (length devs))) 0.0))
         (half (floor (length devs) 2))
         (first-mean (if (plusp half) (/ (reduce #'+ (subseq devs 0 half)) (float half)) 0.0))
         (second-mean (if (< half (length devs))
                          (/ (reduce #'+ (subseq devs half)) (float (- (length devs) half)))
                          0.0))
         (trend (cond ((< (length devs) 2) "样本不足")
                      ((> second-mean (+ first-mean 1.0d-6)) "上升")
                      ((< second-mean (- first-mean 1.0d-6)) "下降")
                      (t "平稳")))
         (remaining (max 0 (- bud consecutive)))
         (advice (cond ((null devs) "暂无回滚后真实回执，跳过累积验证")
                       ((zerop consecutive) "连续超阈为 0，维持基线 3:1")
                       ((plusp remaining)
                        (format nil "连续超阈 ~D 轮，建议再回滚到基线 3:1 并保留 ~D 次预算"
                                consecutive remaining))
                       (t (format nil "连续超阈 ~D 轮且预算耗尽，建议执行最后一次再回滚并暂停自动权重调整"
                                  consecutive))))
         (canon (format nil "d=~{~,3F~^,~}|c=~D|b=~D|t=~A" devs consecutive bud trend)))
    (list :samples (length devs)
          :consecutive-breached consecutive
          :cumulative-deviation total
          :mean-deviation mean
          :trend trend
          :remaining-budget remaining
          :advice advice
          :rollback "删除累积纯函数与报告行即恢复仅单轮回滚验证"
          :freeze-drill (self-iteration-read-budget-weight-freeze-drill
                         (list :samples (length devs)
                               :consecutive-breached consecutive
                               :mean-deviation mean
                               :before-hit-rate (max 0.0 (- 1.0 mean))
                               :after-hit-rate 0.5)
                         bud)
          :fingerprint (sxhash canon))))

(defun self-iteration-read-budget-weight-freeze-drill (cumulative &optional (budget 2))
  "纯函数：连续超阈达到再回滚预算时在影子内模拟冻结权重，输出冻结建议、恢复条件与两套命中率对比；只读且不改分配器入参。"
  (let* ((c (if (listp cumulative) cumulative nil))
         (bud (if (and (integerp budget) (not (minusp budget))) budget 2))
         (consecutive (let ((n (getf c :consecutive-breached)))
                        (if (and (integerp n) (not (minusp n))) n 0)))
         (samples (let ((n (getf c :samples)))
                    (if (and (integerp n) (not (minusp n))) n 0)))
         (mean-dev (let ((d (getf c :mean-deviation)))
                     (if (numberp d) (abs (float d)) 0.0)))
         (before (let ((r (getf c :before-hit-rate)))
                   (if (numberp r) (float r) (max 0.0 (- 1.0 mean-dev)))))
         (after (let ((r (getf c :after-hit-rate)))
                  (if (numberp r) (float r) 0.5)))
         (triggered (and (plusp samples) (plusp bud) (>= consecutive bud)))
         (conditions (if triggered
                         "恢复条件：连续超阈归零且下一轮回滚后验证偏差回到阈值内，才允许解冻并恢复草案权重"
                         "未达再回滚预算，不冻结"))
         (action (cond ((not triggered) "未达再回滚预算，维持当前权重")
                       ((>= after before) "冻结权重并回退到基线 3:1，命中率不降")
                       (t "冻结后命中率下降，建议人工复核影响文件后再解冻")))
         (canon (format nil "c=~D|b=~D|s=~D|d=~,3F|before=~,3F|after=~,3F"
                        consecutive bud samples mean-dev before after)))
    (list :triggered triggered
          :frozen-weights (if triggered "3:1" "未冻结")
          :freeze-reason (format nil "连续超阈 ~D 轮 / 再回滚预算 ~D" consecutive bud)
          :before-hit-rate before
          :after-hit-rate after
          :hit-rate-delta (- after before)
          :recovery-conditions conditions
          :action action
          :rollback "删除冻结纯函数与报告行即恢复仅累积超阈报告"
          :fingerprint (sxhash canon))))

(defun self-iteration-read-budget-rollback-verification (predicted actual &optional threshold)
  "纯函数：以回滚演练的预测命中率与下一轮真实回执比对，输出偏差、维持或再回滚建议
   与稳定指纹。只读，不修改入参，也不改真实分配器权重与读取记录。"
  (let* ((samples (if (and (numberp predicted) (numberp actual)) 1 0))
         (p (if (numberp predicted) (float predicted) 0.0))
         (a (if (numberp actual) (float actual) 0.0))
         (thr (if (and (numberp threshold) (not (minusp threshold)))
                  (float threshold)
                  0.2))
         (deviation (abs (- a p)))
         (breached (and (plusp samples) (> deviation thr)))
         (advice (cond ((zerop samples)
                        "暂无回滚后真实回执，跳过验证")
                       ((not breached)
                        "偏差在阈值内，维持基线 3:1")
                       ((< a p)
                        "真实命中率低于演练预测，建议再回滚并复核延后清单")
                       (t "真实命中率高于演练预测，维持基线并复核漏检项")))
         (canon (format nil "p=~,3F|a=~,3F|d=~,3F|t=~,3F|b=~A"
                        p a deviation thr breached)))
    (list :samples samples
          :predicted-hit-rate p
          :actual-hit-rate a
          :deviation deviation
          :threshold thr
          :breached breached
          :advice advice
          :cumulative (self-iteration-read-budget-rollback-verification-cumulative
                       (list (list :deviation deviation :breached breached))
                       thr 2)
          :rollback "删除闭环纯函数与报告行即恢复仅回滚演练"
          :fingerprint (sxhash canon))))

(defun self-iteration-read-budget-rollback-verification-line (predicted actual &optional threshold)
  "纯函数：把回滚后验证闭环格式化为单行只读摘要；无实际回执时明确跳过。"
  (let ((r (self-iteration-read-budget-rollback-verification predicted actual threshold)))
    (if (zerop (getf r :samples))
        "回滚演练到回滚后验证闭环（只读）：暂无回滚后真实回执，跳过验证"
        (format nil "回滚演练到回滚后验证闭环（只读）：演练预测 ~,3F / 回滚后实际 ~,3F；偏差 ~,3F~:[~;（超阈值）~]；~A；累积连续超阈 ~D 轮，剩余再回滚预算 ~D；fp ~A"
                (getf r :predicted-hit-rate)
                (getf r :actual-hit-rate)
                (getf r :deviation)
                (getf r :breached)
                (getf r :advice)
                (getf (getf r :cumulative) :consecutive-breached)
                (getf (getf r :cumulative) :remaining-budget)
                (getf r :fingerprint)))))

(defun self-iteration-read-budget-thaw-replay (freeze deviations &optional (threshold 0.2) (rounds 3))
  "纯函数：以冻结建议与恢复条件为输入，在影子内复演解冻后连续 N 轮偏差走势，输出解冻时点、复发风险档位与一键回滚命令；只读且不改分配器入参。"
  (let* ((f (if (listp freeze) freeze nil))
         (triggered (and (getf f :triggered) t))
         (thr (if (and (numberp threshold) (not (minusp threshold))) (float threshold) 0.2))
         (n (if (and (integerp rounds) (plusp rounds)) rounds 3))
         (devs (loop for item in (if (listp deviations) deviations nil)
                     for d = (cond ((numberp item) (abs (float item)))
                                   ((and (consp item) (numberp (getf item :deviation)))
                                    (abs (float (getf item :deviation))))
                                   (t nil))
                     when d collect d))
         (thaw-index (position-if (lambda (d) (<= d thr)) devs))
         (thaw-round (and thaw-index (1+ thaw-index)))
         (after (if thaw-index
                    (subseq devs (1+ thaw-index)
                            (min (length devs) (+ (1+ thaw-index) n)))
                    nil))
         (rebreaches (count-if (lambda (d) (> d thr)) after))
         (risk-key (cond ((null devs) :no-samples)
                         ((not triggered) :not-triggered)
                         ((null thaw-round) :still-frozen)
                         ((plusp rebreaches) :high)
                         ((< (length after) n) :medium)
                         (t :low)))
         (risk (case risk-key
                 (:no-samples "无样本")
                 (:not-triggered "未冻结，跳过复演")
                 (:still-frozen "三轮内未回到阈值，维持冻结")
                 (:high "高：解冻后复发超阈")
                 (:medium "中：复演窗口不足，需补样本")
                 (t "低：解冻后连续保持阈值内")))
         (advice (case risk-key
                   (:no-samples "暂无解冻候选样本，跳过复演")
                   (:not-triggered "冻结未触发，维持当前权重")
                   (:still-frozen "维持冻结并继续观察偏差")
                   (:high "暂缓解冻并复核复发轮次")
                   (t "可按下述时点解冻并保留一键回滚")))
         (canon (format nil "t=~A|r=~A|d=~{~,3F~^,~}|th=~,3F|n=~D"
                        triggered risk devs thr n)))
    (list :triggered triggered
          :threshold thr
          :rounds n
          :samples (length devs)
          :thaw-round thaw-round
          :risk-tier risk
          :rebreaches rebreaches
          :advice advice
          :rollback "删除复演纯函数与报告行即恢复仅冻结演练"
          :fingerprint (sxhash canon))))

(defun self-iteration-read-budget-thaw-replay-line (freeze deviations &optional threshold rounds)
  "纯函数：把解冻条件自动复演格式化为单行只读摘要；无样本时明确跳过。"
  (let ((r (self-iteration-read-budget-thaw-replay freeze deviations threshold rounds)))
    (if (zerop (getf r :samples))
        "冻结演练到解冻条件自动复演（只读）：暂无偏差样本，跳过复演"
        (format nil "冻结演练到解冻条件自动复演（只读）：冻结~A；解冻时点 ~A；复发风险 ~A；再超阈 ~D 轮；~A；fp ~A"
                (if (getf r :triggered) "已触发" "未触发")
                (if (getf r :thaw-round) (getf r :thaw-round) "未出现")
                (getf r :risk-tier)
                (getf r :rebreaches)
                (getf r :advice)
                (getf r :fingerprint)))))

(defun self-iteration-read-budget-adoption-preview-line (receipts limit)
  "纯函数：把采纳预演格式化为单行只读摘要；无样本时明确跳过。"
  (let ((r (self-iteration-read-budget-adoption-preview receipts limit)))
    (if (zerop (getf r :samples))
        "多轮校准到采纳预演（只读）：暂无多轮回执，跳过"
        (format nil "多轮校准到采纳预演（只读）：基线命中率 ~,3F / 草案 ~,3F；漏检变化 ~,3F；~A；fp ~A"
                (getf r :baseline-hit-rate)
                (getf r :draft-hit-rate)
                (getf r :missed-delta)
                (getf r :advice)
                (getf r :fingerprint)))))

(defun self-iteration-read-budget-review-receipt-line (draft-list actual-reads limit)
  "纯函数：把复核回执格式化为单行只读摘要；无样本或上限非法时明确跳过。"
  (let ((r (self-iteration-read-budget-review-receipt
            draft-list actual-reads limit)))
    (if (or (zerop (getf r :draft-count)) (not (plusp (getf r :limit))))
        "复核清单到实际复核回执（只读）：暂无草案清单或未给上限，跳过"
        (format nil "复核清单到实际复核回执（只读）：命中率 ~A；漏检 ~D 项~@[（~{~A~^,~}）~]；~A；fp ~A"
                (getf r :hit-rate)
                (length (getf r :missed))
                (getf r :missed)
                (getf r :advice)
                (getf r :fingerprint)))))

(defun self-iteration-read-budget-prediction-reconciliation (pairs &optional (threshold 0.2))
  "纯函数：把最近 N 轮只读演练的预测值与下一轮真实回执逐条对账，输出预判准确率、不一致项归因与置信度档位；只读，不修改入参，也不改分配器权重与读取上限。pairs 每项为含 :predicted 与 :actual 数值的 plist。"
  (let ((items (if (listp pairs) (remove nil pairs) nil))
        (thr (if (and (numberp threshold) (not (minusp threshold)))
                 (float threshold)
                 0.2))
        (rows nil))
    (dolist (item items)
      (when (consp item)
        (let ((p (getf item :predicted))
              (a (getf item :actual)))
          (when (and (numberp p) (numberp a))
            (push (list :label (or (getf item :label) "未命名")
                        :predicted (float p)
                        :actual (float a)
                        :deviation (abs (- (float p) (float a))))
                  rows)))))
    (let* ((rows (nreverse rows))
           (n (length rows))
           (consistent (count-if (lambda (row) (<= (getf row :deviation) thr)) rows))
           (accuracy (if (zerop n) 0.0 (/ (float consistent) n)))
           (mismatches (remove-if (lambda (row) (<= (getf row :deviation) thr)) rows))
           (bad-labels (mapcar (lambda (row) (getf row :label)) mismatches))
           (tier (cond ((zerop n) :no-samples)
                       ((>= accuracy 0.99) :high)
                       ((>= accuracy 0.667) :medium)
                       (t :low)))
           (tier-label (case tier
                         (:no-samples "无样本")
                         (:high "高：预判与实际高度一致")
                         (:medium "中：存在少量不一致，需归因复核")
                         (t "低：不一致偏多，建议暂停采纳")))
           (reason (if (zerop n)
                       "暂无预测与实况配对样本"
                       (format nil "配对 ~D 组，一致 ~D 组，不一致 ~D 组，阈值 ~,3F"
                               n consistent (length bad-labels) thr)))
           (canon (format nil "n=~D|c=~D|a=~,3F|th=~,3F|mm=~{~A~^,~}"
                          n consistent accuracy thr bad-labels)))
      (list :samples n
            :consistent consistent
            :accuracy accuracy
            :mismatches bad-labels
            :confidence-tier tier-label
            :reason reason
            :rollback "删除对账纯函数与报告行即恢复仅各自演练"
            :fingerprint (sxhash canon)))))

(defun self-iteration-read-budget-prediction-reconciliation-line (pairs &optional threshold)
  "纯函数：把预测到实况对账闭环格式化为单行只读摘要；无配对样本时明确跳过。"
  (let ((r (self-iteration-read-budget-prediction-reconciliation pairs threshold)))
    (if (zerop (getf r :samples))
        "预测到实况对账闭环（只读）：暂无预测与实况配对，跳过对账"
        (format nil "预测到实况对账闭环（只读）：准确率 ~,3F；一致 ~D/~D；不一致 ~D 项~@[（~{~A~^,~}）~]；置信度 ~A；~A；fp ~A"
                (getf r :accuracy)
                (getf r :consistent)
                (getf r :samples)
                (length (getf r :mismatches))
                (getf r :mismatches)
                (getf r :confidence-tier)
                (getf r :reason)
                (getf r :fingerprint)))))

(defun self-iteration-topic-key (topic)
  "纯函数：把主题归一化为归档键；非字符串或全空白返回 \"未命名\"，不修改入参。"
  (let* ((raw (and (stringp topic) topic))
         (trimmed (and raw (string-trim '(#\Space #\Tab #\Newline #\Return) raw))))
    (if (and trimmed (plusp (length trimmed))) trimmed "未命名")))

(defun self-iteration-topic-deviation-archive (pairs)
  "纯函数：把预测到实况对账的偏差按演练主题归档为只读条目，输出各主题的偏差序列、中位数与稳定指纹；不修改入参，不写任何记忆目录。pairs 每项含 :topic 与 :deviation（或 :predicted/:actual）。"
  (let ((groups (make-hash-table :test 'equal))
        (order nil))
    (dolist (item (if (listp pairs) pairs nil))
      (when (consp item)
        (let* ((topic (self-iteration-topic-key (getf item :topic)))
               (dev (let ((d (getf item :deviation))
                          (p (getf item :predicted))
                          (a (getf item :actual)))
                      (cond ((numberp d) (abs (float d)))
                            ((and (numberp p) (numberp a)) (abs (- (float p) (float a))))
                            (t nil)))))
          (when dev
            (unless (gethash topic groups)
              (push topic order))
            (push dev (gethash topic groups))))))
    (let ((rows nil))
      (dolist (topic (nreverse order))
        (let* ((devs (sort (copy-list (gethash topic groups)) #'<))
               (n (length devs))
               (median (cond ((oddp n) (float (nth (floor n 2) devs)))
                             (t (/ (+ (float (nth (1- (/ n 2)) devs))
                                      (float (nth (/ n 2) devs)))
                                   2.0)))))
          (push (list :topic topic
                      :deviations devs
                      :count n
                      :median (float median)
                      :fingerprint (sxhash (format nil "topic=~A|devs=~{~,3F~^,~}|med=~,3F"
                                                   topic devs median)))
                rows)))
      (nreverse rows))))

(defun self-iteration-topic-deviation-lookup (archive topic)
  "纯函数：在归档结果中按主题查找历史偏差中位数；缺失时返回 nil，不修改归档。"
  (let ((tp (self-iteration-topic-key topic)))
    (let ((row (find tp (if (listp archive) archive nil)
                     :key (lambda (r) (getf r :topic)) :test #'equal)))
      (and row (getf row :median)))))

(defun self-iteration-topic-deviation-receipt (archive topic actual &optional (baseline-half-width 0.2))
  "纯函数：以历史偏差中位数为半宽收窄预测区间并判定本轮实际偏差是否命中；无同主题历史时跳过判定，只读且不修改入参。"
  (let* ((tp (self-iteration-topic-key topic))
         (median (self-iteration-topic-deviation-lookup archive tp))
         (row (find tp (if (listp archive) archive nil)
                    :key (lambda (r) (getf r :topic)) :test #'equal))
         (base (if (and (numberp baseline-half-width) (plusp baseline-half-width))
                   (float baseline-half-width) 0.2)))
    (if (null median)
        (list :topic tp :samples 0 :median nil :low nil :high nil
              :actual (and (numberp actual) (abs (float actual)))
              :hit nil :narrowed nil :baseline-half-width base
              :reason "暂无同主题历史偏差，跳过区间收窄"
              :fingerprint (sxhash (format nil "topic=~A|n=0|base=~,3F" tp base)))
        (let* ((half (max 0.05 (min base (float median))))
               (low (max 0.0 (- (float median) half)))
               (high (min 1.0 (+ (float median) half)))
               (act (and (numberp actual) (abs (float actual))))
               (hit (and act (<= low act) (<= act high))))
          (list :topic tp
                :samples (if row (getf row :count) 0)
                :median (float median)
                :low low :high high
                :actual act :hit hit
                :narrowed (< (- high low) (* 2.0 base))
                :baseline-half-width base
                :reason (if act
                            (format nil "中位数 ~,3F 收窄半宽 ~,3F，区间 [~,3F,~,3F]"
                                    median half low high)
                            "缺少可判定实际偏差")
                :fingerprint (sxhash (format nil "topic=~A|med=~,3F|low=~,3F|high=~,3F|act=~A|hit=~A"
                                             tp median low high act hit)))))))

(defun self-iteration-topic-deviation-line (archive topic actual &optional baseline-half-width)
  "纯函数：把跨轮主题偏差归档与命中回执格式化为单行只读摘要；无同主题历史时明确跳过。"
  (let ((r (self-iteration-topic-deviation-receipt archive topic actual baseline-half-width)))
    (if (or (null (getf r :median)) (null (getf r :actual)))
        (format nil "对账偏差到跨轮主题记忆（只读）：主题 ~A 暂无同主题历史或实际偏差，跳过"
                (getf r :topic))
        (format nil "对账偏差到跨轮主题记忆（只读）：主题 ~A；样本 ~D；中位数 ~,3F；区间 [~,3F,~,3F]；实际 ~,3F；命中 ~A；收窄 ~A；~A；fp ~A"
                (getf r :topic)
                (getf r :samples)
                (getf r :median)
                (getf r :low)
                (getf r :high)
                (getf r :actual)
                (if (getf r :hit) "是" "否")
                (if (getf r :narrowed) "是" "否")
                (getf r :reason)
                (getf r :fingerprint)))))

(defun self-iteration-topic-deviation-overview (archive &optional (limit 5))
  "纯函数：把主题归档压缩为按中位数降序的多主题概览，最多 LIMIT 项；不修改归档，不写盘。"
  (let* ((rows (remove-if-not #'consp (if (listp archive) archive nil)))
         (cap (if (and (integerp limit) (plusp limit)) limit 5))
         (sorted (sort (copy-list rows)
                       (lambda (a b)
                         (> (or (getf a :median) 0.0)
                            (or (getf b :median) 0.0)))))
         (picked (subseq sorted 0 (min cap (length sorted)))))
    (when picked
      (format nil "~{~A(~D 样本 / 中位 ~,3F)~^，~}"
              (mapcan (lambda (row)
                        (list (or (getf row :topic) "未命名")
                              (or (getf row :count) 0)
                              (or (getf row :median) 0.0)))
                      picked)))))

(defun self-iteration-read-budget-reconciliation-sampling (reconciliations &optional (min-samples 1) (max-samples 8))
  "纯函数：以预测到实况对账闭环的输出为输入，按平均预判准确率与不一致数量推导
   下一轮演练样本数建议、置信度档位与依据；只读，不修改入参，也不改分配器权重
   与读取上限。reconciliations 可含 :accuracy 或 :predicted/:actual 与
   :mismatches/:mismatch-count 字段。"
  (let* ((items (if (listp reconciliations) (remove nil reconciliations) nil))
         (accs (loop for item in items
                     for acc = (cond ((numberp item) (float item))
                                     ((consp item)
                                      (let ((a (getf item :accuracy))
                                            (p (getf item :predicted))
                                            (r (getf item :actual)))
                                        (cond ((numberp a) (float a))
                                              ((and (numberp p) (numberp r))
                                               (if (zerop p) 0.0 (float (/ r p))))
                                              (t nil))))
                                     (t nil))
                     when acc collect (max 0.0 (min 1.0 acc))))
         (n (length accs))
         (mean (if (plusp n) (/ (reduce #'+ accs) (float n)) 0.0))
         (mismatches (loop for item in items
                           when (consp item)
                             sum (let ((m (getf item :mismatches))
                                       (c (getf item :mismatch-count)))
                                   (cond ((numberp c) (max 0 c))
                                         ((listp m) (length m))
                                         (t 0)))))
         (minn (if (and (integerp min-samples) (plusp min-samples)) min-samples 1))
         (maxn (if (and (integerp max-samples) (>= max-samples minn)) max-samples (max minn 8)))
         (span (- maxn minn))
         (suggested (if (zerop n)
                        minn
                        (min maxn (+ minn (round (* span (- 1.0 mean)))))))
         (tier (cond ((zerop n) :no-samples)
                     ((>= mean 0.99) :high)
                     ((>= mean 0.667) :medium)
                     (t :low)))
         (tier-label (case tier
                       (:no-samples "无样本")
                       (:high "高：准确率不低于 0.99，可缩小样本")
                       (:medium "中：准确率介于 0.667 与 0.99，维持中等样本")
                       (t "低：准确率低于 0.667，需扩大样本并归因复核")))
         (reason (if (zerop n)
                     "暂无对账结果，采用最小样本基线"
                     (format nil "平均预判准确率 ~,3F，不一致 ~D 项，样本区间 ~D-~D"
                             mean mismatches minn maxn)))
         (advice (if (plusp mismatches)
                     "先按不一致归因复核，再采纳样本数建议"
                     "无不一致项，可直接采纳样本数建议"))
         (canon (format nil "n=~D|m=~,3F|mm=~D|min=~D|max=~D|s=~D|t=~A"
                        n mean mismatches minn maxn suggested tier)))
    (list :samples n
          :mean-accuracy mean
          :mismatches mismatches
          :suggested-samples suggested
          :confidence-tier tier-label
          :reason reason
          :advice advice
          :rollback "删除采样纯函数与报告行即恢复仅对账闭环"
          :fingerprint (sxhash canon))))

(defun self-iteration-read-budget-reconciliation-sampling-line (reconciliations &optional min-samples max-samples)
  "纯函数：把对账准确率到置信度自适应采样的建议格式化为单行只读摘要；无样本时明确跳过。"
  (let ((r (self-iteration-read-budget-reconciliation-sampling
            reconciliations min-samples max-samples)))
    (if (zerop (getf r :samples))
        "对账准确率到置信度自适应采样（只读）：暂无对账结果，跳过采样"
        (format nil "对账准确率到置信度自适应采样（只读）：平均准确率 ~,3F；不一致 ~D 项；建议样本 ~D；置信度 ~A；~A；fp ~A"
                (getf r :mean-accuracy)
                (getf r :mismatches)
                (getf r :suggested-samples)
                (getf r :confidence-tier)
                (getf r :advice)
                (getf r :fingerprint)))))

(defvar *self-iteration-topic-deviation-pairs* nil
  "最近若干轮预测到实况对账配对，每项含 :topic 与 :predicted/:actual 或 :deviation；仅用于只读归档与事实注入。")

(defparameter *self-iteration-sample-ring-capacity* 16
  "自省只读样本注入总线的固定环形容量；超限覆盖最旧条目，容量不随样本增长。")

(defvar *self-iteration-sample-ring* nil
  "自省只读样本注入总线的环形条目表，条目形如 (:type T :value V :seq N)；仅本进程只读观测用。")

(defvar *self-iteration-sample-ring-seq* 0
  "自省只读样本注入总线的单调序号；用于陈旧标记与指纹，不写盘。")

(defvar *self-iteration-sample-evicted* nil
  "自省只读样本总线的按类型淘汰计数（alist TYPE . COUNT）；仅用于陈旧标记与淘汰建议。")

(defun self-iteration-sample-evicted-count (type)
  "纯查询：返回某类型累计淘汰条数；不修改淘汰台账。"
  (or (cdr (assoc type *self-iteration-sample-evicted* :test #'equal)) 0))

(defun self-iteration-sample-note-evicted (type)
  "只读台账写入：为被环覆盖的类型累计淘汰计数并返回新值。"
  (let ((cell (assoc type *self-iteration-sample-evicted* :test #'equal)))
    (if cell
        (incf (cdr cell))
        (progn (push (cons type 1) *self-iteration-sample-evicted*) 1))))

(defun self-iteration-sample-push (type value &optional capacity)
  "纯写入：把一条只读样本压入固定容量环形缓冲并返回该条目；不写盘、不写主进程记忆。"
  (let* ((cap (if (and (integerp capacity) (plusp capacity))
                  capacity
                  *self-iteration-sample-ring-capacity*))
         (entry (list :type type :value value
                      :seq (incf *self-iteration-sample-ring-seq*))))
    (push entry *self-iteration-sample-ring*)
    (when (eq type :read)
      (self-iteration-read-sample-record value))
    (loop while (> (length *self-iteration-sample-ring*) cap)
          for dropped = (car (last *self-iteration-sample-ring*))
          do (when (consp dropped)
               (self-iteration-sample-note-evicted (getf dropped :type)))
             (setf *self-iteration-sample-ring*
                   (subseq *self-iteration-sample-ring* 0
                           (1- (length *self-iteration-sample-ring*)))))
    entry))

(defparameter *self-iteration-read-sample-capacity* 24
  "自省只读读取样本环的固定容量；超限覆盖最旧条目，容量不随会话增长。")

(defvar *self-iteration-read-sample-ring* nil
  "自省只读读取样本环，条目形如 (:file F :ok-p B :referenced-p B :failure S :dup N :seq K)；仅本进程观测用。")

(defvar *self-iteration-read-sample-seq* 0
  "自省只读读取样本的单调序号；仅用于指纹与稳定排序，不写盘。")

(defparameter *self-iteration-state-write-guard-variables*
  '(*self-iteration-sample-ring*
    *self-iteration-sample-ring-seq*
    *self-iteration-sample-evicted*
    *self-iteration-read-sample-ring*
    *self-iteration-read-sample-seq*
    *self-iteration-strategy-history*
    *self-iteration-failure-stats*
    *self-iteration-failure-streak*
    *self-iteration-cycles*
    *self-iteration-target-cursor*)
  "自省轮全局状态写保护快照覆盖的变量清单；快照只读取 symbol-value，不写任何全局变量。")

(defparameter *self-iteration-state-write-guard-whitelist*
  '(*self-iteration-sample-ring*
    *self-iteration-sample-ring-seq*
    *self-iteration-sample-evicted*
    *self-iteration-read-sample-ring*
    *self-iteration-read-sample-seq*)
  "允许在自省轮内变化的全局变量白名单；其余变量变化视为越权写入并在差异中单独输出。")

(defun self-iteration-state-write-guard-canonical (value)
  "纯函数：把全局变量值渲染为有长度上限的稳定文本，超长截断，不修改入参。"
  (let ((text (format nil "~S" value)))
    (if (> (length text) 512) (subseq text 0 512) text)))

(defun self-iteration-state-write-guard-snapshot ()
  "纯函数：按变量清单生成 (符号 . 规范化文本) 的只读快照；调用前后全局变量字节不变。"
  (mapcar (lambda (sym)
            (cons sym (self-iteration-state-write-guard-canonical
                       (symbol-value sym))))
          *self-iteration-state-write-guard-variables*))

(defun self-iteration-state-write-guard-diff (before after)
  "纯函数：比对两份快照，返回 :allowed 白名单变化、:violations 非白名单变化、首个越权变量与稳定指纹；不写任何全局变量。"
  (let ((allowed nil) (violations nil) (first-difference nil))
    (dolist (sym *self-iteration-state-write-guard-variables*)
      (let ((a (cdr (assoc sym before)))
            (b (cdr (assoc sym after))))
        (unless (equal a b)
          (if (member sym *self-iteration-state-write-guard-whitelist*)
              (push sym allowed)
              (progn (push sym violations)
                     (unless first-difference
                       (setf first-difference sym)))))))
    (list :allowed (nreverse allowed)
          :violations (nreverse violations)
          :first-difference first-difference
          :fingerprint (sxhash (list allowed violations)))))

(defun self-iteration-state-write-guard-selftest ()
  "只读自测：白名单变量变化应放行，非白名单变量变化应报出变量名与首个差异；连续两次指纹一致。"
  (let* ((base (self-iteration-state-write-guard-snapshot))
         (allow-one (copy-tree base))
         (violate-one (copy-tree base)))
    (let ((cell (assoc '*self-iteration-read-sample-seq* allow-one)))
      (when cell (setf (cdr cell) "changed")))
    (let ((cell (assoc '*self-iteration-cycles* violate-one)))
      (when cell (setf (cdr cell) "changed")))
    (let* ((r1 (self-iteration-state-write-guard-diff base allow-one))
           (r2 (self-iteration-state-write-guard-diff base violate-one))
           (r1-again (self-iteration-state-write-guard-diff base allow-one))
           (pass (and (equal (getf r1 :allowed)
                             '(*self-iteration-read-sample-seq*))
                      (null (getf r1 :violations))
                      (equal (getf r2 :first-difference)
                             '*self-iteration-cycles*)))
           (stable (eql (getf r1 :fingerprint)
                        (getf r1-again :fingerprint))))
      (list :all-pass-p (and pass stable)
            :whitelist-pass-p (and (equal (getf r1 :allowed)
                                          '(*self-iteration-read-sample-seq*))
                                   (null (getf r1 :violations)))
            :violation-detected-p (equal (getf r2 :first-difference)
                                         '*self-iteration-cycles*)
            :stable-p stable
            :fingerprint (sxhash (list r1 r2))))))

(defparameter *self-iteration-state-write-guard-selftest-report*
  (self-iteration-state-write-guard-selftest)
  "加载期只读自测回执：确认白名单放行、非白名单越权可检出且指纹稳定；仅读全局变量，不写业务状态。")

(defun self-iteration-state-write-guard-line (&optional before)
  "纯函数：输出一行只读写保护摘要；传入 BEFORE 时与当前状态比对，否则展示加载期自测回执。"
  (if before
      (let ((diff (self-iteration-state-write-guard-diff
                   before (self-iteration-state-write-guard-snapshot))))
        (format nil "自省全局状态写保护（只读）：放行 ~D 项；越权 ~D 项；首个差异 ~A；fp ~A"
                (length (getf diff :allowed))
                (length (getf diff :violations))
                (or (getf diff :first-difference) "无")
                (getf diff :fingerprint)))
      (let ((report *self-iteration-state-write-guard-selftest-report*))
        (format nil "自省全局状态写保护（只读）：自测 ~A；白名单 ~A；越权检出 ~A；fp ~A"
                (if (getf report :all-pass-p) "通过" "失败")
                (if (getf report :whitelist-pass-p) "放行" "拦截")
                (if (getf report :violation-detected-p) "有效" "失效")
                (getf report :fingerprint)))))

(defun self-iteration-read-sample-normalize (sample)
  "纯函数：把文件名字符串或样本 plist 规范化为样本 plist；无法识别时返回 NIL，不改入参。"
  (cond
    ((stringp sample)
     (list :file sample :ok-p t :referenced-p nil :failure nil
           :same-round-duplicate-count 0))
    ((consp sample)
     (let ((file (getf sample :file)))
       (when file
         (let ((d (getf sample :same-round-duplicate-count 0)))
           (list :file file
                 :ok-p (if (member :ok-p sample)
                           (and (getf sample :ok-p) t)
                           t)
                 :referenced-p (and (getf sample :referenced-p) t)
                 :failure (getf sample :failure)
                 :same-round-duplicate-count
                 (if (and (integerp d) (>= d 0)) d 0))))))
    (t nil)))

(defun self-iteration-read-sample-capture (reads &key referenced failure)
  "纯写入：批量登记一轮原始读取结果（接受样本列表、单个样本 plist、文件名字符串或向量），同名文件自动累加重复度并返回登记条数；不写盘、不改预算变量。"
  (let* ((raw (cond ((stringp reads) (list reads))
                    ((vectorp reads) (coerce reads 'list))
                    ((listp reads) reads)
                    (t nil)))
         (items (remove-if-not (lambda (s) (or (stringp s) (consp s))) raw))
        (seen (make-hash-table :test #'equal))
        (count 0))
    (dolist (item items count)
      (let* ((norm (self-iteration-read-sample-normalize item))
             (file (and norm (getf norm :file))))
        (when file
          (let ((dup (gethash file seen 0)))
            (setf (gethash file seen) (1+ dup))
            (setf (getf norm :same-round-duplicate-count) dup)
            (when referenced
              (setf (getf norm :referenced-p) t))
            (when (and failure (null (getf norm :failure)))
              (setf (getf norm :failure) failure))
            (self-iteration-read-sample-record norm)
            (incf count)))))))

(defun self-iteration-read-sample-record (sample &optional capacity)
  "纯写入：把一条只读读取样本压入定长环形缓冲并返回该条目；不写盘、不改预算变量。"
  (when (setf sample (self-iteration-read-sample-normalize sample))
    (let* ((cap (if (and (integerp capacity) (plusp capacity))
                    capacity
                    *self-iteration-read-sample-capacity*))
           (dup (let ((d (getf sample :same-round-duplicate-count 0)))
                  (if (and (integerp d) (>= d 0)) d 0)))
           (entry (list :file (getf sample :file)
                        :ok-p (if (member :ok-p sample) (and (getf sample :ok-p) t) t)
                        :referenced-p (and (getf sample :referenced-p) t)
                        :failure (getf sample :failure)
                        :dup dup
                        :seq (incf *self-iteration-read-sample-seq*))))
      (push entry *self-iteration-read-sample-ring*)
      (loop while (> (length *self-iteration-read-sample-ring*) cap)
            do (setf *self-iteration-read-sample-ring*
                     (subseq *self-iteration-read-sample-ring* 0
                             (1- (length *self-iteration-read-sample-ring*)))))
      entry)))

(defun self-iteration-read-sample-guard-probe
    (&key enabled captures (ring *self-iteration-read-sample-ring*)
          (seq *self-iteration-read-sample-seq*) pre-length pre-seq)
  "纯函数：读取采集桥关闭态不变量探针。ENABLED 为期望的影子开关状态，CAPTURES 为拟投喂样本，
RING/SEQ 为调用后快照，PRE-LENGTH/PRE-SEQ 为调用前快照；仅计算期望登记数、前后差、泄漏判定
与稳定指纹，不调用采集函数、不修改样本环与预算变量。"
  (let* ((items (cond ((null captures) nil)
                      ((vectorp captures) (coerce captures 'list))
                      ((listp captures) captures)
                      (t nil)))
         (n (length items))
         (cur-len (if (listp ring) (length ring) 0))
         (cur-seq (if (integerp seq) seq 0))
         (base-len (if (integerp pre-length) pre-length cur-len))
         (base-seq (if (integerp pre-seq) pre-seq cur-seq))
         (delta-len (- cur-len base-len))
         (delta-seq (- cur-seq base-seq))
         (expected (if enabled n 0))
         (leak-p (and (not enabled) (or (plusp delta-len) (plusp delta-seq))))
         (stable-p (and (= delta-len expected) (= delta-seq expected))))
    (list :enabled (and enabled t)
          :capture-count n
          :expected-count expected
          :delta-length delta-len
          :delta-seq delta-seq
          :leak-p (and leak-p t)
          :verdict (cond (leak-p :leak)
                         ((and (not enabled) (zerop n)) :guarded)
                         (stable-p :consistent)
                         (t :mismatch))
          :fingerprint (sxhash (format nil "guard=~A|n=~D|dl=~D|ds=~D|leak=~A"
                                       (and enabled t) n delta-len delta-seq
                                       (and leak-p t))))))

(defparameter *self-iteration-read-sample-guard-cases*
  '((:name "closed-no-capture" :enabled nil :captures nil
           :ring nil :seq 0 :pre-length 0 :pre-seq 0 :expect :guarded)
    (:name "enabled-three" :enabled t :captures ("a" "b" "c")
           :ring ("a" "b" "c") :seq 3 :pre-length 0 :pre-seq 0 :expect :consistent)
    (:name "closed-seq-leak" :enabled nil :captures nil
           :ring (:leaked) :seq 1 :pre-length 0 :pre-seq 0 :expect :leak))
  "自省读取采集桥探针的纯数据自测样例集；仅内存常量，不写盘。")

(defun self-iteration-read-sample-guard-gate (passed total stable-p cases)
  "纯函数：把采集桥自测回执的通过数、稳定性与逐组结果聚合为只读回归门禁。输出门禁结论、失败样例名清单、失败计数、回滚命令与稳定指纹；不调用采集函数、不修改样本环与预算变量。"
  (let* ((n (if (and (integerp total) (>= total 0)) total 0))
         (p (if (and (integerp passed) (>= passed 0)) passed 0))
         (rows (if (listp cases) cases nil))
         (failed (loop for r in rows
                       unless (and (consp r) (getf r :pass-p))
                         collect (getf r :name)))
         (all-pass-p (and (plusp n) (= p n) (null failed)))
         (gate-pass-p (and all-pass-p (and stable-p t))))
    (list :all-pass-p (and all-pass-p t)
          :stable-p (and stable-p t)
          :failure-count (length failed)
          :failed-cases failed
          :gate-pass-p (and gate-pass-p t)
          :rollback-command
          "删除 self-iteration-read-sample-guard-gate 与自测回执中的 :gate 字段即恢复仅人工查看自测回执"
          :fingerprint (sxhash (format nil "guard-gate=~D/~D|stable=~A|fail=~{~A~^,~}"
                                       p n (and stable-p t) failed)))))

(defun self-iteration-read-sample-guard-selftest ()
  "纯函数：对读取采集桥关闭态探针跑三组内置样例并输出只读断言回执。逐组给出期望与实际 verdict、总通过数、两次复算稳定性、全局样本环与序号不变性及稳定指纹；不调用采集函数、不修改样本环与预算变量。"
  (let* ((cases *self-iteration-read-sample-guard-cases*)
         (ring-before *self-iteration-read-sample-ring*)
         (seq-before *self-iteration-read-sample-seq*)
         (run (lambda ()
                (mapcar (lambda (case)
                          (let* ((ref (self-iteration-read-sample-guard-probe
                                       :enabled (getf case :enabled)
                                       :captures (getf case :captures)
                                       :ring (getf case :ring)
                                       :seq (getf case :seq)
                                       :pre-length (getf case :pre-length)
                                       :pre-seq (getf case :pre-seq)))
                                 (expected (getf case :expect))
                                 (actual (getf ref :verdict)))
                            (list :name (getf case :name)
                                  :expected expected
                                  :actual actual
                                  :pass-p (and (eq expected actual) t)
                                  :fingerprint (getf ref :fingerprint))))
                        cases)))
         (first-run (funcall run))
         (second-run (funcall run))
         (total (length first-run))
         (passed (count-if (lambda (r) (getf r :pass-p)) first-run))
         (stable-p (and (equal first-run second-run) t)))
    (list :cases first-run
          :passed passed
          :total total
          :all-pass-p (and (plusp total) (= passed total))
          :stable-p stable-p
          :ring-unchanged-p (and (equal ring-before *self-iteration-read-sample-ring*) t)
          :seq-unchanged-p (and (eql seq-before *self-iteration-read-sample-seq*) t)
          :gate (self-iteration-read-sample-guard-gate
                 passed total stable-p first-run)
          :fingerprint
          (sxhash (format nil "guard-selftest=~D/~D|stable=~A|~{~A:~A~^|~}"
                          passed total stable-p
                          (loop for r in first-run
                                append (list (getf r :name) (getf r :actual))))))))

(defun self-iteration-read-sample-view (&optional entries &key (limit 24))
  "纯函数：对读取样本计算命中率、失败率、重复度与稳定指纹；传入 ENTRIES 时不读全局环、不修改入参。"
  (let* ((src (or entries *self-iteration-read-sample-ring*))
         (cap (if (and (integerp limit) (plusp limit)) limit 24))
         (items (subseq src 0 (min cap (length src))))
         (n (length items))
         (hits (count-if (lambda (e) (getf e :referenced-p)) items))
         (fails (count-if (lambda (e) (getf e :failure)) items))
         (dups (reduce #'+ items :key (lambda (e) (getf e :dup 0)) :initial-value 0)))
    (list :count n
          :hit-rate (if (plusp n) (/ (float hits) n) 0.0)
          :failure-rate (if (plusp n) (/ (float fails) n) 0.0)
          :duplicate-degree (if (plusp n) (/ (float dups) n) 0.0)
          :samples items
          :fingerprint (sxhash (format nil "reads=~D|hits=~D|fails=~D|dups=~D|head=~A"
                                       n hits fails dups
                                       (and items (getf (car items) :file)))))))

(defparameter *self-iteration-sample-fresh-window* 8
  "自省只读样本总线的最小新鲜度窗口（按样本序号差计）；查询陈旧标记与配额取样共用同一阈值，避免两套阈值互相矛盾。")

(defun self-iteration-sample-query (&optional type &key (limit 1))
  "纯查询：按类型返回样本数、最新值、陈旧标记与稳定指纹；不修改环。"
  (let* ((items (remove-if-not #'consp *self-iteration-sample-ring*))
         (picked (if type
                     (remove-if-not (lambda (e) (equal (getf e :type) type)) items)
                     items))
         (cap (if (and (integerp limit) (plusp limit)) limit 1))
         (latest (subseq picked 0 (min cap (length picked))))
         (newest (car latest))
         (age (and newest (- *self-iteration-sample-ring-seq*
                             (getf newest :seq)))))
    (list :type type
          :count (length picked)
          :latest (and newest (getf newest :value))
          :latest-seq (and newest (getf newest :seq))
          :stale (and newest (> age *self-iteration-sample-fresh-window*))
          :samples latest
          :fingerprint (sxhash (format nil "type=~A|n=~D|latest=~A|seq=~A"
                                       type (length picked)
                                       (and newest (getf newest :value))
                                       (and newest (getf newest :seq)))))))

(defun self-iteration-sample-values (type &optional (limit 8))
  "纯查询：按类型返回最近 LIMIT 条样本值，供事实注入替代固定 nil；不修改环。"
  (let ((r (self-iteration-sample-query
            type :limit (if (and (integerp limit) (plusp limit)) limit 8))))
    (mapcar (lambda (e) (getf e :value)) (getf r :samples))))

(defparameter *self-iteration-sample-type-quotas*
  '((:reconciliation-pair . 4) (:quota-sample . 3) (:read-budget-sample . 3))
  "自省只读样本总线的按类型子配额；事实注入按新鲜度取前 N 条，超出部分仅报告不写入。")

(defun self-iteration-sample-quota-view (&optional (fresh-window 8))
  "纯查询：按类型子配额与最小新鲜度窗口取样，返回各类型计数、保留样本、被抑制条数与理由；不修改环。"
  (let ((window (if (and (integerp fresh-window) (plusp fresh-window))
                    fresh-window
                    *self-iteration-sample-fresh-window*))
        (types '(:reconciliation-pair :quota-sample :read-budget-sample)))
    (loop for tp in types
          for r = (self-iteration-sample-query tp :limit 64)
          for samples = (getf r :samples)
          for fresh = (remove-if
                       (lambda (entry)
                         (> (- *self-iteration-sample-ring-seq*
                               (or (getf entry :seq) 0))
                            window))
                       samples)
          for quota = (or (cdr (assoc tp *self-iteration-sample-type-quotas*
                                      :test #'equal))
                          4)
          for kept = (subseq fresh 0 (min quota (length fresh)))
          collect (list :type tp
                        :total (length samples)
                        :fresh (length fresh)
                        :quota quota
                        :kept kept
                        :suppressed (max 0 (- (length fresh) (length kept)))
                        :reason (cond ((and (null fresh) (plusp (length samples)))
                                       "无新鲜样本")
                                      ((> (length fresh) (length kept))
                                       "超类型配额")
                                      (t nil))))))

(defun self-iteration-sample-bus-line ()
  "纯函数：输出总线按类型子配额与新鲜度采样摘要，无样本时明确跳过；不修改环。"
  (let* ((view (self-iteration-sample-quota-view))
         (parts (loop for item in view
                      when (plusp (getf item :total))
                        collect (format nil "~A=总~D/鲜~D/取~D/抑制~D~A"
                                        (getf item :type)
                                        (getf item :total)
                                        (getf item :fresh)
                                        (length (getf item :kept))
                                        (getf item :suppressed)
                                        (let ((reason (getf item :reason)))
                                          (if reason
                                              (format nil "（~A）" reason)
                                              ""))))))
    (if parts
        (format nil "~{~A~^，~}；容量 ~D；fp ~A"
                parts *self-iteration-sample-ring-capacity*
                (sxhash (format nil "~{~A~}"
                                (loop for item in view
                                      collect (list (getf item :type)
                                                    (getf item :total)
                                                    (getf item :fresh)
                                                    (length (getf item :kept))
                                                    (getf item :suppressed))))))
        "暂无只读样本，跳过注入")))

(defun self-iteration-sample-value-key (type value)
  "纯函数：为总线样本生成去重键，供自动灌样避免同值重复堆积。"
  (format nil "~A|~A" type (sxhash (format nil "~A" value))))

(defun self-iteration-sample-autofill-typed (typed)
  "只读写入：把按类型分组的样本去重后灌入总线，返回新增条数 alist；不写盘。"
  (let ((added nil))
    (dolist (cell (remove-if-not #'consp (if (listp typed) typed nil)) added)
      (let* ((tp (car cell))
             (vals (if (listp (cdr cell)) (cdr cell) (list (cdr cell))))
             (quota (or (cdr (assoc tp *self-iteration-sample-type-quotas*
                                    :test #'equal))
                        4))
             (seen (loop for e in *self-iteration-sample-ring*
                         when (consp e)
                           collect (self-iteration-sample-value-key
                                    (getf e :type) (getf e :value))))
             (n 0))
        (dolist (v vals)
          (let ((key (self-iteration-sample-value-key tp v)))
            (when (and (< n quota)
                       (not (member key seen :test #'equal)))
              (push key seen)
              (if (eq tp :read)
                  (self-iteration-read-sample-capture (list v))
                  (self-iteration-sample-push tp v))
              (incf n))))
        (when (plusp n) (push (cons tp n) added))))))

(defun self-iteration-sample-autofill (&optional pairs typed)
  "只读写入：把对账配对与按类型样本去重后灌入总线；返回本轮新增条数。"
  (let* ((raw (if (listp pairs) pairs
                  (and (boundp '*self-iteration-topic-deviation-pairs*)
                       (listp *self-iteration-topic-deviation-pairs*)
                       *self-iteration-topic-deviation-pairs*)))
         (items (remove-if-not #'consp raw))
         (seen (loop for e in *self-iteration-sample-ring*
                     when (consp e)
                       collect (self-iteration-sample-value-key
                                (getf e :type) (getf e :value))))
         (added 0))
    (dolist (item items added)
      (let ((key (self-iteration-sample-value-key :reconciliation-pair item)))
        (unless (member key seen :test #'equal)
          (push key seen)
          (self-iteration-sample-push :reconciliation-pair item)
          (incf added))))
    (self-iteration-sample-autofill-typed typed)
    added))

(defun self-iteration-sample-stale-report ()
  "纯函数：统计各类型样本数与累计淘汰数并给出最旧条目淘汰建议；不修改环。"
  (let* ((items (remove-if-not #'consp *self-iteration-sample-ring*))
         (types (remove-duplicates
                 (mapcar (lambda (e) (getf e :type)) items) :test #'equal))
         (rows (loop for tp in types
                     for sub = (remove-if-not
                                (lambda (e) (equal (getf e :type) tp)) items)
                     for evicted = (self-iteration-sample-evicted-count tp)
                     collect (list :type tp :count (length sub)
                                   :evicted evicted :stale (plusp evicted))))
         (oldest (car (last items))))
    (list :rows rows :total (length items)
          :capacity *self-iteration-sample-ring-capacity*
          :evict (and oldest (list (getf oldest :type) (getf oldest :seq)))
          :fingerprint (sxhash (format nil "~{~A~}" rows)))))

(defun self-iteration-sample-stale-line ()
  "纯函数：把样本总线陈旧淘汰演练结果格式化为单行只读摘要；无样本时明确跳过。"
  (let ((r (self-iteration-sample-stale-report)))
    (if (zerop (getf r :total))
        "样本总线陈旧淘汰演练（只读）：暂无样本，跳过淘汰建议"
        (format nil "样本总线陈旧淘汰演练（只读）：~{~A~^，~}；容量 ~D；淘汰建议 ~A；fp ~A"
                (loop for row in (getf r :rows)
                      collect (format nil "~A 共 ~D 陈旧 ~A 淘汰 ~D"
                                      (getf row :type)
                                      (getf row :count)
                                      (if (getf row :stale) "是" "否")
                                      (getf row :evicted)))
                (getf r :capacity)
                (let ((ev (getf r :evict)))
                  (if ev (format nil "~A seq ~D" (first ev) (second ev)) "无"))
                (getf r :fingerprint)))))

(defun self-iteration-sample-injection-receipt (injected reads &optional (threshold 0.5))
  "纯函数：核对注入样本与下一轮真实读取序列，输出命中率、无效注入项与配额建议；不修改样本环，不写盘。"
  (let* ((items (remove-if-not #'consp (if (listp injected) injected nil)))
         (read-set (remove-if-not #'stringp (if (listp reads) reads nil)))
         (pairs (mapcar (lambda (item)
                          (let ((target (or (getf item :file) (getf item :value))))
                            (cons (getf item :type) target)))
                        items))
         (total (length pairs))
         (hits (count-if (lambda (pair) (and (stringp (cdr pair))
                                             (member (cdr pair) read-set :test #'equal)))
                         pairs))
         (misses (remove-if (lambda (pair) (and (stringp (cdr pair))
                                                (member (cdr pair) read-set :test #'equal)))
                            pairs))
         (rate (if (plusp total) (/ (float hits) (float total)) 0.0))
         (advice (cond ((zerop total) "暂无注入样本，跳过对账")
                       ((>= rate 0.99) "命中率极高，维持当前配额")
                       ((< rate (or threshold 0.5)) "命中率低于阈值，建议下调子配额并复核")
                       (t "命中率中等，维持配额并观察下一轮")))
         (canon (format nil "n=~D|h=~D|r=~,3F|a=~A" total hits rate advice)))
    (list :total total
          :hits hits
          :hit-rate rate
          :misses (mapcar #'cdr misses)
          :advice advice
          :fingerprint (sxhash canon))))

(defun self-iteration-sample-quota-feedback (injected reads &optional (threshold 0.5))
  "纯函数：按样本类型把注入采纳回执回写为子配额调档草案，输出每类命中率、调档量与回滚命令；不修改环，不写盘。"
  (let* ((items (remove-if-not #'consp (if (listp injected) injected nil)))
         (read-set (remove-if-not #'stringp (if (listp reads) reads nil)))
         (types (remove-duplicates (mapcar (lambda (e) (getf e :type)) items)
                                   :test #'equal))
         (rows (loop for tp in types
                     for sub = (remove-if-not (lambda (e) (equal (getf e :type) tp)) items)
                     for total = (length sub)
                     for hits = (count-if
                                 (lambda (e)
                                   (let ((target (or (getf e :file) (getf e :value))))
                                     (and (stringp target)
                                          (member target read-set :test #'equal))))
                                 sub)
                     for rate = (if (plusp total) (/ (float hits) (float total)) 0.0)
                     for cur = (or (cdr (assoc tp *self-iteration-sample-type-quotas*
                                                :test #'equal)) 4)
                     for delta = (cond ((>= rate 0.99) 1)
                                       ((< rate (or threshold 0.5)) -1)
                                       (t 0))
                     for next = (max 1 (+ cur delta))
                     collect (list :type tp :total total :hits hits :hit-rate rate
                                   :current cur :delta (- next cur) :next next
                                   :rollback (format nil "把 ~A 子配额由 ~D 恢复为 ~D"
                                                     tp next cur)))))
    (list :rows rows
          :rollback "删除 self-iteration-sample-quota-feedback 与回执接入行即恢复固定子配额"
          :fingerprint (sxhash (format nil "~{~A~}"
                                       (loop for r in rows
                                             collect (list (getf r :type)
                                                           (getf r :total)
                                                           (getf r :hits)
                                                           (getf r :current)
                                                           (getf r :next))))))))

(defun self-iteration-sample-injection-receipt-line (&optional injected reads threshold)
  "纯函数：把注入采纳回执格式化为单行只读摘要；无样本时明确跳过，不修改样本环。"
  (let* ((r (self-iteration-sample-injection-receipt
             injected reads (or threshold 0.5)))
         (fb (self-iteration-sample-quota-feedback
              injected reads (or threshold 0.5))))
    (if (zerop (getf r :total))
        "样本总线注入采纳回执（只读）：暂无注入样本，跳过对账"
        (format nil "样本总线注入采纳回执（只读）：命中率 ~,3F；无效注入 ~D 条；~A；按类型调档 ~{~A~^，~}；回滚 ~A；fp ~A"
                (getf r :hit-rate)
                (length (getf r :misses))
                (getf r :advice)
                (loop for row in (getf fb :rows)
                      collect (format nil "~A 命中率 ~,3F 调档 ~@D（~D->~D）"
                                      (getf row :type) (getf row :hit-rate)
                                      (getf row :delta) (getf row :current)
                                      (getf row :next)))
                (getf fb :rollback)
                (getf r :fingerprint)))))

(defun self-iteration-topic-deviation-of (item)
  "纯函数：从单个对账配对取绝对偏差；非数值返回 NIL。"
  (let ((d (and (consp item) (getf item :deviation)))
        (p (and (consp item) (getf item :predicted)))
        (a (and (consp item) (getf item :actual))))
    (cond ((numberp d) (abs (float d)))
          ((and (numberp p) (numberp a)) (abs (- (float p) (float a))))
          (t nil))))

(defun self-iteration-topic-deviation-feed (pairs)
  "纯函数：从最近 N 轮对账配对构建主题归档，并对最后一组输出收窄命中回执、归档条目数与留一命中率；不修改入参，不写任何记忆目录。"
  (let* ((items (remove-if-not #'consp (if (listp pairs) pairs nil)))
         (archive (self-iteration-topic-deviation-archive items))
         (last-item (car (last items)))
         (line (self-iteration-topic-deviation-line
                archive
                (and last-item (getf last-item :topic))
                (self-iteration-topic-deviation-of last-item)))
         (seen nil)
         (hits 0)
         (evaluable 0))
    (dolist (item items)
      (let* ((prior (self-iteration-topic-deviation-archive (reverse seen)))
             (r (self-iteration-topic-deviation-receipt
                 prior
                 (getf item :topic)
                 (self-iteration-topic-deviation-of item))))
        (when (getf r :median) (incf evaluable))
        (when (getf r :hit) (incf hits)))
      (push item seen))
    (list :entries (length archive)
          :samples (length items)
          :evaluable evaluable
          :hits hits
          :hit-rate (if (plusp evaluable) (/ (float hits) evaluable) 0.0)
          :line line
          :archive archive
          :fingerprint (sxhash (format nil "entries=~D|samples=~D|eval=~D|hits=~D|line=~A"
                                       (length archive) (length items)
                                       evaluable hits line)))))

(defparameter *self-iteration-facts-line-budget* 28
  "自省事实注入单轮保留的最大行数；超出时按打分折叠低分行。")

(defparameter *self-iteration-facts-protected-keywords*
  '("本轮重点目标" "未消费的交互信号" "待核实的最近用户需求"
    "近期已记录的自省结论" "自省专属记忆" "自省结论锚点审计"
    "失败" "待核实" "无源码锚点")
  "无论打分如何都必须保留的核心事实行关键词。")

(defun self-iteration-facts-line-score (line index total)
  "纯函数：给单行事实打分（0..100），按行序代理轮龄并结合主题、长度与空转归因；不改入参。"
  (declare (ignore total))
  (let* ((text (or line ""))
         (len (length text))
         (protected-p (and (some (lambda (k) (and (search k text) t))
                                  *self-iteration-facts-protected-keywords*)
                           t))
         (roadmap-p (and (search "路线图" text) t))
         (receipt-p (and (search "回执" text) t))
         (idle-p (and (search "空转" text) t))
         (len-penalty (cond ((> len 200) 24) ((> len 140) 12) (t 0)))
         (age-penalty (min 20 (max 0 index))))
    (max 0
         (min 100
              (+ 40
                 (if protected-p 120 0)
                 (if roadmap-p 15 0)
                 (if receipt-p 8 0)
                 (if idle-p -12 0)
                 (- len-penalty)
                 (- age-penalty))))))

(defun self-iteration-facts-budget-fold
    (text &optional (budget *self-iteration-facts-line-budget*))
  "纯函数：对事实文本按行打分，超预算时折叠低分行，并输出保留条数、折叠主题数与稳定指纹；不改入参。"
  (let* ((raw (or text ""))
         (lines (uiop:split-string raw :separator '(#\Newline)))
         (total (length lines)))
    (if (or (not (integerp budget)) (not (plusp budget)) (<= total budget))
        raw
        (let* ((scored (loop for line in lines
                             for i from 0
                             collect (cons line (self-iteration-facts-line-score line i total))))
               (keep (subseq (stable-sort (copy-list scored) #'> :key #'cdr) 0 budget))
               (keep-lines (mapcar #'car keep))
               (folded (loop for pair in scored
                             for line = (car pair)
                             unless (member line keep-lines :test #'string=)
                               collect line))
               (kept (let ((n 0))
                       (loop for line in lines
                             when (and (< n budget)
                                       (member line keep-lines :test #'string=))
                               collect (progn (incf n) line))))
               (themes (remove-duplicates
                        (mapcar (lambda (line)
                                  (let ((p (position (code-char 58) line)))
                                    (subseq line 0 (min (length line)
                                                        (if p (1+ p) 16)))))
                                folded)
                        :test #'string=))
               (fp (logand (sxhash (format nil "~S" keep-lines)) #xFFFFFFFF)))
          (format nil "~{~A~^~%~}~%自省事实预算折叠（只读）：保留 ~D / ~D 行，折叠 ~D 行，主题 ~D 个，fp ~8,'0X"
                  kept (length kept) total (length folded) (length themes) fp)))))

(defun self-iteration-facts-fold-audit
    (&optional (budget *self-iteration-facts-line-budget*))
  "纯函数：以固定 37 行样例驱动预算折叠，断言失败、待核实、无源码锚点三类关键行全部保留，输出保留率、被折叠行号与稳定指纹；不修改入参，不读写任何记忆目录。"
  (let* ((critical '("失败" "待核实" "无源码锚点"))
         (samples (loop for i from 1 to 37
                        collect (cond ((= i 7) "失败复盘：同一补丁片段连续两次编译失败")
                                      ((= i 19) "待核实：配额翻转距离尚未复核")
                                      ((= i 31) "上轮结论无源码锚点，需补登记")
                                      (t (format nil "普通事实行 ~D：样本说明" i)))))
         (text (format nil "~{~A~^~%~}" samples))
         (out (self-iteration-facts-budget-fold text budget))
         (kept (uiop:split-string out :separator '(#\Newline)))
         (kept-sample (count-if (lambda (line) (member line samples :test #'string=)) kept))
         (folded-lines (loop for line in samples
                             for i from 1
                             unless (member line kept :test #'string=)
                               collect i))
         (missing (loop for k in critical
                        unless (some (lambda (line) (search k line)) kept)
                          collect k))
         (total (length samples))
         (ratio (if (plusp total) (/ (float kept-sample) total) 1.0))
         (theme-of (lambda (line)
                     (let ((p (position (code-char 58) line)))
                       (subseq line 0 (min (length line) (if p (1+ p) 16))))))
         (themes (remove-duplicates (mapcar theme-of samples) :test #'string=))
         (theme-retention
           (loop for th in themes
                 for in-theme = (remove-if-not
                                 (lambda (l) (string= (funcall theme-of l) th))
                                 samples)
                 for kept-in = (count-if (lambda (l) (member l kept :test #'string=))
                                         in-theme)
                 collect (cons th (if (plusp (length in-theme))
                                      (/ (float kept-in) (length in-theme))
                                      1.0))))
         (fp (logand (sxhash (format nil "kept=~D|folded=~S|missing=~S|themes=~S"
                                     kept-sample folded-lines missing theme-retention))
                     #xFFFFFFFF)))
    (list :total total
          :kept kept-sample
          :retention ratio
          :critical-kept-p (null missing)
          :missing missing
          :folded-lines folded-lines
          :theme-retention theme-retention
          :fingerprint fp)))

(let ((a (self-iteration-facts-fold-audit))
      (b (self-iteration-facts-fold-audit)))
  (unless (and (getf a :critical-kept-p)
               (plusp (length (getf a :folded-lines)))
               (plusp (length (getf a :theme-retention)))
               (equal (getf a :fingerprint) (getf b :fingerprint))
               (equal (getf a :folded-lines) (getf b :folded-lines))
               (equal (getf a :theme-retention) (getf b :theme-retention)))
    (error "self-iteration facts fold audit self-check failed")))

(defun self-iteration-facts-string ()
  "汇总一次自省所需的项目事实（含路线图待评估项与配额自适应只读建议）。"
  (self-iteration-facts-budget-fold
   (concatenate 'string
               (self-iteration-facts-core)
               (self-iteration-roadmap-section)
               (progn
                 (self-iteration-strategy-history-record-from-state)
                 (format nil "自省策略多臂选择器（只读）：~A~%"
                         (self-iteration-strategy-selector-line
                          (self-iteration-strategy-history))))
               (format nil "配额自适应建议（只读，不影响预算）：~A~%"
                       (self-iteration-quota-adaptive-line nil))
               (format nil "配额翻转近邻（只读）：~A~%"
                       (self-iteration-quota-proximity-line nil))
               (format nil "配额对照回执（只读）：~A~%"
                       (self-iteration-quota-drift-line
                        (self-iteration-quota-adaptive-suggestion nil) nil))
               (format nil "读取预算对照回执（只读）：~A~%"
                       (self-iteration-read-budget-drift-line nil nil))
               (format nil "读取预算权重草案（只读）：~A~%"
                       (self-iteration-read-budget-weight-draft-line nil))
               (format nil "读取预算反事实重放（只读）：~A~%"
                       (self-iteration-read-budget-replay-line nil nil nil nil nil))
               (format nil "下一轮优先复核草案（只读）：~A~%"
                       (self-iteration-read-budget-next-review-line
                        nil nil nil nil nil))
               (format nil "复核清单到实际复核回执（只读）：~A~%"
                       (self-iteration-read-budget-review-receipt-line
                        nil nil nil))
               (format nil "复核回执到多轮命中率校准（只读）：~A~%"
                       (self-iteration-read-budget-multi-round-calibration-line
                        nil nil))
               (format nil "多轮校准到采纳预演（只读）：~A~%"
                       (self-iteration-read-budget-adoption-preview-line nil nil))
               (format nil "冻结演练到解冻条件自动复演（只读）：~A~%"
                       (self-iteration-read-budget-thaw-replay-line nil nil))
               (format nil "偏差回执到自动回滚演练（只读）：~A~%"
                       (self-iteration-read-budget-rollback-drill-line
                        nil nil nil nil))
               (format nil "回滚演练到回滚后验证闭环（只读）：~A~%"
                       (self-iteration-read-budget-rollback-verification-line
                        nil nil nil))
               (format nil "采纳预演到采纳后偏差回执（只读）：~A~%"
                       (self-iteration-read-budget-adoption-deviation-line
                        nil nil nil))
               (format nil "反事实重放差异归因（只读）：~A~%"
                       (let ((r (self-iteration-read-budget-diff-attribution
                                 nil nil nil nil nil)))
                         (format nil "差异 ~D 项；fp ~A"
                                 (getf r :count) (getf r :fingerprint))))
               (format nil "预测到实况对账闭环（只读）：~A~%"
                       (self-iteration-read-budget-prediction-reconciliation-line nil nil))
               (format nil "对账准确率到置信度自适应采样（只读）：~A~%"
                       (self-iteration-read-budget-reconciliation-sampling-line nil nil nil))
               (format nil "只读样本注入总线（只读）：~A~%"
                       (progn (self-iteration-sample-autofill)
                              (format nil "~A；注入回执 ~A"
                                      (self-iteration-sample-bus-line)
                                      (self-iteration-sample-injection-receipt-line))))
               (format nil "样本总线陈旧淘汰演练（只读）：~A~%"
                       (self-iteration-sample-stale-line))
               (let* ((pairs (or *self-iteration-topic-deviation-pairs*
                                 (self-iteration-sample-values :reconciliation-pair)))
                      (feed (self-iteration-topic-deviation-feed pairs))
                      (overview (self-iteration-topic-deviation-overview
                                 (getf feed :archive))))
                 (format nil "对账偏差到跨轮主题记忆（只读）：~A；归档 ~D 条；命中率 ~,3F；总览 ~A；fp ~A~%"
                         (getf feed :line)
                         (getf feed :entries)
                         (getf feed :hit-rate)
                         (or overview "暂无多主题归档")
                         (getf feed :fingerprint))))))

