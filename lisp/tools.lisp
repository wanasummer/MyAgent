;;;; lisp/tools.lisp
;;;; 动态工具注册表、工具执行器与工具注册
;;;; 注意：热重载 / 自动回滚引擎已拆分到 lisp/reload-engine.lisp，
;;;;      这样即使本文件被改坏，回滚引擎依然可用。

(in-package :cl-user)

(defun lisp-file-p (filepath)
  "判断路径是否为 .lisp 文件；非字符串入参直接返回 nil，避免类型错误向上传播。"
  (when (stringp filepath)
    (let ((norm (normalize-slashes filepath)))
      (and (>= (length norm) 5)
           (string-equal ".lisp" (subseq norm (- (length norm) 5)))))))

;;; ── 动态工具注册表 ───────────────────────────────────

(defstruct registered-tool
  name
  description
  input-schema
  handler)

(defvar *tool-registry* (make-hash-table :test 'equal)
  "全局动态工具表：name -> registered-tool。支持运行时动态新增或重定义工具。")

(defvar *tool-names-order* nil
  "保持工具定义的注册顺序。")

(defun register-tool (name description properties required handler)
  "注册或热更新一个工具。在运行时调用即可立即对下一轮 LLM 推理生效。"
  (when (and (hash-table-p properties)
             (equal (jget properties "type") "object")
             (hash-table-p (gethash "properties" properties)))
    (setf required (or required (gethash "required" properties)))
    (setf properties (gethash "properties" properties)))
  (let* ((schema (jobj "type" "object"
                       "properties" properties
                       "required" (or required nil)))
         (tool (make-registered-tool
                :name name
                :description description
                :input-schema schema
                :handler handler)))
    (setf (gethash name *tool-registry*) tool)
    (unless (member name *tool-names-order* :test #'string=)
      (setf *tool-names-order* (append *tool-names-order* (list name))))
    name))

(defun get-all-tool-definitions ()
  "获取当前已注册的所有工具定义列表（Anthropic input_schema 格式）。"
  (let ((defs nil))
    (dolist (name *tool-names-order*)
      (let ((t-entry (gethash name *tool-registry*)))
        (when t-entry
          (push (jobj "name" (registered-tool-name t-entry)
                      "description" (registered-tool-description t-entry)
                      "input_schema" (registered-tool-input-schema t-entry))
                defs))))
    (nreverse defs)))

(defun tool-arg-schema-type-ok-p (spec value)
  "判断单个参数值是否符合 JSON Schema 的 type 声明（覆盖本项目用到的类型）。"
  (let ((type (jget spec "type")))
    (cond
      ((not (stringp type)) t)
      ((string= type "string") (stringp value))
      ((string= type "boolean") (or (eq value t) (eq value :true) (eq value :false)))
      ((string= type "number") (realp value))
      ((string= type "integer") (integerp value))
      ((string= type "array") (and (not (stringp value)) (or (listp value) (vectorp value))))
      ((string= type "object") (hash-table-p value))
      (t t))))

(defun tool-arg-allowed-enum-values (spec)
  "从参数 schema 中取出 enum 允许值列表；缺失或非法时返回 nil 表示不约束，纯函数便于自测。"
  (when (hash-table-p spec)
    (let ((raw (jget spec "enum")))
      (cond ((null raw) nil)
            ((and (vectorp raw) (not (stringp raw))) (coerce raw 'list))
            ((listp raw) raw)
            (t nil)))))

(defun tool-arg-enum-joined (values)
  "把 enum 允许值压成单行可读串并限制长度，纯函数便于自测。"
  (let* ((*print-length* 10)
         (*print-level* 2)
         (text (handler-case (format nil "~{~A~^, ~}" values)
                 (error () "<不可打印>"))))
    (if (> (length text) 120)
        (concatenate 'string (subseq text 0 120) "...")
        text)))

(defvar *tool-input-type-stats* (make-hash-table :test 'equal)
  "非对象工具入参按 JSON 类型累计计数，用于暴露模型入参类型漂移并形成同类样本统计。")

(defun tool-arg-json-type-label (value)
  "把工具入参的实际值映射成可读的 JSON 类型名，纯函数便于自测与统计。"
  (cond
    ((null value) "null")
    ((eq value :null) "null")
    ((stringp value) "string")
    ((hash-table-p value) "object")
    ((vectorp value) "array")
    ((listp value) "array")
    ((integerp value) "integer")
    ((realp value) "number")
    ((or (eq value t) (eq value :true) (eq value :false)) "boolean")
    (t (let ((tp (type-of value)))
         (string-downcase (if (symbolp tp) (symbol-name tp) (princ-to-string tp)))))))

(defvar *current-tool-input-name* nil
  "当前执行的工具名，供入参漂移样本留痕使用；未绑定时记为 unknown。")

(defvar *tool-input-drift-log-path* "notes/tool-input-drift.md"
  "非对象入参样本写入文件的路径；相对路径按当前工作目录解析。")

(defvar *tool-input-drift-max-snippet* 120
  "单条样本保留的原文最大字符数，避免日志膨胀。")

(defun tool-input-drift-raw-snippet (raw)
  "把任意入参值压成单行可读片段，纯函数便于自测。"
  (let* ((*print-length* 20)
         (*print-level* 5)
         (*print-circle* t)
         (text (handler-case (princ-to-string raw) (error () "<不可打印>")))
         (flat (map 'string (lambda (ch) (if (member ch '(#\Newline #\Return #\Tab)) #\Space ch)) text)))
    (if (> (length flat) *tool-input-drift-max-snippet*)
        (concatenate 'string (subseq flat 0 *tool-input-drift-max-snippet*) "...")
        flat)))

(defun append-tool-input-drift-sample (label raw count)
  "把一次非对象入参按类型追加到样本文件，写盘失败静默忽略，不影响工具执行。"
  (handler-case
      (let ((path (merge-pathnames *tool-input-drift-log-path*
                                   *default-pathname-defaults*))
            (tool (or *current-tool-input-name* "unknown")))
        (ensure-directories-exist path)
        (with-open-file (stream path :direction :output
                                     :if-exists :append
                                     :if-does-not-exist :create
                                     :external-format :utf-8)
          (format stream "- [~A] tool=~A count=~D raw=~A~%"
                  label tool count (tool-input-drift-raw-snippet raw)))
        t)
    (error () nil)))

(defun record-tool-input-type (label &optional raw)
  "累加某类型的非对象入参次数并留样，返回累计值供错误提示复用。"
  (let ((count (incf (gethash label *tool-input-type-stats* 0))))
    (append-tool-input-drift-sample label raw count)
    count))

(defun tool-input-type-stats-snapshot ()
  "只读快照：返回 (类型 . 次数) 的有序列表与总次数，供只读出口工具与自测复用，纯读取不修改计数。"
  (let ((rows nil) (total 0))
    (maphash (lambda (k v)
               (push (cons k v) rows)
               (incf total v))
             *tool-input-type-stats*)
    (values (sort rows #'string< :key #'car) total)))

(defun tool-input-drift-hint-rows ()
  "纯函数：把非对象入参类型漂移统计合成为按次数降序的 schema 修订建议行。"
  (multiple-value-bind (rows total)
      (tool-input-type-stats-snapshot)
    (declare (ignore total))
    (let ((hints nil))
      (dolist (row rows)
        (push (jobj "observedType" (car row)
                    "count" (cdr row)
                    "advice" (cond
                               ((string= (car row) "string")
                                "模型把参数序列化成字符串：在 schema 描述中显式要求对象，并保留一次解析兜底")
                               ((string= (car row) "array")
                                "模型传入数组：确认工具是否应支持批量参数，否则在描述中标注单值")
                               ((string= (car row) "null")
                                "模型传入 null：检查必填约束与默认值说明")
                               (t "核对 input_schema 类型声明与模型侧工具描述是否一致")))
              hints))
      (sort hints
            (lambda (a b)
              (let ((ca (jget a "count")) (cb (jget b "count")))
                (if (= ca cb)
                    (string< (jget a "observedType") (jget b "observedType"))
                    (> ca cb))))))))

(defun tool-input-drift-hint-report (&optional (limit 5))
  "只读报告：输出类型漂移修订建议 Top N，不修改统计、不写盘。"
  (let ((rows (tool-input-drift-hint-rows)))
    (jobj "success" t
          "total" (length rows)
          "hints" (if (and (integerp limit) (<= 0 limit) (< limit (length rows)))
                      (subseq rows 0 limit)
                      rows))))

(register-tool
 "tool_input_drift_hints"
 "只读把非对象入参类型漂移统计合成为 schema/描述修订建议 Top 5，把观测数据转成下一步修复动作。"
 (jobj)
 '()
 (lambda (args)
   (declare (ignore args))
   (tool-input-drift-hint-report 5)))

(defparameter *tool-call-budget-total-limit* 24
  "单回合工具调用总数上限，仅用于只读预算告警，不拦截真实调用。")

(defparameter *tool-call-budget-consecutive-limit* 4
  "同一工具名连续调用次数上限，仅用于只读预算告警，不拦截真实调用。")

(defun tool-call-budget-label (name)
  "纯函数：把工具名归一化为小写字符串，nil 或非字符串记为 unknown。"
  (cond ((stringp name) (string-downcase name))
        ((symbolp name) (string-downcase (symbol-name name)))
        (t "unknown")))

(defun tool-call-budget-report (tool-names &key total-limit consecutive-limit)
  "纯函数：依据一回合工具名序列计算总数、最长同类连续调用与结构化告警，不改变调用路径。"
  (let ((names (cond ((and (vectorp tool-names) (not (stringp tool-names)))
                      (coerce tool-names 'list))
                     ((and (listp tool-names) (not (stringp tool-names))) tool-names)
                     (t nil)))
        (tlimit (if (and (integerp total-limit) (not (minusp total-limit)))
                    total-limit *tool-call-budget-total-limit*))
        (climit (if (and (integerp consecutive-limit) (not (minusp consecutive-limit)))
                    consecutive-limit *tool-call-budget-consecutive-limit*))
        (total 0) (current nil) (run 0) (max-run 0))
    (dolist (name names)
      (incf total)
      (let ((label (tool-call-budget-label name)))
        (if (equal label current)
            (incf run)
            (setf current label run 1))
        (when (> run max-run) (setf max-run run))))
    (let* ((over-total (> total tlimit))
           (over-consecutive (> max-run climit))
           (violations (cond ((and over-total over-consecutive)
                              (list (format nil "总数 ~D 超过阈值 ~D" total tlimit)
                                    (format nil "同类连续 ~D 次超过阈值 ~D" max-run climit)))
                             (over-total
                              (list (format nil "总数 ~D 超过阈值 ~D" total tlimit)))
                             (over-consecutive
                              (list (format nil "同类连续 ~D 次超过阈值 ~D" max-run climit)))
                             (t nil))))
      (jobj "success" t
            "totalCalls" total
            "totalLimit" tlimit
            "maxConsecutiveSame" max-run
            "consecutiveLimit" climit
            "overBudget" (if (or over-total over-consecutive) t :false)
            "violations" violations
            "suggestion" (cond ((and over-total over-consecutive)
                                "建议收敛：先汇总已得信息，再减少同类重复调用并拆分批次")
                               (over-total
                                "建议收敛：优先合并只读探查，避免继续扩大调用总数")
                               (over-consecutive
                                "建议收敛：同类调用连续过多，先检查参数是否重复或改用批量入口")
                               (t "预算正常，无需收敛"))))))

(register-tool
 "tool_call_budget_report"
 "只读工具调用预算守门：传入一回合工具名序列，返回总数、最长同类连续调用、阈值与收敛建议；不接入真实调用路径。"
 (jobj "type" "object"
       "properties" (jobj
                     "toolCalls" (jobj "type" "array"
                                       "items" (jobj "type" "string")
                                       "description" "按顺序排列的一回合工具名")
                     "totalLimit" (jobj "type" "integer"
                                        "description" "可选，单回合工具总数阈值")
                     "consecutiveLimit" (jobj "type" "integer"
                                              "description" "可选，同类连续调用阈值"))
       "required" (vector "toolCalls"))
 nil
 (lambda (args)
   (tool-call-budget-report (jget args "toolCalls")
                            :total-limit (jget args "totalLimit")
                            :consecutive-limit (jget args "consecutiveLimit"))))

(register-tool
 "cancel_budget_attribution"
 "只读归因最近 N 条取消事件的阶段分布与预算临界占比，从取消事件簿读取且不修改事件。"
 (jobj "type" "object"
       "properties" (jobj
                     "n" (jobj "type" "integer"
                               "description" "最近事件条数，默认 10"))
       "required" (vector))
 nil
 (lambda (args)
   (let ((n (ignore-errors (jget args "n"))))
     (if (fboundp 'cancel-budget-cross-attribution-report)
         (or (funcall 'cancel-budget-cross-attribution-report
                      (if (and (integerp n) (plusp n)) n 10))
             "无取消事件可归因")
         "取消事件归因模块未加载"))))

(register-tool
 "cancel_budget_advice"
 "只读输出最近 N 条取消事件中预算临界阶段的收敛建议与命中次数，不修改事件簿。"
 (jobj "type" "object"
       "properties" (jobj
                     "n" (jobj "type" "integer"
                               "description" "最近事件条数，默认 10"))
       "required" (vector))
 nil
 (lambda (args)
   (let ((n (ignore-errors (jget args "n"))))
     (if (fboundp 'cancel-budget-critical-advice-report)
         (or (funcall 'cancel-budget-critical-advice-report
                      (if (and (integerp n) (plusp n)) n 10))
             "无预算临界取消事件可建议")
         "取消事件归因模块未加载"))))

(defun self-output-quality-clamp-score (value)
  "纯函数：把评分归一为 0-5 的整数，非法输入记 0，用于自省产出质量自评。"
  (let ((n (cond ((integerp value) value)
                 ((and (numberp value) value) (round value))
                 (t 0))))
    (max 0 (min 5 n))))

(defun self-output-quality-report (payload &key (threshold 3))
  "纯函数：对自省产出的可验证性、回滚完备性、长期价值三项打分，任一低于阈值时建议降级为 log_only，不写盘。"
  (let* ((th (if (and (integerp threshold) (<= 0 threshold 5)) threshold 3))
         (verify (self-output-quality-clamp-score
                  (and (hash-table-p payload) (jget payload "verifiability"))))
         (rollback (self-output-quality-clamp-score
                    (and (hash-table-p payload) (jget payload "rollbackCompleteness"))))
         (value (self-output-quality-clamp-score
                 (and (hash-table-p payload) (jget payload "longTermValue"))))
         (dims (list (cons "verifiability" verify)
                     (cons "rollbackCompleteness" rollback)
                     (cons "longTermValue" value)))
         (reasons nil))
    (dolist (row dims)
      (when (< (cdr row) th)
        (push (format nil "~A 得分 ~D 低于阈值 ~D" (car row) (cdr row) th) reasons)))
    (setf reasons (nreverse reasons))
    (jobj "success" t
          "threshold" th
          "verifiability" verify
          "rollbackCompleteness" rollback
          "longTermValue" value
          "degrade" (if reasons t :false)
          "action" (if reasons "log_only" "accept")
          "reasons" reasons)))

(register-tool
 "self_output_quality_report"
 "只读自省产出质量自评：传入可验证性、回滚完备性、长期价值三项 0-5 分，任一低于阈值时返回 log_only 与原因；纯函数不写盘、不改变既有输出格式。"
 (jobj "type" "object"
       "properties" (jobj
                     "verifiability" (jobj "type" "integer" "description" "可验证性 0-5")
                     "rollbackCompleteness" (jobj "type" "integer" "description" "回滚完备性 0-5")
                     "longTermValue" (jobj "type" "integer" "description" "长期价值 0-5")
                     "threshold" (jobj "type" "integer" "description" "可选，降级阈值，默认 3"))
       "required" (vector "verifiability" "rollbackCompleteness" "longTermValue"))
 nil
 (lambda (args)
   (self-output-quality-report args :threshold (jget args "threshold"))))

(defun self-output-consistency-normalize (text)
  "纯函数：把 finding 文本归一化为无空白小写串，用于自省自述指纹。"
  (let ((s (cond ((stringp text) text)
                 ((null text) "")
                 (t (princ-to-string text))))
        (out (make-string-output-stream)))
    (loop for ch across s
          unless (member ch '(#\Space #\Tab #\Newline #\Return))
            do (write-char ch out))
    (string-downcase (get-output-stream-string out))))

(defun self-output-consistency-file-list (value)
  "纯函数：把文件集入参归一为去空、去重、升序的字符串列表，非法项忽略。"
  (let ((items (cond ((listp value) value)
                     ((vectorp value) (coerce value 'list))
                     ((stringp value) (list value))
                     (t nil)))
        (out nil))
    (dolist (item items)
      (when (stringp item)
        (let ((s (string-downcase item)))
          (unless (or (zerop (length s)) (member s out :test #'string=))
            (push s out)))))
    (sort out #'string<)))

(defun self-output-consistency-diff (a b)
  "纯函数：返回在 a 中却不在 b 中的字符串项，保持原顺序。"
  (remove-if (lambda (x) (member x b :test #'string=)) a))

(defun self-output-consistency-record (payload)
  "纯函数：从单条自省产出记录提取指纹与自述/实际文件集，缺 finding 返回 nil。"
  (when (hash-table-p payload)
    (let* ((norm (self-output-consistency-normalize (jget payload "finding")))
           (declared (self-output-consistency-file-list (jget payload "declaredFiles")))
           (actual (self-output-consistency-file-list (jget payload "actualFiles"))))
      (when (plusp (length norm))
        (list :fingerprint (subseq norm 0 (min 24 (length norm)))
              :declared declared
              :actual actual)))))

(defun self-output-consistency-report (payload &key (limit 20))
  "纯函数：对账每条记录的自述改动文件集与实际落盘文件集，返回不一致项名与文件列表；不写盘。"
  (let* ((raw (and (hash-table-p payload) (jget payload "records")))
         (records (cond ((listp raw) raw)
                        ((vectorp raw) (coerce raw 'list))
                        (t nil)))
         (cap (if (and (integerp limit) (plusp limit)) limit 20))
         (checked 0)
         (rows nil))
    (dolist (rec records)
      (when (< checked cap)
        (let ((entry (self-output-consistency-record rec)))
          (when entry
            (incf checked)
            (let* ((missing (self-output-consistency-diff (getf entry :declared)
                                                          (getf entry :actual)))
                   (unclaimed (self-output-consistency-diff (getf entry :actual)
                                                            (getf entry :declared))))
              (when (or missing unclaimed)
                (push (jobj "name" (getf entry :fingerprint)
                            "fingerprint" (getf entry :fingerprint)
                            "missingOnDisk" missing
                            "unclaimedOnDisk" unclaimed)
                      rows)))))))
    (setf rows (nreverse rows))
    (jobj "success" t
          "checked" checked
          "mismatchCount" (length rows)
          "consistent" (if rows :false t)
          "mismatches" rows)))

(register-tool
 "self_output_consistency_report"
 "只读自省产出与实际改动一致性对账：传入记录集（每条含 finding 与 declaredFiles/actualFiles），返回自述与实际落盘不一致的记录指纹与文件列表；纯函数不写盘、不改既有输出。"
 (jobj "type" "object"
       "properties" (jobj
                     "records" (jobj "type" "array"
                                     "items" (jobj "type" "object"))
                     "limit" (jobj "type" "integer"
                                   "description" "可选，最多对账条数，默认 20"))
       "required" (vector "records"))
 nil
 (lambda (args)
   (self-output-consistency-report args :limit (jget args "limit"))))

(defun tool-arg-issue-precedes-p (key current-field)
  "纯函数：多处参数非法并存时，仅让字段名串字典序更小的错误胜出，保证错误字段与错误码跨次稳定可复现。"
  (or (null current-field)
      (let ((k (if (stringp key) key (princ-to-string key)))
            (cur (if (stringp current-field) current-field (princ-to-string current-field))))
        (string< k cur))))

(defun tool-argument-check (schema args &optional (record-drift t))
  "入参校验核心：返回 (values 可读错误文本 reason-code 字段名)。
record-drift 为真时非对象入参才累计样本写盘，其余路径纯读取，可读文本与旧实现完全一致。"
  (cond
    ((not (hash-table-p args))
     (let* ((label (tool-arg-json-type-label args))
            (n (if record-drift (record-tool-input-type label args) 0)))
       (values (format nil "工具参数必须是 JSON 对象，实际类型: ~A，同类样本第 ~D 次~A，收到: ~A"
                       label n
                       (if (stringp args) "（疑似被序列化成字符串，请改为对象）" "")
                       (tool-input-drift-raw-snippet args))
               "type_mismatch" nil)))
    ((not (hash-table-p schema)) (values nil nil nil))
    (t
     (let ((err nil) (code nil) (field nil))
       (dolist (key (let ((req (jget schema "required")))
                      (cond ((listp req) req)
                            ((and (vectorp req) (not (stringp req)))
                             (coerce req 'list))
                            (t nil))))
         (unless err
           (multiple-value-bind (val present) (gethash key args)
             (cond
               ((not present)
                (setf err (format nil "缺少必填参数 ~A" key)
                      code "missing_field" field key))
               ((or (null val) (eq val :null))
                (setf err (format nil "必填参数 ~A 为 null，请提供有效值" key)
                      code "null_required" field key))))))
       (let ((props (jget schema "properties")))
         (when (and (null err) (hash-table-p props))
           (maphash (lambda (key spec)
                      (when (and (nth-value 1 (gethash key args)) (let ((probe (gethash key args))) (not (or (null probe) (eq probe :null)))))
                        (let ((val (gethash key args)))
                          (let ((allowed (tool-arg-allowed-enum-values spec)))
                            (when (and (tool-arg-issue-precedes-p key field) allowed
                                       (not (member val allowed :test #'equal)))
                              (setf err (format nil "参数 ~A 不在允许取值内，允许: ~A，收到: ~A"
                                                key (tool-arg-enum-joined allowed)
                                                (tool-input-drift-raw-snippet val))
                                    code "enum_mismatch" field key)))
                          (unless (or (not (tool-arg-issue-precedes-p key field)) (tool-arg-schema-type-ok-p spec val))
                            (setf err (format nil "参数 ~A 类型不匹配，期望 ~A，收到: ~A"
                                              key (jget spec "type")
                                              (tool-input-drift-raw-snippet val))
                                  code "type_mismatch" field key)))))
                    props)))
       (values err code field)))))

(defun validate-tool-arguments (schema args)
  "按 input-schema 校验工具参数，返回 nil 或可读错误字符串；非对象入参会累计类型样本并写盘，其余路径只读。"
  (tool-argument-check schema args t))

(defun tool-argument-field-spec (schema field)
  "纯函数：返回字段对应的 schema 子对象，schema 或字段缺失时返回 nil，不写盘。"
  (let ((props (and (hash-table-p schema) (jget schema "properties"))))
    (and (hash-table-p props) field (gethash field props))))

(defun tool-argument-fix-example (schema field code)
  "纯函数：按字段 schema 与错误码生成一条可复制的修正示例，缺失 schema 时回退通用占位。"
  (let* ((spec (tool-argument-field-spec schema field))
         (type (and (hash-table-p spec) (jget spec "type")))
         (allowed (and (hash-table-p spec) (tool-arg-allowed-enum-values spec)))
         (sample (cond ((and (equal code "enum_mismatch") allowed)
                        (tool-arg-enum-joined allowed))
                       ((equal type "string") "\"示例值\"")
                       ((or (equal type "number") (equal type "integer")) "1")
                       ((equal type "boolean") "true")
                       ((equal type "array") "[]")
                       ((equal type "object") "{}")
                       (t "<按 schema 填写>"))))
    (format nil "~A: ~A" (or field "<字段>") sample)))

(defun tool-argument-hint-fingerprint (tool code field hint)
  "纯函数：对工具名、错误码、字段与修正示例做稳定指纹，同输入连续两次结果必须一致。"
  (let ((text (format nil "~A|~A|~A|~A" tool code field hint))
        (hash 2166136261))
    (dotimes (i (length text))
      (setf hash (logand #xFFFFFFFF
                         (* (logxor hash (char-code (char text i))) 16777619))))
    (format nil "~8,'0X" hash)))

(defun tool-argument-error-diagnosis (schema args)
  "只读纯函数：返回 nil 或含错误码、字段、可读文本、期望类型、可复制修正示例与稳定指纹的列表，不写盘、不累计样本。"
  (multiple-value-bind (err code field) (tool-argument-check schema args nil)
    (when err
      (let* ((tool (if (and (boundp '*current-tool-input-name*)
                            (symbol-value '*current-tool-input-name*))
                       (princ-to-string (symbol-value '*current-tool-input-name*))
                       "<unknown>"))
             (spec (tool-argument-field-spec schema field))
             (expected (and (hash-table-p spec) (jget spec "type")))
             (hint (tool-argument-fix-example schema field code)))
        (list :tool tool :reason-code code :field field :message err
              :expected-type expected
              :hint hint
              :fingerprint (tool-argument-hint-fingerprint tool code field hint))))))

(defun tool-argument-retry-advice (code)
  "纯函数：按诊断错误码给出一条重试建议，未知错误码回退通用建议。"
  (cond ((member code '("missing_field" "null_required") :test #'equal)
         "补齐或替换该必填字段后，用最小参数重试一次")
        ((equal code "enum_mismatch")
         "改用允许取值之一后重试一次")
        ((equal code "type_mismatch")
         "按期望类型改写字段值后重试一次")
        (t "修正该字段后重试一次")))

(defun tool-argument-retry-draft (diagnosis)
  "只读纯函数：以 tool-argument-error-diagnosis 的输出为输入，生成含工具名、字段、期望类型、修正值占位与稳定指纹的重试草案；无诊断时返回 nil，不写盘、不改执行路径。"
  (when (and (listp diagnosis)
             (getf diagnosis :reason-code)
             (getf diagnosis :field))
    (let* ((tool (or (getf diagnosis :tool) "<unknown>"))
           (code (getf diagnosis :reason-code))
           (field (getf diagnosis :field))
           (expected (getf diagnosis :expected-type))
           (hint (or (getf diagnosis :hint)
                     (format nil "~A: <按 schema 填写>" field))))
      (list :tool tool
            :field field
            :reason-code code
            :expected-type expected
            :draft hint
            :retry-advice (tool-argument-retry-advice code)
            :fingerprint (tool-argument-hint-fingerprint
                          tool code field (format nil "~A|~A" hint (or expected "")))))))

(defun tool-argument-retry-draft-self-check ()
  "只读探针：对缺失必填、枚举越界、类型不匹配三类诊断各生成一条重试草案，断言工具名、字段、草案与指纹稳定；不写盘、不改失败快照。"
  (let* ((props (jobj))
         (schema (jobj "type" "object"))
         (mode-spec (jobj "type" "string"))
         (failures nil))
    (setf (gethash "filePath" props) (jobj "type" "string"))
    (setf (gethash "enum" mode-spec) (vector "read" "write"))
    (setf (gethash "mode" props) mode-spec)
    (setf (gethash "required" schema) (list "filePath"))
    (setf (gethash "properties" schema) props)
    (flet ((probe (name want-code want-field args)
             (let* ((diagnosis (tool-argument-error-diagnosis schema args))
                    (draft (tool-argument-retry-draft diagnosis))
                    (again (tool-argument-retry-draft
                            (tool-argument-error-diagnosis schema args))))
               (unless (and draft
                            (equal (getf draft :reason-code) want-code)
                            (equal (getf draft :field) want-field)
                            (stringp (getf draft :draft))
                            (> (length (getf draft :draft)) 0)
                            (stringp (getf draft :retry-advice))
                            (equal (getf draft :fingerprint)
                                   (getf again :fingerprint)))
                 (push (format nil "~A: 草案缺失、字段不符或指纹不稳定，实际 ~A"
                               name draft)
                       failures)))))
      (probe "missing-field" "missing_field" "filePath" (jobj))
      (let ((args (jobj)))
        (setf (gethash "filePath" args) "a.txt")
        (setf (gethash "mode" args) "append")
        (probe "enum-mismatch" "enum_mismatch" "mode" args))
      (let ((args (jobj)))
        (setf (gethash "filePath" args) 42)
        (probe "type-mismatch" "type_mismatch" "filePath" args)))
    (values (- 3 (length failures)) (nreverse failures))))

(defun tool-argument-shadow-first-allowed (allowed)
  "纯函数：从枚举允许值中取首个可用值，兼容列表与向量，缺失时返回 nil。"
  (cond ((and (vectorp allowed) (> (length allowed) 0)) (aref allowed 0))
        ((consp allowed) (first allowed))
        (t nil)))

(defun tool-argument-shadow-placeholder (expected)
  "纯函数：按期望类型生成影子补丁占位值，未知类型回退为字符串占位。"
  (cond ((equal expected "string") "shadow-ok")
        ((equal expected "integer") 1)
        ((equal expected "number") 1)
        ((equal expected "boolean") t)
        ((equal expected "array") (vector))
        ((equal expected "object") (jobj))
        (t "shadow-ok")))

(defun tool-argument-shadow-replay (schema args draft)
  "只读纯函数：把重试草案应用到影子参数副本并以桩校验执行一次，返回错误码前后、期望实际、零真实调用计数与稳定指纹；不改原 args 与 *tool-failure-snapshots*。"
  (when (and (hash-table-p schema) (hash-table-p args) (listp draft)
             (getf draft :field) (getf draft :reason-code))
    (let* ((field (getf draft :field))
           (code (getf draft :reason-code))
           (spec (tool-argument-field-spec schema field))
           (allowed (and (hash-table-p spec) (tool-arg-allowed-enum-values spec)))
           (patched (make-hash-table :test #'equal)))
      (maphash (lambda (k v) (setf (gethash k patched) v)) args)
      (setf (gethash field patched)
            (if (and (equal code "enum_mismatch") allowed)
                (or (tool-argument-shadow-first-allowed allowed) "shadow-ok")
                (tool-argument-shadow-placeholder
                 (or (getf draft :expected-type)
                     (and (hash-table-p spec) (jget spec "type"))))))
      (multiple-value-bind (before before-code) (tool-argument-check schema args nil)
        (multiple-value-bind (after after-code) (tool-argument-check schema patched nil)
          (list :tool (or (getf draft :tool) "<unknown>")
                :field field
                :before-code before-code
                :after-code after-code
                :expected "after-code=nil"
                :actual (or after-code "nil")
                :ok (and before (null after))
                :real-calls 0
                :fingerprint (tool-argument-hint-fingerprint
                              (or (getf draft :tool) "<unknown>")
                              (format nil "~A>~A" before-code (or after-code "nil"))
                              field
                              (princ-to-string (getf draft :fingerprint)))))))))

(defun tool-argument-retry-admission-gate (previous current)
  "只读纯函数：以两轮影子预演回执为输入，仅当两轮均 :ok、真实调用计数为零且指纹一致时放行草案，否则给出回退建议与指纹差；不写盘、不改执行路径与 *tool-failure-snapshots*。"
  (flet ((receipt-fp (r) (and (listp r) (getf r :fingerprint))))
    (let* ((prev-fp (receipt-fp previous))
           (cur-fp (receipt-fp current))
           (stable (and prev-fp cur-fp (equal prev-fp cur-fp)))
           (both-ok (and (listp previous) (listp current)
                         (getf previous :ok) (getf current :ok)
                         (zerop (or (getf previous :real-calls) 0))
                         (zerop (or (getf current :real-calls) 0))))
           (admitted (and both-ok stable)))
      (list :admitted admitted
            :reason (cond (admitted "两轮影子预演一致，可放行草案")
                          ((not both-ok) "预演未通过或真实调用计数非零，拒绝放行")
                          (t "指纹漂移，拒绝放行"))
            :previous-fingerprint prev-fp
            :current-fingerprint cur-fp
            :fingerprint-delta (format nil "~A->~A" (or prev-fp "nil") (or cur-fp "nil"))
            :rollback-advice (unless admitted
                               "保持原错误返回，删除草案并人工复核后重跑两轮预演")
            :fingerprint (tool-argument-hint-fingerprint
                          (or (and (listp current) (getf current :tool)) "<unknown>")
                          (format nil "admission>~A" (if admitted "admit" "reject"))
                          (or (and (listp current) (getf current :field)) "<field>")
                          (format nil "~A|~A" (or prev-fp "nil") (or cur-fp "nil")))))))

(defun tool-argument-shadow-replay-self-check ()
  "只读探针：对缺失必填、枚举越界、类型不匹配三条草案各影子预演一次，断言补丁后错误码消失、真实调用计数为零且指纹稳定；不写盘、不改失败快照。"
  (let* ((props (jobj))
         (schema (jobj "type" "object"))
         (mode-spec (jobj "type" "string"))
         (failures nil))
    (setf (gethash "filePath" props) (jobj "type" "string"))
    (setf (gethash "enum" mode-spec) (vector "read" "write"))
    (setf (gethash "mode" props) mode-spec)
    (setf (gethash "required" schema) (list "filePath"))
    (setf (gethash "properties" schema) props)
    (flet ((probe (name args)
             (let* ((draft (tool-argument-retry-draft
                            (tool-argument-error-diagnosis schema args)))
                    (first-replay (tool-argument-shadow-replay schema args draft))
                    (again (tool-argument-shadow-replay schema args draft))
                    (gate (tool-argument-retry-admission-gate
                           first-replay again)))
               (unless (and first-replay
                            (getf first-replay :ok)
                            (getf gate :admitted)
                            (null (getf first-replay :after-code))
                            (zerop (getf first-replay :real-calls))
                            (equal (getf first-replay :fingerprint)
                                   (getf again :fingerprint)))
                 (push (format nil "~A: 影子预演未通过或指纹漂移，实际 ~A"
                               name first-replay)
                       failures)))))
      (probe "missing-field" (jobj))
      (let ((args (jobj)))
        (setf (gethash "filePath" args) "a.txt")
        (setf (gethash "mode" args) "append")
        (probe "enum-mismatch" args))
      (let ((args (jobj)))
        (setf (gethash "filePath" args) 42)
        (probe "type-mismatch" args)))
    (values (- 3 (length failures)) (nreverse failures))))

(defun tool-argument-retry-admission-gate-self-check ()
  "只读探针：注入稳定与指纹漂移两组预演回执，断言仅稳定组放行且漂移组带回退建议与指纹差；不写盘、不改失败快照。"
  (let* ((props (jobj))
         (schema (jobj "type" "object"))
         (args (jobj))
         (failures nil))
    (setf (gethash "filePath" props) (jobj "type" "string"))
    (setf (gethash "required" schema) (list "filePath"))
    (setf (gethash "properties" schema) props)
    (let* ((draft (tool-argument-retry-draft
                   (tool-argument-error-diagnosis schema args)))
           (receipt (tool-argument-shadow-replay schema args draft))
           (stable (tool-argument-retry-admission-gate receipt receipt))
           (drifted-receipt (copy-list receipt)))
      (setf (getf drifted-receipt :fingerprint) "DEADBEEF")
      (let ((drifted (tool-argument-retry-admission-gate receipt drifted-receipt)))
        (unless (and (getf stable :admitted)
                     (stringp (getf stable :fingerprint))
                     (equal (getf stable :fingerprint)
                            (getf (tool-argument-retry-admission-gate
                                   receipt receipt)
                                  :fingerprint)))
          (push "stable: 稳定组未放行或指纹不稳定" failures))
        (unless (and (not (getf drifted :admitted))
                     (stringp (getf drifted :rollback-advice))
                     (stringp (getf drifted :fingerprint-delta)))
          (push "drift: 漂移组未拒绝或缺少回退建议" failures))))
    (values (- 2 (length failures)) (nreverse failures))))

(defun normalize-report-limit (limit &optional (default 10) (max 100))
  "把外部传入的报告条数归一为 [0, max] 的整数；数字字符串与浮点先取整，数字字符串容忍尾部空白，非数字或负数回退 default，纯函数便于自测。"
  (let ((n (cond ((integerp limit) limit)
                 ((and (stringp limit) (> (length limit) 0))
                  (multiple-value-bind (v pos)
                      (handler-case (parse-integer limit :junk-allowed t) (error () nil))
                    (and (integerp v) pos
                         (= 0 (length (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                   (subseq limit (min pos (length limit))))))
                         v)))
                 ((realp limit) (round limit))
                 (t nil))))
    (if (and (integerp n) (not (minusp n)))
        (min n max)
        (let ((d (if (and (integerp default) (not (minusp default)))
                     default
                     0)))
          (min d max)))))

(defvar *tool-failure-clusters* (make-hash-table :test 'equal)
  "工具失败簇计数表：簇键 -> (次数 . 代表样本)，只读报告复用。")

(defun tool-failure-code-text (value)
  "把错误码候选值归一为非空单行文本；空白串、不可打印值与超长文本一律压缩，纯函数便于自测。"
  (when value
    (let ((text (handler-case (princ-to-string value) (error () nil))))
      (when (stringp text)
        (let ((flat (string-trim '(#\Space #\Tab #\Newline #\Return)
                                 (substitute (code-char 32) (code-char 10) text))))
          (cond ((zerop (length flat)) nil)
                ((> (length flat) 60) (concatenate 'string (subseq flat 0 60) "..."))
                (t flat)))))))

(defun tool-failure-error-code (result)
  "从结构化工具结果中提取错误码，缺失、空白或非对象结果时返回 unknown，纯读取且恒返回非空字符串。"
  (if (hash-table-p result)
      (or (tool-failure-code-text (gethash "error_code" result))
          (tool-failure-code-text (gethash "code" result))
          (tool-failure-code-text (gethash "status" result))
          "unknown")
      "unknown"))

(defun tool-failure-sample-text (result)
  "把失败结果压成单行样本，纯函数便于自测。"
  (let* ((*print-length* 20)
         (*print-level* 5)
         (raw (or (and (hash-table-p result) (gethash "error" result))
                  "<无错误文本>"))
         (text (handler-case (princ-to-string raw) (error () "<不可打印>")))
         (flat (substitute (code-char 32) (code-char 10) text)))
    (if (> (length flat) 160)
        (concatenate 'string (subseq flat 0 160) "...")
        flat)))

(defun tool-failure-cluster-key (tool result)
  "生成失败簇键：工具名 + 错误码，纯函数便于自测。
错误码或工具名缺失时统一记为 unknown，避免簇键出现 NIL 或空字段导致聚簇分裂。"
  (let ((code (tool-failure-error-code result)))
    (format nil "~A|~A"
            (if (and (stringp tool) (> (length tool) 0)) tool "unknown")
            (if (and (stringp code) (> (length code) 0)) code "unknown"))))

(defun record-tool-failure-cluster (tool result)
  "记录一次失败簇并返回累计次数；仅写内存，不写盘。"
  (let* ((key (tool-failure-cluster-key tool result))
         (cell (gethash key *tool-failure-clusters*)))
    (if cell
        (progn (incf (car cell))
               (car cell))
        (progn (setf (gethash key *tool-failure-clusters*)
                     (cons 1 (tool-failure-sample-text result)))
               1))))

(defun tool-failure-cluster-report (&optional (limit 10))
  "返回按次数降序的失败簇 Top N，纯读取，不触发任何 handler。"
  (setf limit (normalize-report-limit limit 10))
  (let ((rows nil))
    (maphash (lambda (key cell)
               (push (jobj "cluster" key
                           "count" (car cell)
                           "sample" (cdr cell))
                     rows))
             *tool-failure-clusters*)
    (let ((sorted (sort rows
                (lambda (a b)
                  (let ((ca (jget a "count")) (cb (jget b "count")))
                    (if (= ca cb)
                        (string< (jget a "cluster") (jget b "cluster"))
                        (> ca cb)))))))
      (jobj "success" t
            "total" (length rows)
            "clusters" (if (> (length sorted) limit)
                           (subseq sorted 0 limit)
                           sorted)))))

(defun tool-failure-hypothesis-for-cluster (row)
  "对单个失败簇生成候选根因与验证步骤，纯函数便于自测且不写盘。"
  (let* ((cluster (or (and (hash-table-p row) (jget row "cluster")) "unknown|unknown"))
         (sample (or (and (hash-table-p row) (jget row "sample")) ""))
         (sep (position #\| cluster))
         (tool (if sep (subseq cluster 0 sep) cluster))
         (code (if sep (subseq cluster (1+ sep)) "unknown"))
         (cause (cond
                  ((search "缺少必填参数" sample) "参数缺失：核对 input_schema 必填项与模型输出字段名")
                  ((search "类型不匹配" sample) "类型漂移：检查别名归一与 schema 类型声明是否一致")
                  ((search "超时" sample) "外部调用超时：检查子进程登记与截断保全分支")
                  ((search "配额" sample) "配额耗尽：走长冷却并提示用户稍后重试")
                  (t "先按样本复现一次，再核对 handler 与 schema 契约"))))
    (jobj "cluster" cluster
          "tool" tool
          "error_code" code
          "count" (or (and (hash-table-p row) (jget row "count")) 0)
          "sample" sample
          "hypothesis" cause
          "verify" (format nil "用原始参数重放 ~A 一次，确认错误码与样本是否变化" tool))))

(defun tool-failure-hypothesis-report (&optional (limit 5))
  "把 Top N 失败簇映射为含证据与验证步骤的假设，纯读取输出，不写盘。"
  (setf limit (normalize-report-limit limit 5))
  (let ((rows nil))
    (dolist (row (jget (tool-failure-cluster-report limit) "clusters"))
      (push (tool-failure-hypothesis-for-cluster row) rows))
    (jobj "success" t
          "total" (length rows)
          "hypotheses" (nreverse rows))))

(defun tool-failure-minimal-args (tool)
  "按工具名返回最小合法参数样例，纯函数便于自测且不写盘；非字符串工具名回退到通用只读样例。"
  (cond ((not (stringp tool)) (jobj "filePath" "notes/roadmap.md"))
        ((string= tool "read_file") (jobj "filePath" "notes/roadmap.md"))
        ((string= tool "search_text") (jobj "filePath" "notes/roadmap.md" "searchText" "TODO"))
        ((string= tool "list_directory") (jobj "dirPath" "."))
        ((string= tool "write_file") (jobj "filePath" "notes/tmp-probe.md" "content" ""))
        (t (jobj "filePath" "notes/roadmap.md"))))

(defun tool-failure-recovery-card-for-cluster (row)
  "对单个失败簇生成恢复建议卡：动作、最小样例参数与理由，纯函数便于自测且不写盘。"
  (let* ((cluster (or (and (hash-table-p row) (jget row "cluster")) "unknown|unknown"))
         (sample (or (and (hash-table-p row) (jget row "sample")) ""))
         (sep (position #\| cluster))
         (tool (if sep (subseq cluster 0 sep) cluster))
         (code (if sep (subseq cluster (1+ sep)) "unknown"))
         (action (cond
                   ((search "缺少必填参数" sample) "retry-with-minimal-args")
                   ((search "类型不匹配" sample) "retry-after-alias-normalize")
                   ((search "配额" sample) "degrade-wait-long-cooldown")
                   ((search "超时" sample) "degrade-truncate-and-retry")
                   (t "retry-once-then-report"))))
    (jobj "cluster" cluster
          "tool" tool
          "error_code" code
          "count" (or (and (hash-table-p row) (jget row "count")) 0)
          "action" action
          "minimal_args" (tool-failure-minimal-args tool)
          "rationale" (format nil "按 ~A 错误码选择 ~A，先用最小合法参数重放确认契约" code action)
          "fallback" "再次失败则降级为只读诊断并提示用户补充输入")))

(defun tool-failure-recovery-card-report (&optional (limit 5))
  "把 Top N 失败簇映射为可执行恢复建议卡，纯读取输出，不写盘。"
  (setf limit (normalize-report-limit limit 5))
  (let ((cards nil))
    (dolist (row (jget (tool-failure-cluster-report limit) "clusters"))
      (push (tool-failure-recovery-card-for-cluster row) cards))
    (jobj "success" t
          "total" (length cards)
          "cards" (nreverse cards))))

(defvar *capability-gap-primitives*
  '(("glob" "按模式枚举文件" (("pattern" . "string")))
    ("diff" "比较文本差异" (("oldText" . "string")))
    ("git_status" "查询工作区状态" (("dirPath" . "string"))))
  "缺失能力候选表，供纯函数合成使用。")

(defun capability-gap-primitive-for (tool sample)
  "归一缺失能力原语，纯函数；无法识别时回退到工具名小写形式。"
  (let ((hay (format nil "~A ~A" (or tool "") (or sample ""))))
    (cond ((or (search "glob" hay :test #'char-equal) (search "通配" hay)) "glob")
          ((or (search "diff" hay :test #'char-equal) (search "差异" hay)) "diff")
          ((or (search "git" hay :test #'char-equal) (search "工作区" hay)) "git_status")
          ((and tool (plusp (length tool))) (string-downcase tool))
          (t nil))))

(defun capability-gap-missing-p (tool sample)
  "判断样本是否提示未注册或未实现能力，纯函数便于自测。"
  (let ((hay (format nil "~A ~A" (or tool "") (or sample ""))))
    (or (search "unknown" hay :test #'char-equal)
        (search "not_found" hay :test #'char-equal)
        (search "未注册" hay)
        (search "未实现" hay))))

(defun capability-gap-schema (primitive)
  "按候选原语生成最小 input_schema，纯函数。"
  (let ((cell (assoc primitive *capability-gap-primitives* :test #'string=)))
    (if (null cell)
        (jobj "type" "object" "properties" (jobj))
        (let ((props (jobj)))
          (dolist (pair (caddr cell))
            (setf (gethash (car pair) props) (jobj "type" (cdr pair))))
          (jobj "type" "object" "properties" props)))))

(defun capability-gap-candidates (clusters &optional (limit 10))
  "从失败簇合成候选原语、证据计数与最小 schema，纯函数不写盘。"
  (let ((table (make-hash-table :test 'equal)) (order nil))
    (dolist (row clusters)
      (when (hash-table-p row)
        (let* ((cluster (or (jget row "cluster") ""))
               (sep (position #\| cluster))
               (tool (if sep (subseq cluster 0 sep) cluster))
               (sample (or (jget row "sample") ""))
               (primitive (capability-gap-primitive-for tool sample)))
          (when (and primitive
                     (or (assoc primitive *capability-gap-primitives* :test #'string=)
                         (capability-gap-missing-p tool sample)))
            (let ((cell (gethash primitive table)))
              (if cell
                  (incf (car cell) (or (jget row "count") 1))
                  (progn
                    (setf (gethash primitive table)
                          (cons (or (jget row "count") 1) tool))
                    (push primitive order))))))))
    (let ((rows nil))
      (dolist (primitive order)
        (let* ((cell (gethash primitive table))
               (known (assoc primitive *capability-gap-primitives* :test #'string=)))
          (push (jobj "primitive" primitive
                      "description" (or (and known (second known)) "未注册能力，建议评估")
                      "evidence" (car cell)
                      "sample_tool" (cdr cell)
                      "minimal_input_schema" (capability-gap-schema primitive))
                rows)))
      (let ((sorted (sort rows (lambda (a b) (> (jget a "evidence") (jget b "evidence"))))))
        (if (> (length sorted) limit) (subseq sorted 0 limit) sorted)))))

(defun tool-capability-gap-report (&optional (limit 10))
  "只读合成缺失能力候选，返回原语、证据数与最小 schema。"
  (setf limit (normalize-report-limit limit 10))
  (let ((candidates (capability-gap-candidates
                     (jget (tool-failure-cluster-report limit) "clusters")
                     limit)))
    (jobj "success" t "total" (length candidates) "candidates" candidates)))

(register-tool
 "capability_gaps"
 "只读从工具失败簇合成缺失能力候选：原语、证据样本数与最小 input_schema；纯函数生成不写盘。"
 (jobj)
 '()
 (lambda (args)
   (declare (ignore args))
   (tool-capability-gap-report)))

(register-tool
 "tool_failure_recovery_cards"
 "只读把 Top 失败簇映射为恢复建议卡（动作、最小样例参数、理由与降级路径），纯函数生成且不写盘。"
 (jobj)
 '()
 (lambda (args)
   (declare (ignore args))
   (tool-failure-recovery-card-report)))

(defun normalize-tool-result (result)
  "统一工具返回值契约：含 error 时记录失败簇；缺 success 时补 success=false，避免上层把失败误判为成功。"
  (when (and (hash-table-p result)
             (nth-value 1 (gethash "error" result)))
    (record-tool-failure-cluster *current-tool-input-name* result)
    (unless (nth-value 1 (gethash "success" result))
      (setf (gethash "success" result) :false)))
  result)

(defun tool-result-field-set (result)
  "纯函数：抽取工具返回对象的顶层字段名并按字典序返回；非对象返回 NIL。"
  (when (hash-table-p result)
    (let ((names nil))
      (maphash (lambda (key value)
                 (declare (ignore value))
                 (when (stringp key) (push key names)))
               result)
      (sort names #'string<))))

(defun tool-result-field-list (value fallback)
  "纯函数：把数组形式入参归一化为字段名列表，非法或空时回退到默认样例。"
  (let ((items (cond ((vectorp value) (coerce value 'list))
                     ((listp value) value)
                     (t nil))))
    (if items
        (mapcar (lambda (item)
                  (handler-case (string item)
                    (error () (princ-to-string item))))
                items)
        fallback)))

(defun tool-result-field-drift (prev-fields cur-fields &key (prev-round 0) (cur-round 1))
  "纯函数：比较两版顶层字段集，返回新增字段、缺失字段与两侧轮次，不修改任何工具返回内容。"
  (let* ((prev (remove-duplicates (tool-result-field-list prev-fields nil) :test #'equal))
         (cur (remove-duplicates (tool-result-field-list cur-fields nil) :test #'equal))
         (added (sort (set-difference cur prev :test #'equal) #'string<))
         (missing (sort (set-difference prev cur :test #'equal) #'string<)))
    (jobj "success" t
          "changed" (and (or added missing) t)
          "added" added
          "missing" missing
          "prevRound" prev-round
          "curRound" cur-round)))

(register-tool
 "tool_result_field_drift"
 "只读比较同一工具两版返回的顶层字段集，打印新增与缺失字段名及两侧轮次；纯函数判定且不改 handler 返回内容。"
 (jobj)
 '()
 (lambda (args)
   (let ((prev (and (hash-table-p args) (jget args "prev_fields")))
         (cur (and (hash-table-p args) (jget args "cur_fields")))
         (prev-round (and (hash-table-p args) (jget args "prev_round")))
         (cur-round (and (hash-table-p args) (jget args "cur_round"))))
     (tool-result-field-drift
      (tool-result-field-list prev '("success" "content" "path"))
      (tool-result-field-list cur '("success" "content" "path" "encoding"))
      :prev-round (if (integerp prev-round) prev-round 0)
      :cur-round (if (integerp cur-round) cur-round 1)))))

(defvar *tool-side-effect-table*
  (let ((table (make-hash-table :test 'equal)))
    (dolist (pair '(("list_directory" . :read)
                    ("read_file" . :read)
                    ("search_text" . :read)
                    ("search_files" . :read)
                    ("get_file_info" . :read)
                    ("list_memories" . :read)
                    ("recall_memory" . :read)
                    ("search_memories" . :read)
                    ("list_capabilities" . :read)
                    ("validate_tool_plan" . :read)
                    ("tool_contract_matrix" . :read)
                    ("write_preview" . :read)
                    ("tool_input_type_stats" . :read)
                    ("tool_input_drift_hints" . :read)
                    ("tool_result_field_drift" . :read)
                    ("check_message_flow" . :read)
                    ("tool_alias_stats" . :read)
                    ("tool_failure_clusters" . :read)
                    ("tool_failure_hypotheses" . :read)
                    ("tool_failure_recovery_cards" . :read)
                    ("capability_gaps" . :read)
                    ("tool_call_budget_report" . :read)
                    ("read_cache_stats" . :read)
                    ("self_output_quality_report" . :read)
                    ("self_output_consistency_report" . :read)
                    ("symbol_reference_heat" . :read)
                    ("search_diagnostics" . :read)
                    ("cancel_budget_attribution" . :read)
                    ("cancel_budget_advice" . :read)
                    ("diagnostic_snapshot_drift" . :read)
                    ("self_check_registry" . :read)
                    ("tool_contract_assertion_drafts" . :read)
                    ("tool_args_normalize_preview" . :read)
                    ("tool_side_effect_gaps" . :read)
                    ("write_file" . :write)
                    ("append_file" . :write)
                    ("patch_file" . :write)
                    ("copy_file" . :write)
                    ("move_path" . :write)
                    ("delete_path" . :write)
                    ("save_memory" . :write)
                    ("delete_memory" . :write)
                    ("reload_lisp" . :write)
                    ("eval_lisp" . :external)
                    ("self_iteration" . :external)))
      (setf (gethash (car pair) table) (cdr pair)))
    table)
  "工具副作用分级表：read/write/external；未登记工具按 write 保守处理。")

(defvar *read-only-session* nil
  "为真时只放行 read 级工具，write/external 一律结构化拒绝；默认 nil 保持原行为。")

(defun tool-side-effect (name)
  "返回工具副作用级别，未知工具按 write 保守处理，纯函数便于自测。"
  (or (gethash name *tool-side-effect-table*) :write))

(defun tool-side-effect-unlisted-tools (&optional (limit 100))
  "只读：返回已注册但未在副作用表中显式声明的工具名，按字典序排序并截断，供补齐分级表。"
  (let ((names nil)
        (cap (normalize-report-limit limit 100 500)))
    (dolist (name *tool-names-order*)
      (when (and (gethash name *tool-registry*)
                 (not (nth-value 1 (gethash name *tool-side-effect-table*))))
        (push name names)))
    (let ((sorted (sort names #'string<)))
      (if (< cap (length sorted))
          (subseq sorted 0 cap)
          sorted))))

(defun tool-side-effect-registered-count ()
  "只读：统计当前注册表内的工具总数，供分级覆盖缺口报告复用。"
  (let ((total 0))
    (dolist (name *tool-names-order*)
      (when (gethash name *tool-registry*) (incf total)))
    total))

(defun tool-side-effect-gap-report (&optional (limit 100))
  "只读报告：输出副作用分级表的覆盖缺口工具清单与计数，不触发任何 handler。"
  (let* ((all (tool-side-effect-unlisted-tools 500))
         (cap (normalize-report-limit limit 100 500))
         (shown (if (< cap (length all)) (subseq all 0 cap) all)))
    (jobj "success" t
          "totalTools" (tool-side-effect-registered-count)
          "declared" (- (tool-side-effect-registered-count) (length all))
          "unlistedCount" (length all)
          "unlisted" shown)))

(register-tool
 "tool_side_effect_gaps"
 "只读列出已注册但未显式声明副作用级别的工具，辅助补齐只读会话分级表；不触发任何 handler。"
 (jobj "limit" (jobj "type" "integer" "description" "最多返回的缺口工具数，默认 100"))
 '()
 (lambda (args)
   (tool-side-effect-gap-report
    (and (hash-table-p args) (jget args "limit")))))

(defun tool-read-only-allowed-p (name)
  "只读会话是否允许调用该工具。"
  (eq (tool-side-effect name) :read))

(defun tool-side-effect-report ()
  "返回按级别分组的已注册工具清单，纯读取，不触发任何 handler。"
  (let ((read nil) (write nil) (external nil))
    (dolist (name *tool-names-order*)
      (when (gethash name *tool-registry*)
        (let ((level (tool-side-effect name)))
          (cond ((eq level :read) (push name read))
                ((eq level :external) (push name external))
                (t (push name write))))))
    (jobj "success" t
          "read" (nreverse read)
          "write" (nreverse write)
          "external" (nreverse external))))

(register-tool
 "tool_side_effect_report"
 "只读查询已注册工具的副作用分级（read/write/external），返回三类工具清单。只读会话前可先确认哪些调用会被拦截。"
 (jobj)
 '()
 (lambda (args)
   (declare (ignore args))
   (tool-side-effect-report)))

(register-tool
 "tool_failure_clusters"
 "只读查询按工具名与错误码聚类的失败簇 Top N，返回簇名、次数与代表样本；不触发任何写操作。"
 (jobj)
 '()
 (lambda (args)
   (declare (ignore args))
   (tool-failure-cluster-report)))

(register-tool
 "tool_failure_hypotheses"
 "只读把 Top 失败簇映射为候选根因与验证步骤并关联代表样本；纯函数生成，不写盘。"
 (jobj)
 '()
 (lambda (args)
   (declare (ignore args))
   (tool-failure-hypothesis-report)))

(defvar *tool-arg-alias-table*
  '(("filePath" . ("path" "filepath" "file_path"))
    ("dirPath" . ("dir" "dirpath" "dir_path" "directory"))
    ("source" . ("src"))
    ("destination" . ("dest" "dst")))
  "工具参数同义名表：规范名 -> 别名列表，供校验前归一使用。")

(defvar *tool-arg-alias-hits* (make-hash-table :test 'equal)
  "别名命中计数：别名 -> 次数，只供只读统计，不参与分派决策。")

(defun tool-schema-declares-key-p (schema key)
  "判断 schema 的 properties 是否声明了参数名，纯读取。"
  (let ((props (and (hash-table-p schema) (jget schema "properties"))))
    (and (hash-table-p props) (nth-value 1 (gethash key props)))))

(defun normalize-tool-arguments (schema args)
  "按同义名表把别名参数复制到规范名，返回 (values 新参数 命中别名)。
仅在 schema 声明规范名且未声明别名、规范名尚缺值时归一，不修改入参。"
  (if (not (hash-table-p args))
      (values args nil)
      (let ((copy (make-hash-table :test 'equal))
            (hits nil))
        (maphash (lambda (k v) (setf (gethash k copy) v)) args)
        (dolist (pair *tool-arg-alias-table*)
          (let ((canonical (car pair)))
            (when (tool-schema-declares-key-p schema canonical)
              (dolist (alias (cdr pair))
                (multiple-value-bind (val present) (gethash alias copy)
                  (when (and present
                             (not (tool-schema-declares-key-p schema alias))
                             (not (nth-value 1 (gethash canonical copy))))
                    (setf (gethash canonical copy) val)
                    (remhash alias copy)
                    (incf (gethash alias *tool-arg-alias-hits* 0))
                    (push alias hits)))))))
        (values copy (nreverse hits)))))

(defun tool-arg-alias-report ()
  "返回别名命中统计，纯只读，便于排查模型参数命名漂移。"
  (let ((out (jobj)))
    (maphash (lambda (k v) (setf (gethash k out) v)) *tool-arg-alias-hits*)
    (jobj "success" t "aliases" out)))

(register-tool
 "tool_alias_stats"
 "只读查询工具参数别名命中统计（如 path 归一为 filePath），用于发现模型参数命名漂移。"
 (jobj)
 '()
 (lambda (args)
   (declare (ignore args))
   (tool-arg-alias-report)))

(defun tool-argument-contract-self-check ()
  "表驱动只读探针：校验必填缺失、类型不匹配、别名归一与非对象类型判定四类样例。
返回 (values 通过数 失败描述列表)；不调用任何工具 handler，非对象样例只做类型判定不写盘。"
  (let* ((props (jobj))
         (schema (jobj "type" "object"))
         (failures nil))
    (setf (gethash "filePath" props) (jobj "type" "string" "description" "文件路径"))
    (setf (gethash "required" schema) (list "filePath"))
    (setf (gethash "properties" schema) props)
    (let ((cases
            (list
             (list "missing-required" t
                   (lambda () (validate-tool-arguments schema (jobj))))
             (list "type-mismatch" t
                   (lambda ()
                     (let ((args (jobj)))
                       (setf (gethash "filePath" args) 123)
                       (validate-tool-arguments schema args))))
             (list "alias-normalized" nil
                   (lambda ()
                     (let ((args (jobj)))
                       (setf (gethash "path" args) "x.txt")
                       (multiple-value-bind (normalized hits)
                           (normalize-tool-arguments schema args)
                         (declare (ignore hits))
                         (validate-tool-arguments schema normalized)))))
             (list "non-object-label" t
                   (lambda ()
                     (let ((label (tool-arg-json-type-label 42)))
                       (and (stringp label) (> (length label) 0))))))))
      (dolist (row cases)
        (destructuring-bind (name want-error thunk) row
          (let ((got (funcall thunk)))
            (if want-error
                (unless (and (stringp got) (> (length got) 0))
                  (push (format nil "~A: 期望错误字符串，实际 ~A" name got) failures))
                (when got
                  (push (format nil "~A: 期望通过，实际 ~A" name got) failures))))))
      (values (- (length cases) (length failures)) (nreverse failures)))))

(defvar *self-check-registry* (make-hash-table :test 'equal)
  "加载期自检结果登记表：自检名 -> (通过数 失败数 首条失败摘要)，仅写内存，供只读查询。")

(defun record-self-check-result (name passed failures)
  "记录一次加载期自检结果；失败摘要截断到 120 字符，任何异常都被吞掉，返回 passed。"
  (handler-case
      (let* ((key (if (and (stringp name) (> (length name) 0)) name "unknown"))
             (first (and (consp failures) (princ-to-string (car failures))))
             (summary (cond ((null first) nil)
                            ((> (length first) 120)
                             (concatenate 'string (subseq first 0 120) "..."))
                            (t first))))
        (setf (gethash key *self-check-registry*)
              (list (if (integerp passed) passed 0) (length failures) summary)))
    (error () nil))
  passed)

(defun self-check-registry-report ()
  "纯读取：汇总已登记自检的通过数与失败数，按失败数降序，便于一条命令定位加载期异常。"
  (let ((rows nil))
    (maphash (lambda (name cell)
               (push (jobj "name" name
                           "passed" (first cell)
                           "failed" (second cell)
                           "firstFailure" (third cell))
                     rows))
             *self-check-registry*)
    (jobj "success" t
          "total" (length rows)
          "checks" (sort rows (lambda (a b) (> (jget a "failed") (jget b "failed")))))))

(register-tool
 "self_check_registry"
 "只读返回加载期自检登记结果（通过数、失败数、首条失败摘要），不执行自检也不写盘。"
 (jobj)
 '()
 (lambda (args)
   (declare (ignore args))
   (self-check-registry-report)))

(defun tool-argument-diagnosis-self-check ()
  "只读探针：四类坏样例各返回固定 reason-code 与字段名，合法入参返回 nil；不写盘、不累计样本。"
  (let* ((props (jobj))
         (schema (jobj "type" "object"))
         (mode-spec (jobj "type" "string"))
         (failures nil))
    (setf (gethash "filePath" props) (jobj "type" "string"))
    (setf (gethash "enum" mode-spec) (vector "read" "write"))
    (setf (gethash "mode" props) mode-spec)
    (setf (gethash "required" schema) (list "filePath"))
    (setf (gethash "properties" schema) props)
    (flet ((check (name want-code want-field args)
             (let ((diag (tool-argument-error-diagnosis schema args)))
               (unless (and diag
                            (equal (getf diag :reason-code) want-code)
                            (equal (getf diag :field) want-field))
                 (push (format nil "~A: 预期 ~A/~A，实际 ~A"
                               name want-code want-field diag)
                       failures)))))
      (check "missing-field" "missing_field" "filePath" (jobj))
      (let ((args (jobj)))
        (setf (gethash "filePath" args) :null)
        (check "null-required" "null_required" "filePath" args))
      (let ((args (jobj)))
        (setf (gethash "filePath" args) "a.txt")
        (setf (gethash "mode" args) "append")
        (check "enum-mismatch" "enum_mismatch" "mode" args))
      (let ((args (jobj)))
        (setf (gethash "filePath" args) 42)
        (check "type-mismatch" "type_mismatch" "filePath" args))
      (let ((args (jobj)))
        (setf (gethash "filePath" args) "a.txt")
        (setf (gethash "mode" args) "read")
        (when (tool-argument-error-diagnosis schema args)
          (push "legal-args: 预期 nil，实际返回诊断" failures)))
      (let ((args (jobj)))
        (setf (gethash "filePath" args) "a.txt")
        (setf (gethash "mode" args) :null)
        (when (tool-argument-error-diagnosis schema args)
          (push "optional-null: 预期 nil，实际返回诊断" failures)))
      (values (- 6 (length failures)) (nreverse failures)))))

(multiple-value-bind (passed failures) (tool-argument-diagnosis-self-check)
  (record-self-check-result "tool-argument-diagnosis" passed failures)
  (when failures
    (format *error-output* "~&[入参诊断探针] 通过 ~D 项，失败 ~D 项：~%~{  - ~A~%~}"
            passed (length failures) failures)))

(multiple-value-bind (passed failures) (tool-argument-retry-draft-self-check)
  (record-self-check-result "tool-argument-retry-draft" passed failures)
  (when failures
    (format *error-output* "~&[自愈重试草案探针] 通过 ~D 项，失败 ~D 项：~%~{  - ~A~%~}"
            passed (length failures) failures)))

(multiple-value-bind (passed failures) (tool-argument-shadow-replay-self-check)
  (record-self-check-result "tool-argument-shadow-replay" passed failures)
  (when failures
    (format *error-output* "~&[影子重试预演探针] 通过 ~D 项，失败 ~D 项：~%~{  - ~A~%~}"
            passed (length failures) failures)))

(multiple-value-bind (passed failures) (tool-argument-retry-admission-gate-self-check)
  (record-self-check-result "tool-argument-retry-admission-gate" passed failures)
  (when failures
    (format *error-output* "~&[重试采纳门禁探针] 通过 ~D 项，失败 ~D 项：~%~{  - ~A~%~}"
            passed (length failures) failures)))

(multiple-value-bind (passed failures) (tool-argument-contract-self-check)
  (record-self-check-result "tool-argument-contract" passed failures)
  (when failures
    (format *error-output* "~&[工具入参契约探针] 通过 ~D 项，失败 ~D 项：~%~{  - ~A~%~}"
            passed (length failures) failures)))

(defun suggest-similar-tool-name (name)
  "纯函数：为拼错的工具名找共同前缀最长的已注册工具名，前缀不足 3 字符时返回 nil。"
  (when (and (stringp name) (> (length name) 0))
    (let ((lower (string-downcase name))
          (best nil)
          (best-prefix 0))
      (dolist (candidate *tool-names-order*)
        (when (and (stringp candidate) (> (length candidate) 0))
          (let* ((cl (string-downcase candidate))
                 (limit (min (length lower) (length cl)))
                 (i 0))
            (loop while (and (< i limit) (char= (char lower i) (char cl i)))
                  do (incf i))
            (when (> i best-prefix)
              (setf best-prefix i best candidate)))))
      (and (>= best-prefix 3) best))))

(defvar *tool-failure-snapshots* nil
  "只读环形缓冲：最近若干次工具失败现场（新建在前，最多 *tool-failure-snapshot-limit* 条）。")

(defparameter *tool-failure-snapshot-limit* 32)

(defun tool-failure-trend-by-tool (&optional (limit 5))
  "只读纯函数：按工具名聚合 *tool-failure-snapshots* 的失败次数与最近轮次，返回降序前 limit 行与稳定指纹，不写盘、不改快照。"
  (let ((table (make-hash-table :test #'equal))
        (rows nil))
    (dolist (item *tool-failure-snapshots*)
      (let* ((tool (or (getf item :tool) "<unknown>"))
             (turn (let ((raw (getf item :turn)))
                     (if (integerp raw) raw 0)))
             (cell (gethash tool table)))
        (if cell
            (progn (incf (car cell))
                   (setf (cdr cell) (max (cdr cell) turn)))
            (setf (gethash tool table) (cons 1 turn)))))
    (maphash (lambda (tool cell)
               (push (list :tool tool :count (car cell) :latest-turn (cdr cell)) rows))
             table)
    (setf rows (stable-sort rows
                            (lambda (a b)
                              (let ((ca (getf a :count))
                                    (cb (getf b :count)))
                                (if (= ca cb)
                                    (let ((ta (getf a :latest-turn))
                                          (tb (getf b :latest-turn)))
                                      (if (= ta tb)
                                          (string< (princ-to-string (getf a :tool))
                                                   (princ-to-string (getf b :tool)))
                                          (> ta tb)))
                                    (> ca cb))))))
    (let* ((top (if (and (integerp limit) (> limit 0))
                    (subseq rows 0 (min limit (length rows)))
                    rows))
           (text (with-output-to-string (out)
                   (dolist (row top)
                     (format out "~A:~D@~D|" (getf row :tool) (getf row :count)
                             (getf row :latest-turn))))))
      (list :rows top
            :fingerprint (tool-argument-hint-fingerprint
                          "tool-failure-trend" "aggregate" (length top) text)))))

(register-tool
 "tool_failure_trend"
 "只读返回按工具名聚合的失败次数与最近轮次前若干行及稳定指纹，不写盘、不改快照。"
 (jobj)
 '()
 (lambda (args)
   (declare (ignore args))
   (tool-failure-trend-by-tool)))

(defun tool-failure-trend-row-field (row key)
  "只读取行字段：兼容 plist 与 JSON 哈希表，缺失时返回 nil。"
  (cond ((hash-table-p row) (ignore-errors (jget row key)))
        ((listp row) (getf row (intern key :keyword)))
        (t nil)))

(defun tool-failure-trend-delta (previous current)
  "只读纯函数：比较相邻两轮逐工具失败次数，仅返回次数上升的工具、增量与建议动作及稳定指纹；不改入参与 *tool-failure-snapshots*。"
  (let ((table (make-hash-table :test #'equal))
        (rows nil))
    (dolist (row (and (listp previous) previous))
      (let ((tool (princ-to-string
                   (or (tool-failure-trend-row-field row "tool") "<unknown>")))
            (count (let ((n (tool-failure-trend-row-field row "count")))
                     (if (integerp n) n 0))))
        (setf (gethash tool table) (max (gethash tool table 0) count))))
    (dolist (row (and (listp current) current))
      (let* ((tool (princ-to-string
                    (or (tool-failure-trend-row-field row "tool") "<unknown>")))
             (count (let ((n (tool-failure-trend-row-field row "count")))
                      (if (integerp n) n 0)))
             (before (gethash tool table 0))
             (delta (- count before)))
        (when (> delta 0)
          (push (list :tool tool :previous before :current count :delta delta
                      :latest-turn (tool-failure-trend-row-field row "latest-turn")
                      :action "复查该工具最近失败现场并优先修正参数校验")
                rows))))
    (setf rows (stable-sort rows
                            (lambda (a b)
                              (let ((da (getf a :delta))
                                    (db (getf b :delta)))
                                (if (= da db)
                                    (string< (getf a :tool) (getf b :tool))
                                    (> da db))))))
    (let ((text (with-output-to-string (out)
                  (dolist (row rows)
                    (format out "~A:+~D|" (getf row :tool) (getf row :delta))))))
      (list :rows rows
            :rising-count (length rows)
            :fingerprint (tool-argument-hint-fingerprint
                          "tool-failure-trend-delta" "compare" (length rows) text)))))

(register-tool
 "tool_failure_trend_delta"
 "只读比较相邻两轮失败趋势窗口，仅列出次数上升的工具、增量与建议动作及稳定指纹；不写盘、不改快照。"
 (jobj)
 '()
 (lambda (args)
   (let ((prev (ignore-errors (jget args "previous")))
         (cur (ignore-errors (jget args "current"))))
     (tool-failure-trend-delta (and (listp prev) prev)
                               (and (listp cur) cur)))))

(defun tool-failure-trend-fix-order (rows)
  "只读纯函数：把跨轮预警的上升工具按增量降序编排为修复顺序，逐项附最小复核命令与稳定指纹；不改入参、*tool-failure-snapshots* 与工具执行路径。"
  (let ((ordered nil))
    (dolist (row (and (listp rows) rows))
      (let ((delta (tool-failure-trend-row-field row "delta")))
        (when (and (realp delta) (plusp delta))
          (let* ((tool (princ-to-string
                        (or (tool-failure-trend-row-field row "tool")
                            "<unknown>")))
                 (latest (tool-failure-trend-row-field row "latest-turn")))
            (push (list :tool tool
                        :delta delta
                        :latest-turn latest
                        :previous (tool-failure-trend-row-field row "previous")
                        :current (tool-failure-trend-row-field row "current")
                        :review-command
                        (format nil "tool_failure_trend_delta -> tool_failure_snapshots_by_code ~A"
                                tool))
                  ordered)))))
    (setf ordered
          (stable-sort ordered
                       (lambda (a b)
                         (let ((da (getf a :delta))
                               (db (getf b :delta)))
                           (if (= da db)
                               (string< (getf a :tool) (getf b :tool))
                               (> da db))))))
    (let ((text (with-output-to-string (out)
                  (dolist (row ordered)
                    (format out "~A:+~A@~A|"
                            (getf row :tool)
                            (getf row :delta)
                            (or (getf row :latest-turn) "nil"))))))
      (list :rows ordered
            :order-count (length ordered)
            :fingerprint (tool-argument-hint-fingerprint
                          "tool-failure-trend-fix-order" "order"
                          (length ordered) text)))))

(register-tool
 "tool_failure_trend_fix_order"
 "只读查询：接收跨轮预警行，按增量降序返回仅上升工具的修复顺序、最小复核命令与稳定指纹；不写盘、不改快照。"
 (jobj)
 '()
 (lambda (args)
   (let ((raw (ignore-errors (jget args "rows"))))
     (tool-failure-trend-fix-order
      (cond ((listp raw) raw)
            ((vectorp raw) (coerce raw 'list))
            (t nil))))))

(defun tool-arg-summary (args &key (limit 200))
  "纯函数：把入参摘要为单行字符串并截断，避免快照膨胀或抛异常。"
  (handler-case
      (let ((parts nil))
        (when (hash-table-p args)
          (maphash (lambda (k v)
                     (push (format nil "~A=~A" k v) parts))
                   args))
        (let ((text (format nil "~{~A~^, ~}" (nreverse parts))))
          (if (> (length text) limit)
              (concatenate 'string (subseq text 0 limit) "...")
              text)))
    (error () "")))

(defun record-tool-failure-snapshot (name error-code field args)
  "只读记录：把一次工具失败现场压入环形缓冲，永不抛异常。"
  (handler-case
      (let ((turn (or (and (boundp '*current-turn-index*)
                           (symbol-value '*current-turn-index*))
                      (incf *tool-failure-snapshot-seq*))))
        (push (list :tool name
                    :error-code error-code
                    :field field
                    :args (tool-arg-summary args)
                    :turn turn)
              *tool-failure-snapshots*)
        (when (> (length *tool-failure-snapshots*) *tool-failure-snapshot-limit*)
          (setf *tool-failure-snapshots*
                (subseq *tool-failure-snapshots* 0 *tool-failure-snapshot-limit*)))
        nil)
    (error () nil)))

(defvar *tool-failure-snapshot-seq* 0
  "失败快照环形缓冲写满后仍单调递增的兜底轮次，避免先后顺序被截断抹平。")

(defun tool-failure-snapshots-by-code (&optional error-code)
  "只读查询：返回按错误码过滤的失败现场副本；error-code 为 nil 时返回全部。"
  (let ((items (if error-code
                   (remove-if-not (lambda (item)
                                    (equal (getf item :error-code) error-code))
                                  *tool-failure-snapshots*)
                   *tool-failure-snapshots*)))
    (mapcar #'copy-list (copy-list items))))

(defun tool-failure-snapshot-combo-report (&key (limit 10))
  "纯函数：按工具名×错误码聚合 *tool-failure-snapshots*，返回次数降序的只读报告，
含次数、首现与最近轮次、入参样例；不修改快照环，limit 非正整数时返回全部。"
  (let ((table (make-hash-table :test #'equal))
        (order nil))
    (dolist (item *tool-failure-snapshots*)
      (let* ((tool (getf item :tool))
             (code (getf item :error-code))
             (turn (getf item :turn))
             (key (list tool code))
             (entry (gethash key table)))
        (unless entry
          (setf entry (list :tool tool :error-code code :count 0
                            :turns nil :sample-args (getf item :args))
                (gethash key table) entry)
          (push key order))
        (incf (getf entry :count))
        (when (numberp turn)
          (push turn (getf entry :turns)))))
    (let ((rows (mapcar (lambda (key)
                          (let* ((entry (gethash key table))
                                 (turns (getf entry :turns)))
                            (list :tool (getf entry :tool)
                                  :error-code (getf entry :error-code)
                                  :count (getf entry :count)
                                  :first-turn (and turns (reduce #'min turns))
                                  :last-turn (and turns (reduce #'max turns))
                                  :sample-args (getf entry :sample-args))))
                        order)))
      (setf rows
            (sort rows
                  (lambda (a b)
                    (let ((ca (getf a :count))
                          (cb (getf b :count)))
                      (if (/= ca cb)
                          (> ca cb)
                          (string< (format nil "~A/~A" (getf a :tool) (getf a :error-code))
                                   (format nil "~A/~A" (getf b :tool) (getf b :error-code))))))))
      (when (and (integerp limit) (> limit 0) (> (length rows) limit))
        (setf rows (subseq rows 0 limit)))
      (mapcar #'copy-list rows))))

(defun execute-tool (name args)
  "根据工具名称分派执行，先按 input-schema 校验参数，再返回字符串或可 JSON 序列化的结构。"
  (let* ((t-entry (gethash name *tool-registry*))
         (safe-args (or args (jobj))))
    (cond
      ((null t-entry)
       (let* ((*current-tool-input-name* name)
              (hint (suggest-similar-tool-name name)))
         (record-tool-failure-snapshot name "unknown_tool" nil safe-args)
         (normalize-tool-result
          (jobj "success" :false
                "error_code" "unknown_tool"
                "error" (if hint
                            (format nil "未知工具: ~A（是否想用 ~A?）" name hint)
                            (format nil "未知工具: ~A" name))))))
      ((and *read-only-session* (not (tool-read-only-allowed-p name)))
       (let ((level (tool-side-effect name)))
         (record-tool-failure-snapshot name "read_only_blocked" nil safe-args)
         (normalize-tool-result
          (jobj "success" :false
                "error_code" "read_only_blocked"
                "error" (format nil "只读会话禁止 ~A 类工具 ~A"
                                (string-downcase (symbol-name level)) name)
                "sideEffect" (string-downcase (symbol-name level))
                "readOnly" t))))
      (t
       (let* ((*current-tool-input-name* name)
              (schema (registered-tool-input-schema t-entry))
              (normalized (multiple-value-bind (args-normalized hits)
                              (normalize-tool-arguments schema safe-args)
                            (declare (ignore hits))
                            args-normalized))
              (validation (multiple-value-list
                           (tool-argument-check schema normalized t)))
              (err (first validation))
              (reason-code (second validation))
              (bad-field (third validation)))
         (if err
             (progn
               (record-tool-failure-snapshot name (or reason-code "invalid_arguments")
                                             bad-field safe-args)
               (normalize-tool-result
                (jobj "success" :false
                      "error" err
                      "error_code" (or reason-code "invalid_arguments")
                      "field" bad-field)))
             (handler-case
                 (normalize-tool-result
                  (funcall (registered-tool-handler t-entry) normalized))
               (error (e)
                 (progn
                   (record-tool-failure-snapshot name "tool_exception" nil safe-args)
                   (normalize-tool-result
                    (jobj "success" :false
                          "error_code" "tool_exception"
                          "error" (format nil "工具 ~A 执行异常: ~A" name e))))))))))))

(defun prop-spec (type description &key enum)
  "辅助构造 JSON Schema 属性定义。"
  (let ((ht (jobj "type" type "description" description)))
    (when enum
      (setf (jget ht "enum") enum))
    ht))

(defun split-combo-step-names (text)
  "把逗号分隔的工具名串拆成去空白名字列表，空串返回 nil。"
  (let ((names nil) (start 0) (len (length text)))
    (flet ((flush (end)
             (let ((trimmed (trim-whitespace (subseq text start end))))
               (when (> (length trimmed) 0)
                 (push trimmed names)))))
      (loop for i from 0 below len
            when (find (char text i) ",，;；")
              do (flush i)
                 (setf start (1+ i)))
      (flush len))
    (nreverse names)))

(defun validate-tool-plan (step-names)
  "校验工具组合计划，返回可执行、未知、重复三个列表，纯函数便于自检；兼容向量与列表输入。"
  (let ((names (cond ((vectorp step-names) (coerce step-names 'list))
                     ((listp step-names) step-names)
                     (t nil)))
        (ok nil) (unknown nil) (dups nil) (seen nil))
    (dolist (name names)
      (cond
        ((gethash name *tool-registry*)
         (when (member name seen :test #'string=)
           (push name dups))
         (push name seen)
         (push name ok))
        (t (push name unknown))))
    (values (nreverse ok) (nreverse unknown) (nreverse dups))))

(register-tool
 "validate_tool_plan"
 "执行前校验一组工具调用计划（逗号分隔的工具名），返回可执行顺序、未知工具与重复项。用于组合调用前发现拼写错误，减少无效往返。"
 (jobj "steps" (prop-spec "string" "逗号分隔的工具名序列，例如 read_file,search_text,patch_file"))
 '("steps")
 (lambda (args)
   (let ((raw (jget args "steps")))
     (cond
       ((not (stringp raw))
        (jobj "success" :false "error" "steps 必须是逗号分隔的工具名字符串"))
       (t
        (let ((names (split-combo-step-names raw)))
          (if (null names)
              (jobj "success" :false "error" "steps 不能为空")
              (multiple-value-bind (ok unknown dups)
                  (validate-tool-plan names)
                (jobj "success" (if (null unknown) t :false)
                      "planned" ok
                      "unknown" unknown
                      "duplicated" dups
                      "message" (format nil "共 ~D 步，未知 ~D 个，重复 ~D 个"
                                        (length names) (length unknown) (length dups)))))))))))

;;; ── 注册核心文件读写工具 ─────────────────────────────

(register-tool
 "list_directory"
 "列出指定目录下的所有文件和子目录。返回文件名、路径、大小、类型等信息。在操作任何文件之前，先用此工具了解目录结构。"
 (jobj "dirPath" (prop-spec "string" "要列出的目录路径（绝对路径或相对路径），默认为当前工作目录 '.'")
       "recursive" (prop-spec "boolean" "是否递归列出子目录的内容，默认为 false")
       "maxDepth" (prop-spec "number" "最大递归深度，可选。推荐：查看项目结构时用 2~3。"))
 '("dirPath")
 (lambda (args)
   (let ((md (jget args "maxDepth")))
     (cond
       ((and md (not (eq md :null)) (not (realp md)))
        (jobj "success" :false
              "error" (format nil "maxDepth 必须是数字，收到: ~A" md)))
       ((and (realp md) (< md 0))
        (jobj "success" :false
              "error" (format nil "maxDepth 不能为负数，收到: ~A" md)))
       ((let ((dir (jget args "dirPath")))
          (and (stringp dir)
               (string= "" (string-trim '(#\Space #\Tab #\Newline #\Return) dir))))
        (jobj "success" :false
              "error" "dirPath 不能为空白字符串，请提供有效目录路径"))
       (t
        (list-directory-entries
         (or (jget args "dirPath") ".")
         :recursive (jtrue-p (jget args "recursive"))
         :max-depth (if (realp md) (floor md) nil)))))))

;;; ── 只读工具结果缓存（路径 + mtime，命中复用，未命中实读）──────
(defvar *read-file-cache* (make-hash-table :test 'equal)
  "只读缓存：key = 归一化路径，value = (mtime . 文本)。mtime 变化即视为失效。")

(defvar *read-file-cache-savings* (make-hash-table :test 'equal)
  "只读缓存收益看板：路径 -> (命中次数 . 估算节省字符数)。")

(defun read-cache-record-hit (key saved-chars)
  "记录函数：累加某路径的缓存命中次数与估算节省字符数，不做任何写盘。"
  (let ((entry (gethash key *read-file-cache-savings*)))
    (setf (gethash key *read-file-cache-savings*)
          (if entry
              (cons (1+ (car entry)) (+ (cdr entry) saved-chars))
              (cons 1 saved-chars)))))

(defun read-cache-top-paths-json (&optional (limit 5))
  "纯函数：按节省字符数降序返回 Top N 路径的缓存收益，供只读报表使用；limit 非法时回退默认值。"
  (let ((rows '())
        (limit (normalize-report-limit limit 5 100)))
    (maphash (lambda (k v) (push (list k (car v) (cdr v)) rows))
             *read-file-cache-savings*)
    (let ((sorted (sort rows (lambda (a b) (> (third a) (third b))))))
      (loop for (k hits saved) in sorted
            for i from 1 to limit
            collect (jobj "path" (format nil "~A" k)
                          "hits" hits
                          "savedChars" saved)))))

(defun read-cache-board-self-check ()
  "纯函数式自检：临时绑定收益表为合成数据，验证 Top5 排序与截断后自动恢复，不污染真实统计。"
  (let ((*read-file-cache-savings* (make-hash-table :test 'equal)))
    (setf (gethash "a" *read-file-cache-savings*) (cons 1 10)
          (gethash "b" *read-file-cache-savings*) (cons 3 300)
          (gethash "c" *read-file-cache-savings*) (cons 2 50))
    (let* ((top (read-cache-top-paths-json 2))
           (s1 (format nil "~A" (first top)))
           (s2 (format nil "~A" (second top))))
      (if (and (= (length top) 2)
               (search "300" s1)
               (search "50" s2))
          (values t nil)
          (values nil (format nil "期望第一行含 300、第二行含 50，实际 ~S" top))))))

(defun read-cache-board-self-check-label ()
  "把自检结果压缩成单行标签，供 read_cache_stats 字段直接展示。"
  (multiple-value-bind (ok why) (read-cache-board-self-check)
    (if ok "ok" (format nil "fail: ~A" why))))

(defvar *read-file-cache-hits* 0
  "只读缓存命中次数，供后续只读查询出口统计；不改变工具返回结构。")

(defvar *read-file-cache-misses* 0
  "只读缓存首次未命中次数：该路径此前从未缓存过。")

(defvar *read-file-cache-stales* 0
  "只读缓存失效次数：路径已缓存但文件 mtime 变化，本次改为实读。")

(defun read-cache-hit-rate-label (hits misses)
  "纯函数：把命中与未命中次数折算成百分比标签；总数为零时返回 n/a，避免除零。"
  (let ((total (+ hits misses)))
    (if (zerop total)
        "n/a"
        (format nil "~,1F%" (* 100.0 (/ hits total))))))

(register-tool
 "read_cache_stats"
 "只读返回只读文件缓存累计命中次数，用于观测缓存收益；不触发任何文件读取或写操作。"
 (jobj)
 '()
 (lambda (args)
   (declare (ignore args))
   (jobj "success" t "cacheHits" *read-file-cache-hits*
                       "cacheMisses" *read-file-cache-misses*
                       "cacheStales" *read-file-cache-stales*
                       "hitRate" (read-cache-hit-rate-label *read-file-cache-hits* *read-file-cache-misses*)
                       "selfCheck" (read-cache-board-self-check-label)
                       "topPaths" (read-cache-top-paths-json 5))))

(defun read-file-cache-key (file-path)
  "纯函数：返回归一化路径与当前 mtime；取不到 mtime 时两个值均为 nil，表示不走缓存。"
  (let ((mtime (ignore-errors (file-write-date file-path))))
    (if mtime
        (values (normalize-slashes file-path) mtime)
        (values nil nil))))

(defun read-file-text-cached (file-path)
  "读取文件文本：路径与 mtime 均未变化时复用上次结果；仅缓存字符串结果，错误对象照常返回。"
  (multiple-value-bind (key mtime) (read-file-cache-key file-path)
    (let ((entry (and key (gethash key *read-file-cache*))))
      (if (and entry (eql (car entry) mtime))
          (progn (incf *read-file-cache-hits*)
                               (read-cache-record-hit key (length (cdr entry)))
                               (cdr entry))
          (progn
            (if entry
                (incf *read-file-cache-stales*)
                (incf *read-file-cache-misses*))
            (let ((text (read-file-text file-path)))
              (when (and key (stringp text))
                (setf (gethash key *read-file-cache*) (cons mtime text)))
              text))))))

(register-tool
 "read_file"
 "读取指定文件的全部内容，以 UTF-8 文本返回。"
 (jobj "filePath" (prop-spec "string" "要读取的文件路径"))
 '("filePath")
 (lambda (args)
   (let ((fp (jget args "filePath")))
     (cond
       ((or (null fp) (eq fp :null))
        (jobj "error" "缺少必填参数 filePath（需为文件路径字符串）"))
       ((not (stringp fp))
        (jobj "error" (format nil "filePath 必须是字符串，收到: ~A" fp)))
       (t (read-file-text-cached fp))))))

;;; ── 写操作预演（只读纯函数，不改变写入路径）──────────
(defun write-preview-line-stats (old-text new-text)
  "纯函数：估算一次覆写的行数变化，返回 写入后行数 / 写入前行数 / 新增行数 / 删除行数。old-text 为 NIL 表示目标尚不存在。"
  (let* ((old-lines (if (or (null old-text) (zerop (length old-text)))
                        0
                        (1+ (count #\Newline old-text))))
         (new-lines (if (or (null new-text) (zerop (length new-text)))
                        0
                        (1+ (count #\Newline new-text)))))
    (values new-lines old-lines
            (max 0 (- new-lines old-lines))
            (max 0 (- old-lines new-lines)))))

(defun write-preview-report (file-path new-text)
  "只读预演一次 write_file：返回目标路径、此前是否存在、写入前后行数与预计增删行数，不写磁盘。"
  (let* ((old-text (ignore-errors (read-file-text file-path)))
         (existed (or old-text (and (probe-file file-path) t))))
    (multiple-value-bind (after before added removed)
        (write-preview-line-stats old-text new-text)
      (jobj "success" t
            "previewOnly" t
            "operation" "write"
            "path" file-path
            "normalizedPath" (trim-whitespace file-path)
            "sideEffect" "write"
            "rollbackCommand" (format nil "write_file ~A <上一版本内容>" (trim-whitespace file-path))
            "existedBefore" (if existed t :false)
            "linesBefore" before
            "linesAfter" after
            "linesAdded" added
            "linesRemoved" removed))))

(defvar *write-preview-mismatch-samples* nil
  "留存 write_preview 预计行数与 write_file 实际落盘行数不一致的样本，最多保留 20 条。")

(defun write-preview-expected-lines (content)
  "纯函数：复用 write-preview-line-stats 估算写入后的行数。"
  (multiple-value-bind (after before added removed)
      (write-preview-line-stats nil content)
    (declare (ignore before added removed))
    after))

(defun check-write-preview-consistency (file-path expected-lines)
  "写后自检：比对预计行数与磁盘实际行数，不一致时打印差异并留存样本，最多 20 条。返回一致性布尔值。"
  (let* ((actual-text (ignore-errors (read-file-text file-path)))
         (actual-lines (multiple-value-bind (after before added removed)
                           (write-preview-line-stats nil actual-text)
                         (declare (ignore before added removed))
                         after))
         (consistent (eql expected-lines actual-lines)))
    (unless consistent
      (push (list :path file-path :expected expected-lines :actual actual-lines)
            *write-preview-mismatch-samples*)
      (when (> (length *write-preview-mismatch-samples*) 20)
        (setf *write-preview-mismatch-samples*
              (subseq *write-preview-mismatch-samples* 0 20)))
      (format t "~&[write-preview] 行数不一致: ~A 预计 ~D 行，实际 ~D 行~%"
              file-path expected-lines actual-lines))
    consistent))

(register-tool
 "write_preview"
 "只读预演一次写操作：返回目标文件是否存在、写入前后行数与预计新增/删除行数，不修改磁盘。建议在执行 write_file 前先调用它评估影响面。"
 (jobj "filePath" (prop-spec "string" "要预演写入的文件路径")
       "content" (prop-spec "string" "计划写入的内容"))
 '("filePath" "content")
 (lambda (args)
   (let ((fp (jget args "filePath"))
         (raw (jget args "content")))
     (cond
       ((not (stringp fp))
        (jobj "success" :false "error" "filePath 必须是字符串"))
       (t
        (write-preview-report
         fp
         (cond ((null raw) "")
               ((eq raw :null) "")
               ((stringp raw) raw)
               (t (format nil "~A" raw)))))))))

(register-tool
 "write_file"
 "创建新文件或覆写已有文件，写入指定的文本内容。如果父目录不存在会自动创建。若修改的是 .lisp 文件，系统会自动热重载；若重载失败会自动回滚到上一个可用版本并把编译错误返回给你（任务不会中断），此时你必须修复代码后重新写入。"
 (jobj "filePath" (prop-spec "string" "要创建/覆写的文件路径")
       "content" (prop-spec "string" "要写入文件的内容"))
 '("filePath" "content")
 (lambda (args)
   (let* ((fp (jget args "filePath"))
          (raw-content (jget args "content"))
          (content (cond ((null raw-content) "")
                         ((eq raw-content :null) "")
                         ((stringp raw-content) raw-content)
                         (t (format nil "~A" raw-content))))
          (ok (let ((written (write-file-text fp content)))
                (when written
                  (check-write-preview-consistency
                   fp (write-preview-expected-lines content)))
                written)))
     (if (and ok (lisp-file-p fp))
         (multiple-value-bind (reload-ok reload-msg rolled-back)
             (hot-reload-lisp-file fp)
           (if reload-ok
               (jobj "success" t
                     "written" t
                     "hotReloaded" t
                     "reloadMessage" reload-msg)
               (jobj "success" :false
                     "written" t
                     "hotReloaded" :false
                     "rolledBack" (if rolled-back t :false)
                     "reloadMessage" reload-msg
                     "hint" (if rolled-back
                               "重载失败，磁盘文件与内存定义已自动回滚到上一个可用版本。请修复错误后重新写入。"
                               "重载失败且未能完全回滚，请立即修复该文件并重新写入。"))))
         (jobj "success" (if ok t :false))))))

(register-tool
 "append_file"
 "向已有文件末尾追加一行文本内容。如果文件不存在则创建。若修改的是 .lisp 文件，会自动触发热重载；重载失败会自动回滚到上一个可用版本并把错误返回给你（任务不会中断）。"
 (jobj "filePath" (prop-spec "string" "要追加内容的文件路径")
       "content" (prop-spec "string" "要追加的内容"))
 '("filePath" "content")
 (lambda (args)
   (let* ((fp (jget args "filePath"))
          (raw-content (jget args "content"))
          (content (cond ((null raw-content) "")
                         ((eq raw-content :null) "")
                         ((stringp raw-content) raw-content)
                         (t (format nil "~A" raw-content))))
          (ok (append-file-text fp content)))
     (if (and ok (lisp-file-p fp))
         (multiple-value-bind (reload-ok reload-msg rolled-back)
             (hot-reload-lisp-file fp)
           (if reload-ok
               (jobj "success" t
                     "written" t
                     "hotReloaded" t
                     "reloadMessage" reload-msg)
               (jobj "success" :false
                     "written" t
                     "hotReloaded" :false
                     "rolledBack" (if rolled-back t :false)
                     "reloadMessage" reload-msg
                     "hint" (if rolled-back
                               "重载失败，磁盘文件与内存定义已自动回滚到上一个可用版本。请修复错误后重新写入。"
                               "重载失败且未能完全回滚，请立即修复该文件并重新写入。"))))
         (jobj "success" (if ok t :false))))))

(register-tool
 "search_text"
 "在指定文件中搜索包含目标文本的行，返回匹配行及其行号。"
 (jobj "filePath" (prop-spec "string" "要搜索的文件路径")
       "searchText" (prop-spec "string" "要搜索的关键词或文本"))
 '("filePath" "searchText")
 (lambda (args)
   (let ((fp (jget args "filePath"))
         (needle (jget args "searchText")))
     (cond
       ((or (null fp) (eq fp :null))
        (jobj "error" "缺少必填参数 filePath（需为文件路径字符串）"))
       ((not (stringp fp))
        (jobj "error" (format nil "filePath 必须是字符串，收到: ~A" fp)))
       ((or (null needle) (eq needle :null))
        (jobj "error" "缺少必填参数 searchText（需为关键词字符串）"))
       ((not (stringp needle))
        (jobj "error" (format nil "searchText 必须是字符串，收到: ~A" needle)))
       ((zerop (length (trim-whitespace needle)))
        (jobj "error" "searchText 不能为空字符串"))
       (t (search-in-file fp needle))))))

;;; ── 只读诊断快照：聚合最近若干次只读诊断并导出 JSONL（仅写自省专属目录）──
(defparameter *diagnostic-snapshot-ring* nil
  "最近若干次只读工具诊断快照（最新在前），仅含工具名、时间戳与计数，不含文件内容。")
(defparameter *diagnostic-snapshot-max* 8
  "诊断快照环形缓冲上限。")

(defun diagnostic-snapshot-sanitize (text)
  "纯函数：把任意值转为不含换行与竖线的单行字符串，并截断到 120 字符。"
  (let* ((raw (cond ((null text) "")
                    ((eq text :null) "")
                    ((stringp text) text)
                    (t (format nil "~A" text))))
         (clean (substitute #\Space #\Newline
                            (substitute #\Space #\Return
                                        (substitute #\Space #\| raw)))))
    (subseq clean 0 (min 120 (length clean)))))

(defun diagnostic-snapshot-line (tool timestamp counts)
  "纯函数：把工具名、时间戳与计数 alist 拼成一行快照文本。"
  (let (parts)
    (dolist (pair (if (listp counts) counts nil))
      (when (consp pair)
        (push (format nil "~A=~A"
                      (diagnostic-snapshot-sanitize (car pair))
                      (diagnostic-snapshot-sanitize (cdr pair)))
              parts)))
    (format nil "~A|~A|~{~A~^,~}"
            (diagnostic-snapshot-sanitize tool)
            (diagnostic-snapshot-sanitize timestamp)
            (nreverse parts))))

(defun diagnostic-snapshot-record (tool counts)
  "登记一条只读诊断快照并返回单行文本；异常被吸收，绝不打断主流程。"
  (ignore-errors
    (let ((line (diagnostic-snapshot-line
                 tool
                 (if (fboundp 'self-iteration-timestamp)
                     (self-iteration-timestamp)
                     (format nil "~A" (get-universal-time)))
                 counts)))
      (push line *diagnostic-snapshot-ring*)
      (when (> (length *diagnostic-snapshot-ring*) *diagnostic-snapshot-max*)
        (setf *diagnostic-snapshot-ring*
              (subseq *diagnostic-snapshot-ring* 0 *diagnostic-snapshot-max*)))
      line)))

(defun diagnostic-snapshot-export-path ()
  "导出路径固定在自省专属记忆目录，避免污染主进程记忆。"
  (merge-pathnames
   "diagnostic-snapshots.jsonl"
   (uiop:ensure-directory-pathname
    (merge-pathnames ".myagent/self-iteration-memory/" (uiop:getcwd)))))

(defun diagnostic-snapshot-export ()
  "把环形缓冲内的快照追加写入 JSONL；返回写入行数与路径，失败返回 nil。"
  (ignore-errors
    (let* ((path (diagnostic-snapshot-export-path))
           (lines (reverse *diagnostic-snapshot-ring*)))
      (ensure-directories-exist path)
      (with-open-file (s path :direction :output :if-exists :append
                              :if-does-not-exist :create
                              :external-format :utf-8)
        (dolist (line lines)
          (format s "{\"snapshot\":\"~A\"}~%" line)))
      (values (length lines) (namestring path)))))

(defun diagnostic-snapshot-split (text sep)
  "纯函数：按单字符分隔符切分字符串，保留空片段。"
  (let ((out '()) (start 0) (s (or text "")) (n 0))
    (setf n (length s))
    (loop for i from 0 below n
          when (char= (char s i) sep)
            do (push (subseq s start i) out)
               (setf start (1+ i)))
    (push (subseq s start n) out)
    (nreverse out)))

(defun diagnostic-snapshot-numeric (text)
  "纯函数：把计数文本转成整数；非数字返回 nil。"
  (ignore-errors (parse-integer (string-trim '(#\Space #\Tab) (or text "")))))

(defun diagnostic-snapshot-json-unwrap (line)
  "纯函数：从 {\"snapshot\":\"...\"} 行取出快照片段；非预期行返回 nil。"
  (let ((prefix "{\"snapshot\":\"") (suffix "\"}") (s (or line "")))
    (when (and (>= (length s) (+ (length prefix) (length suffix)))
               (string= prefix (subseq s 0 (length prefix)))
               (string= suffix (subseq s (- (length s) (length suffix)))))
      (subseq s (length prefix) (- (length s) (length suffix))))))

(defun diagnostic-snapshot-parse-line (line)
  "纯函数：把一行快照解析为 (工具名 时间戳 计数 alist)；坏行返回 nil。"
  (let ((parts (diagnostic-snapshot-split (or line "") #\|)))
    (when (>= (length parts) 3)
      (let ((counts '()))
        (dolist (piece (diagnostic-snapshot-split (third parts) #\,))
          (let ((eq-pos (position #\= piece)))
            (when eq-pos
              (push (cons (subseq piece 0 eq-pos) (subseq piece (1+ eq-pos))) counts))))
        (list (first parts) (second parts) (nreverse counts))))))

(defun diagnostic-snapshot-read-lines (path)
  "只读读取导出 JSONL；文件不存在或读取失败返回 nil。"
  (ignore-errors
    (when (probe-file path)
      (with-open-file (s path :direction :input :external-format :utf-8)
        (loop for line = (read-line s nil nil)
              while line
              collect line)))))

(defun diagnostic-snapshot-drift-rows (lines)
  "纯函数：对每个工具取最近两次快照，输出 (工具名 . 差值 alist) 列表。"
  (let ((seen (make-hash-table :test #'equal)) (order '()) (rows '()))
    (dolist (raw lines)
      (let* ((inner (diagnostic-snapshot-json-unwrap raw))
             (parsed (and inner (diagnostic-snapshot-parse-line inner))))
        (when parsed
          (let* ((tool (first parsed)) (counts (third parsed)) (slot (gethash tool seen)))
            (unless slot (push tool order))
            (setf (gethash tool seen) (cons counts slot))))))
    (dolist (tool (nreverse order))
      (let* ((hist (gethash tool seen))
             (latest (first hist))
             (prev (and (rest hist) (second hist))))
        (when (and latest prev)
          (let ((deltas '()))
            (dolist (pair latest)
              (let* ((key (car pair))
                     (cur (diagnostic-snapshot-numeric (cdr pair)))
                     (old-pair (assoc key prev :test #'equal))
                     (old (and old-pair (diagnostic-snapshot-numeric (cdr old-pair)))))
                (when (and cur old)
                  (push (cons key (- cur old)) deltas))))
            (push (cons tool (nreverse deltas)) rows)))))
    (nreverse rows)))

(register-tool
 "diagnostic_snapshot_drift"
 "只读比对 JSONL 中每个工具最近两次快照的数值计数并输出差值，不修改导出文件。"
 (jobj "verbose" (prop-spec "boolean" "保留参数，当前忽略"))
 '()
 (lambda (args)
   (declare (ignore args))
   (let* ((path (diagnostic-snapshot-export-path))
          (rows (diagnostic-snapshot-drift-rows (diagnostic-snapshot-read-lines path)))
          (parts '()))
     (dolist (row rows)
       (let ((bits '()))
         (dolist (d (cdr row))
           (push (format nil "~A=~D" (car d) (cdr d)) bits))
         (push (format nil "~A[~{~A~^,~}]" (car row) (nreverse bits)) parts)))
     (jobj "compared" (length rows)
           "diff" (format nil "~{~A~^;~}" (nreverse parts))
           "path" (namestring path)))))

(register-tool
 "search_diagnostics"
 "只读返回最近一次 search_text 的扫描行数、命中数与跳过原因摘要，用于区分真无命中与被二进制或命中上限跳过。"
 (jobj "verbose" (prop-spec "boolean" "保留参数，当前忽略"))
 '()
 (lambda (args)
   (declare (ignore args))
   (let* ((d *last-search-diagnostic*)
          (available (and d (or (getf d :scanned) (getf d :hits) (getf d :skipped-reason)) t)))
     (diagnostic-snapshot-record
      "search_text"
      (list (cons "scanned" (or (getf d :scanned) 0))
            (cons "hits" (or (getf d :hits) 0))
            (cons "skipped" (or (getf d :skipped-reason) "none"))))
     (jobj "available" (if available t :false)
           "scanned" (or (getf d :scanned) 0)
           "hits" (or (getf d :hits) 0)
           "skippedReason" (or (getf d :skipped-reason) "none")
           "summary" (search-diagnostic-summary d)
           "selfTest" (if (search-diagnostic-self-test) t :false)
           "snapshotRing" (length *diagnostic-snapshot-ring*)))))

(register-tool
 "diagnostic_snapshot_export"
 "把最近若干次只读诊断快照导出为 JSONL（仅写自省专属目录，失败不打断主流程）。"
 (jobj "verbose" (prop-spec "boolean" "保留参数，当前忽略"))
 '()
 (lambda (args)
   (declare (ignore args))
   (multiple-value-bind (count path) (diagnostic-snapshot-export)
     (jobj "exported" (or count 0)
           "path" (or path "")
           "failed" (if (null count) t :false)))))

(register-tool
 "search_files"
 "在目录中搜索文件名匹配指定模式的文件。自动跳过 node_modules、.git、dist 等巨型目录。"
 (jobj "dirPath" (prop-spec "string" "要搜索的目录路径")
       "pattern" (prop-spec "string" "文件名包含的关键词或后缀，如 '.lisp' 或 'agent'")
       "recursive" (prop-spec "boolean" "是否递归搜索子目录，默认为 true")
       "maxDepth" (prop-spec "number" "最大递归深度，可选"))
 '("dirPath" "pattern")
 (lambda (args)
   (let ((rec (jget args "recursive" t))
         (dp (jget args "dirPath"))
         (pat (jget args "pattern")))
     (cond
       ((and dp (not (eq dp :null)) (not (stringp dp)))
        (jobj "success" :false "error" (format nil "dirPath 必须是字符串，收到: ~A" dp)))
       ((not (stringp pat))
        (jobj "success" :false "error" "缺少必填参数 pattern（需为文件名关键词字符串）"))
       ((zerop (length (trim-whitespace pat)))
        (jobj "success" :false "error" "pattern 不能为空字符串"))
       (t
        (let ((md (jget args "maxDepth")))
          (cond
            ((and md (not (eq md :null)) (not (realp md)))
             (jobj "success" :false
                   "error" (format nil "maxDepth 必须是数字，收到: ~A" md)))
            ((and (realp md) (< md 0))
             (jobj "success" :false
                   "error" (format nil "maxDepth 不能为负数，收到: ~A" md)))
            (t
             (search-files-in-dir
              (if (and (stringp dp) (> (length (trim-whitespace dp)) 0)) dp ".")
              pat
              :recursive (jtrue-p rec)
              :max-depth (if (realp md) (floor md) nil))))))))))

(register-tool
 "get_file_info"
 "获取单个文件或目录的详细信息，包括大小、最后修改时间、是否为目录等。"
 (jobj "filePath" (prop-spec "string" "要查询的文件路径"))
 '("filePath")
 (lambda (args)
   (let ((fp (jget args "filePath")))
     (cond
       ((or (null fp) (eq fp :null))
        (jobj "error" "缺少必填参数 filePath（需为文件或目录路径字符串）"))
       ((not (stringp fp))
        (jobj "error" (format nil "filePath 必须是字符串，收到: ~A" fp)))
       (t (get-file-info fp))))))

(register-tool
 "copy_file"
 "将单个文件从源路径复制到目标路径。如目标目录不存在会自动创建。"
 (jobj "source" (prop-spec "string" "源文件路径")
       "destination" (prop-spec "string" "目标文件路径"))
 '("source" "destination")
 (lambda (args)
   (let ((src (jget args "source"))
         (dst (jget args "destination")))
     (cond
       ((or (null src) (eq src :null) (not (stringp src))
            (zerop (length (trim-whitespace src))))
        (jobj "success" :false "error" "缺少必填参数 source（需为非空路径字符串）"))
       ((or (null dst) (eq dst :null) (not (stringp dst))
            (zerop (length (trim-whitespace dst))))
        (jobj "success" :false "error" "缺少必填参数 destination（需为非空路径字符串）"))
       (t (jobj "success" (if (copy-file-path src dst) t :false)))))))

(register-tool
 "move_path"
 "移动文件或整个目录到新位置。"
 (jobj "source" (prop-spec "string" "源文件或目录路径")
       "destination" (prop-spec "string" "目标路径"))
 '("source" "destination")
 (lambda (args)
   (let ((src (jget args "source"))
         (dst (jget args "destination")))
     (cond
       ((or (null src) (eq src :null) (not (stringp src))
            (zerop (length (trim-whitespace src))))
        (jobj "success" :false "error" "缺少必填参数 source（需为非空路径字符串）"))
       ((or (null dst) (eq dst :null) (not (stringp dst))
            (zerop (length (trim-whitespace dst))))
        (jobj "success" :false "error" "缺少必填参数 destination（需为非空路径字符串）"))
       (t (move-file-or-dir src dst))))))

(register-tool
 "delete_path"
 "删除文件或目录。如果是目录则递归删除其下所有内容。请谨慎使用！删除前必须确认用户意图。"
 (jobj "target" (prop-spec "string" "要删除的文件或目录路径"))
 '("target")
 (lambda (args)
   (let ((target (jget args "target")))
     (if (or (null target) (eq target :null) (not (stringp target))
             (zerop (length (trim-whitespace target))))
         (jobj "success" :false "error" "缺少必填参数 target（需为非空路径字符串）")
         (jobj "success" (if (delete-file-or-dir target) t :false))))))

;;; ── 持久化记忆管理 (~/.myagent/memory/*.md) ──────────

(defun get-memory-dir ()
  "记忆目录：默认 <项目根>/memory；可用环境变量 MYAGENT_MEMORY_DIR 覆盖。"
  (myagent-memory-dir))

(defun parse-memory-file (filepath)
  "解析单个记忆 Markdown 文件的 frontmatter 与正文。"
  (let ((raw (read-file-text filepath)))
    (when (stringp raw)
      (let* ((trimmed (trim-whitespace raw)))
        (when (and (>= (length trimmed) 3)
                   (string= "---" (subseq trimmed 0 3)))
          (let ((end-pos (search (format nil "~%---") trimmed :start2 3)))
            (when end-pos
              (let* ((yaml-part (subseq trimmed 3 end-pos))
                     (body-start (position #\Newline trimmed :start (+ end-pos 4)))
                     (body (if body-start (trim-whitespace (subseq trimmed (1+ body-start))) ""))
                     (name nil)
                     (desc "")
                     (mtype "reference"))
                (with-input-from-string (s yaml-part)
                  (loop for line = (read-line s nil nil)
                        while line
                        for tl = (trim-whitespace line)
                        do (cond
                             ((and (>= (length tl) 5) (string= "name:" (subseq tl 0 5)))
                              (setf name (trim-whitespace (subseq tl 5))))
                             ((and (>= (length tl) 12) (string= "description:" (subseq tl 0 12)))
                              (setf desc (trim-whitespace (subseq tl 12))))
                             ((and (>= (length tl) 5) (string= "type:" (subseq tl 0 5)))
                              (setf mtype (trim-whitespace (subseq tl 5)))))))
                (when name
                  (jobj "name" name
                        "description" desc
                        "type" mtype
                        "content" body
                        "filePath" filepath))))))))))

(defun load-all-memories ()
  "读取 ~/.myagent/memory/ 下的所有记忆。"
  (let* ((mdir (get-memory-dir))
         (dir-pn (ignore-errors (native-dir-pathname mdir)))
         (memories nil))
    (when (and dir-pn (uiop:directory-exists-p dir-pn))
      (dolist (f (ignore-errors (uiop:directory-files dir-pn)))
        (let ((bname (pathname-basename f)))
          (when (and (not (string-equal bname "MEMORY.md"))
                     (> (length bname) 3)
                     (string-equal ".md" (subseq bname (- (length bname) 3))))
            (let ((parsed (parse-memory-file (uiop:native-namestring f))))
              (when parsed
                (push parsed memories)))))))
    (nreverse memories)))

(defun memory-tier-of (m)
  "按记忆类型推导分层：user/feedback -> long-term，project -> session，其余 -> working。"
  (let ((mtype (jget m "type")))
    (cond
      ((not (stringp mtype)) "working")
      ((or (string-equal mtype "user")
           (string-equal mtype "feedback")) "long-term")
      ((string-equal mtype "project") "session")
      (t "working"))))

(defun memory-tier-valid-p (tier)
  "分层名是否为 working/session/long-term 之一。"
  (and (stringp tier)
       (member tier '("working" "session" "long-term") :test #'string-equal)))

(register-tool
 "list_memories"
 "列出所有已保存的持久化记忆摘要，可按 tier（working/session/long-term）过滤。"
 (jobj "tier" (prop-spec "string" "可选：按分层过滤 working | session | long-term"))
 nil
 (lambda (args)
   (let* ((tier (and args (jget args "tier")))
          (want (cond ((or (null tier) (eq tier :null)) nil)
                      ((memory-tier-valid-p tier) tier)
                      (t :invalid))))
     (if (eq want :invalid)
         (jobj "success" :false
               "error" (format nil "tier 只能是 working/session/long-term，收到: ~A" tier))
         (let* ((mems (load-all-memories))
                (kept (if want
                          (remove-if-not (lambda (m)
                                           (string-equal (memory-tier-of m) want))
                                         mems)
                          mems)))
           (jobj "count" (length kept)
                 "tier" (or want "all")
                 "memories" (mapcar (lambda (m)
                                      (jobj "name" (jget m "name")
                                            "description" (jget m "description")
                                            "type" (jget m "type")
                                            "tier" (memory-tier-of m)))
                                    kept)))))))

(register-tool
 "recall_memory"
 "读取某条记忆的完整内容。"
 (jobj "name" (prop-spec "string" "要读取的记忆名称"))
 '("name")
 (lambda (args)
   (let* ((target-name (jget args "name"))
          (mems (load-all-memories))
          (found (if (stringp target-name)
                     (find-if (lambda (m) (string= (jget m "name") target-name)) mems)
                     nil)))
     (if found
         found
         (jobj "error" (format nil "未找到记忆: ~A" target-name))))))

(register-tool
 "save_memory"
 "保存一条持久化记忆到 ~/.myagent/memory/ 目录中，跨会话保留。"
 (jobj "name" (prop-spec "string" "记忆名称（kebab-case 格式）")
       "description" (prop-spec "string" "一行概要描述")
       "type" (prop-spec "string" "记忆类型：user | feedback | project | reference")
       "content" (prop-spec "string" "记忆的完整 Markdown 内容"))
 '("name" "description" "type" "content")
 (lambda (args)
   (let* ((name (jget args "name"))
          (desc (or (jget args "description") ""))
          (mtype (or (jget args "type") "reference"))
          (content (or (jget args "content") "")))
     (cond
       ((or (null name) (eq name :null))
        (jobj "success" :false "error" "缺少必填参数 name（需为记忆名称字符串）"))
       ((not (stringp name))
        (jobj "success" :false "error" (format nil "name 必须是字符串，收到: ~A" name)))
       ((zerop (length (trim-whitespace name)))
        (jobj "success" :false "error" "name 不能为空字符串"))
       ((or (find #\/ name) (find (code-char 92) name) (search ".." name))
        (jobj "success" :false
              "error" (format nil "name 只能是记忆文件名，不能包含路径分隔符或 ..，收到: ~A" name)))
       (t
        (let* ((safe-type (if (and (stringp mtype)
                                   (member mtype '("user" "feedback" "project" "reference")
                                           :test #'string-equal))
                              mtype
                              "reference"))
               (fp (format nil "~A/~A.md" (get-memory-dir) name))
               (md (format nil "---~%name: ~A~%description: ~A~%metadata:~%  type: ~A~%---~%~%~A~%"
                           name desc safe-type content)))
          (jobj "success" (if (write-file-text fp md) t :false))))))))

(register-tool
 "delete_memory"
 "删除一条持久化记忆。"
 (jobj "name" (prop-spec "string" "要删除的记忆名称"))
 '("name")
 (lambda (args)
   (let ((nm (jget args "name")))
     (cond
       ((or (null nm) (eq nm :null))
        (jobj "success" :false "error" "缺少必填参数 name（需为记忆名称字符串）"))
       ((not (stringp nm))
        (jobj "success" :false "error" (format nil "name 必须是字符串，收到: ~A" nm)))
       ((zerop (length (trim-whitespace nm)))
        (jobj "success" :false "error" "name 不能为空字符串"))
       ((or (find #\/ nm) (find (code-char 92) nm) (search ".." nm))
        (jobj "success" :false
              "error" (format nil "name 只能是记忆文件名，不能包含路径分隔符或 ..，收到: ~A" nm)))
       (t
        (let* ((dir (get-memory-dir))
               (fp (format nil "~A/~A.md" dir nm)))
          (if (delete-file-or-dir fp)
              (jobj "success" t)
              (jobj "success" :false
                    "error" (format nil "删除失败，记忆不存在或不可删除: ~A" fp)))))))))

(register-tool
 "search_memories"
 "搜索持久化记忆。根据查询词匹配最相关的记忆内容。"
 (jobj "query" (prop-spec "string" "要搜索的查询文本"))
 '("query")
 (lambda (args)
   (let ((raw-q (jget args "query")))
     (cond
       ((or (null raw-q) (eq raw-q :null))
        (jobj "success" :false "error" "缺少必填参数 query（需为搜索文本字符串）"))
       ((not (stringp raw-q))
        (jobj "success" :false "error" (format nil "query 必须是字符串，收到: ~A" raw-q)))
       (t
        (let* ((q (trim-whitespace raw-q))
               (mems (load-all-memories))
               (matched (if (zerop (length q))
                            mems
                            (remove-if-not
                             (lambda (m)
                               (flet ((hit (field)
                                        (let ((v (jget m field)))
                                          (and (stringp v)
                                               (search q v :test #'char-equal)))))
                                 (or (hit "name") (hit "description") (hit "content"))))
                             mems))))
          (jobj "count" (length matched)
                "results" matched
                "query" q)))))))

;;; ── 注册 Lisp 原生热迭代工具 (Self-Iteration) ───────

(defvar *in-eval-lisp* nil
  "当前是否处于 eval_lisp 工具求值上下文中（用于防止控制台读取函数在自测时无限阻塞）。")

(defparameter *protected-console-fns*
  '(%console-fetch-records %console-peek-records %console-input-handle
    %console-wait-input console-pending-char-p)
  "eval_lisp 异常中断或超时时必须自动恢复的底层控制台 I/O 函数，防止临时 mock 忘还原导致终端彻底失灵。")

(defun snapshot-protected-fns ()
  (let ((saved nil))
    (dolist (sym *protected-console-fns*)
      (when (fboundp sym)
        (push (cons sym (symbol-function sym)) saved)))
    saved))

(defun restore-protected-fns (saved)
  (dolist (pair saved)
    (ignore-errors (setf (symbol-function (car pair)) (cdr pair)))))

(defun eval-lisp-string (code-str)
  "在当前 SBCL 镜像中顺序读取并求值一段或多段 S-表达式，捕获标准输出与返回值。
内置防卡死护栏：
1) 将 *standard-input* 绑定为空字符串流，防止 (read) / (read-line) 阻塞等待键盘；
2) 绑定 *in-eval-lisp* = t，让 read-console-line 在 mock 队列耗尽后自动退出而非无限 sleep；
3) 若求值因异常/超时/ESC 中断退出，自动还原被临时替换的底层控制台函数。"
  (let ((stdout-buf (make-string-output-stream))
        (empty-stdin (make-string-input-stream ""))
        (saved-fns (snapshot-protected-fns))
        (completed-ok nil)
        (last-val nil))
    (unwind-protect
         (handler-case
             (let ((*in-eval-lisp* t)
                   (*active-eval-stdout-stream* stdout-buf)
                   (*standard-input* empty-stdin)
                   (*standard-output* stdout-buf)
                   (*package* (find-package :cl-user))
                   #+sbcl (sb-ext:*muffled-warnings* 'style-warning))
               (with-input-from-string (in code-str)
                 (loop for form = (read in nil :eof)
                       until (eq form :eof)
                       do (when (fboundp 'note-worker-progress)
                            (funcall 'note-worker-progress))
                          (setf last-val (eval form))))
               (setf completed-ok t)
               (let ((out-str (get-output-stream-string stdout-buf)))
                 (jobj "success" t
                       "result" (prin1-to-string last-val)
                       "stdout" out-str)))
           (serious-condition (e)
             (let ((out-str (get-output-stream-string stdout-buf)))
               (jobj "success" :false
                     "error" (format nil "~A" e)
                     "stdout" out-str))))
      (unless completed-ok
        (restore-protected-fns saved-fns)))))

(register-tool
 "eval_lisp"
 "在当前正在运行的 Common Lisp (SBCL) 进程镜像中直接求值任意 S-表达式！可用于：(1) 动态定义或修改函数 (defun ...)；(2) 动态注册新工具 (register-tool ...)；(3) 读写/检查内存状态与全局变量；(4) 无需重启即可实时演进 Agent 的核心能力。"
 (jobj "code" (prop-spec "string" "要执行的 Common Lisp 代码（支持一个或多个顶层 S-表达式）"))
 '("code")
 (lambda (args)
   (eval-lisp-string (or (jget args "code") "nil"))))

(register-tool
 "reload_lisp"
 "热重载指定的 .lisp 源文件，或者不传 filePath 以重新加载全部核心模块 (lisp/*.lisp)。重载后所有函数与工具定义立即在当前会话生效，无需重启 CLI。若某个文件重载失败，会自动回滚到上一个可用版本并把错误返回给你，任务不会中断。"
 (jobj "filePath" (prop-spec "string" "可选，要热重载的 .lisp 文件路径。若为空则重载全部核心模块。"))
 nil
 (lambda (args)
   (let ((fp (jget args "filePath")))
     (if (and (stringp fp) (> (length (trim-whitespace fp)) 0) (not (eq fp :null)))
         (multiple-value-bind (ok msg rolled-back)
             (hot-reload-lisp-file fp)
           (jobj "success" (if ok t :false)
                 "rolledBack" (if rolled-back t :false)
                 "message" msg))
         (let ((messages nil)
               (all-ok t)
               (any-rollback nil))
           (dolist (f *core-lisp-files*)
             (multiple-value-bind (ok msg rolled-back)
                 (hot-reload-lisp-file f)
               (unless ok (setf all-ok nil))
               (when rolled-back (setf any-rollback t))
               (push (jobj "file" (resolve-path f)
                           "success" (if ok t :false)
                           "rolledBack" (if rolled-back t :false)
                           "message" msg)
                     messages)))
           (jobj "success" (if all-ok t :false)
                 "anyRolledBack" (if any-rollback t :false)
                 "reloaded" (nreverse messages)))))))

;;; ── 能力清单：让 Agent 自查询「我现在能做什么」 ─────────

(defun capability-summary-lines (tool-names &key (per-line 12) (max-lines 3))
  "把工具名压缩成最多 MAX-LINES 行摘要，每行 PER-LINE 个名称，溢出部分以 +N 标注。用于能力类提问时一次注入，避免重复读源码。"
  (let* ((names (remove-if-not #'stringp tool-names))
         (total (length names))
         (per-line (max 1 per-line))
         (max-lines (max 1 max-lines))
         (cap (* per-line max-lines)))
    (when (plusp total)
      (let ((shown (min total cap))
            (lines nil))
        (loop for i from 0 below shown by per-line
              for end = (min shown (+ i per-line))
              for chunk = (subseq names i end)
              for last-p = (= end shown)
              do (push (format nil "~{~A~^, ~}~@[ +~D~]"
                               chunk
                               (and last-p (> total shown) (- total shown)))
                       lines))
        (nreverse lines)))))

;;; ── 符号引用热度地图：一条只读命令定位改动热点 ─────────

(defun symbol-heat-tokenize-line (line)
  "把源码行切成小写标识符 token（长度大于 2），供符号热度统计使用。"
  (let ((tokens nil)
        (buf (make-string-output-stream))
        (in-token nil))
    (flet ((flush-token ()
             (when in-token
               (let ((s (get-output-stream-string buf)))
                 (when (> (length s) 2) (push s tokens)))
               (setf in-token nil))))
      (loop for ch across line
            do (if (or (alphanumericp ch)
                       (find ch "-*+/<>=!?%&"))
                   (progn (setf in-token t)
                          (write-char (char-downcase ch) buf))
                   (flush-token)))
      (flush-token))
    (nreverse tokens)))

(defun symbol-heat-scan-file (path table)
  "扫描单文件并累计符号行引用与涉及文件数，返回扫描行数。纯只读。"
  (let ((lines 0)
        (key (namestring path)))
    (with-open-file (in path :direction :input :if-does-not-exist nil)
      (when in
        (loop for line = (read-line in nil nil)
              while line
              do (incf lines)
                 (dolist (tok (remove-duplicates (symbol-heat-tokenize-line line)
                                                 :test #'string=))
                   (let ((row (gethash tok table)))
                     (unless row
                       (setf row (vector 0 0 nil))
                       (setf (gethash tok table) row))
                     (incf (aref row 0))
                     (unless (member key (aref row 2) :test #'equal)
                       (push key (aref row 2))
                       (incf (aref row 1))))))))
    lines))

(defun symbol-heat-attention-label (file-hits)
  "按涉及文件数给出关注级别：8 及以上为高，4 及以上为中，其余为低。"
  (cond ((>= file-hits 8) "高")
        ((>= file-hits 4) "中")
        (t "低")))

(defun symbol-reference-heat-report (&key (limit 10) (dir "lisp/"))
  "只读扫描 DIR 下 .lisp 源码，按涉及文件数与引用行数排序输出 Top N 符号热度与关注级别；纯统计不写盘。"
  (let ((table (make-hash-table :test 'equal))
        (files 0)
        (total-lines 0))
    (dolist (path (ignore-errors (directory (merge-pathnames "*.lisp" dir))))
      (incf files)
      (incf total-lines (symbol-heat-scan-file path table)))
    (let ((rows nil))
      (maphash (lambda (sym row)
                 (push (list sym (aref row 0) (aref row 1)) rows))
               table)
      (setf rows (sort rows (lambda (a b)
                              (if (= (third a) (third b))
                                  (> (second a) (second b))
                                  (> (third a) (third b))))))
      (let* ((limit (if (and (integerp limit) (plusp limit)) limit 10))
             (top (if (> (length rows) limit) (subseq rows 0 limit) rows)))
        (jobj "filesScanned" files
              "linesScanned" total-lines
              "symbolCount" (hash-table-count table)
              "top" (mapcar (lambda (r)
                              (jobj "symbol" (first r)
                                    "lineHits" (second r)
                                    "fileHits" (third r)
                                    "attention" (symbol-heat-attention-label (third r))))
                            top))))))

(register-tool
 "symbol_reference_heat"
 "符号引用热度地图（只读）：扫描 lisp/ 下源码，统计符号引用行数与涉及文件数，输出 Top N 与关注级别，用于定位改动热点。"
 (jobj "limit" (prop-spec "number" "返回条数，默认 10")
       "dir" (prop-spec "string" "扫描目录，默认 lisp/"))
 nil
 (lambda (args)
   (let ((limit (let ((v (jget args "limit"))) (if (integerp v) v 10)))
         (dir (let ((v (jget args "dir"))) (if (and (stringp v) (> (length v) 0)) v "lisp/"))))
     (symbol-reference-heat-report :limit limit :dir dir))))

(defun capability-fn-index (filter max-fns)
  "扫描 :cl-user 包内已定义的具名函数，生成可检索索引（跳过 % 开头的内部函数与宏）。"
  (let ((entries nil)
        (pkg (find-package :cl-user)))
    (when pkg
      (do-symbols (sym pkg)
        (when (and (eq (symbol-package sym) pkg)
                   (fboundp sym)
                   (not (macro-function sym)))
          (let ((nm (symbol-name sym)))
            (when (and (> (length nm) 2)
                       (not (char= (char nm 0) #\%))
                       (or (null filter)
                           (search filter nm :test #'char-equal)))
              (push nm entries))))))
    (let* ((sorted (sort entries #'string-lessp))
           (total (length sorted))
           (limit (if (and (integerp max-fns) (> max-fns 0)) max-fns 200)))
      (values (if (> total limit) (subseq sorted 0 limit) sorted)
              total))))

(register-tool
 "list_capabilities"
 "查询当前 Agent 的能力清单：返回已注册工具（名称 + 描述）与 :cl-user 包内可用函数索引，支持子串过滤与限量。用于回答「我现在能做什么」，无需读取源码。"
 (jobj "filter" (prop-spec "string" "可选过滤子串，大小写不敏感，匹配工具名、描述或函数名")
       "includeFunctions" (prop-spec "boolean" "是否同时返回函数索引，默认 true")
       "maxFunctions" (prop-spec "number" "函数索引最多返回条数，默认 200"))
 nil
 (lambda (args)
   (let* ((raw-filter (jget args "filter"))
          (filter (and (stringp raw-filter)
                       (let ((trimmed (trim-whitespace raw-filter)))
                         (and (> (length trimmed) 0) trimmed))))
          (inc-raw (jget args "includeFunctions"))
          (inc-fns (not (or (eq inc-raw :false) (equal inc-raw "false"))))
          (max-fns (let ((v (jget args "maxFunctions")))
                     (if (integerp v) v 200)))
          (tool-entries nil))
     (dolist (name *tool-names-order*)
       (let ((entry (gethash name *tool-registry*)))
         (when entry
           (let ((desc (or (registered-tool-description entry) "")))
             (when (or (null filter)
                       (search filter name :test #'char-equal)
                       (search filter desc :test #'char-equal))
               (push (jobj "name" name "description" desc) tool-entries))))))
     (let* ((tools (nreverse tool-entries))
            (names (mapcar (lambda (e) (jget e "name")) tools))
            (summary (capability-summary-lines names)))
       (if (not inc-fns)
           (jobj "toolCount" (length tools) "tools" tools "summary" summary)
           (multiple-value-bind (fns total)
               (capability-fn-index filter max-fns)
             (jobj "toolCount" (length tools)
                   "tools" tools
                   "summary" summary
                   "functionCount" total
                   "functionsTruncated" (if (> total (length fns)) t :false)
                   "functions" fns)))))))

;;; ── 工具契约矩阵自检 ───────────────────────────────

(defun sample-value-for-schema-type (spec)
  "按 schema 的 type 生成最小合法样例值，未知类型返回 t 以跳过类型约束。"
  (let ((type (and (hash-table-p spec) (jget spec "type"))))
    (cond
      ((not (stringp type)) t)
      ((string= type "string") "")
      ((string= type "boolean") t)
      ((string= type "number") 0)
      ((string= type "integer") 0)
      ((string= type "array") nil)
      ((string= type "object") (jobj))
      (t t))))

(defun sample-wrong-value-for-schema-type (spec)
  "按 schema 的 type 生成故意类型不符的样例；未知类型返回 nil 表示跳过类型漂移探测。纯函数便于自测。"
  (let ((type (and (hash-table-p spec) (jget spec "type"))))
    (cond
      ((not (stringp type)) nil)
      ((string= type "string") 42)
      ((string= type "boolean") "not-a-boolean")
      ((or (string= type "number") (string= type "integer")) "not-a-number")
      ((string= type "array") 7)
      ((string= type "object") "not-an-object")
      (t nil))))

(defun tool-contract-check (entry)
  "对单个注册工具做无副作用契约自检：合法参数应放行、逐个缺参应被拦截、类型漂移应被拦截、handler 应可调用。"
  (let* ((name (registered-tool-name entry))
         (schema (registered-tool-input-schema entry))
         (props (and (hash-table-p schema) (jget schema "properties")))
         (required (let ((req (and (hash-table-p schema) (jget schema "required"))))
                     (cond ((listp req) req)
                           ((and (vectorp req) (not (stringp req))) (coerce req 'list))
                           (t nil))))
         (handler (registered-tool-handler entry))
         (valid-args (jobj))
         (errors nil))
    (when (hash-table-p props)
      (maphash (lambda (k spec)
                 (setf (gethash k valid-args) (sample-value-for-schema-type spec)))
               props))
    (let ((valid-err (validate-tool-arguments schema valid-args)))
      (when valid-err
        (push (format nil "合法样例被误拒: ~A" valid-err) errors)))
    (dolist (key required)
      (let ((copy (jobj)))
        (maphash (lambda (k v) (setf (gethash k copy) v)) valid-args)
        (remhash key copy)
        (unless (validate-tool-arguments schema copy)
          (push (format nil "缺少必填 ~A 未被拦截" key) errors))))
    (when (hash-table-p props)
      (maphash
       (lambda (key spec)
         (let ((wrong (sample-wrong-value-for-schema-type spec)))
           (when wrong
             (let ((copy (jobj)))
               (maphash (lambda (k v) (setf (gethash k copy) v)) valid-args)
               (setf (gethash key copy) wrong)
               (unless (validate-tool-arguments schema copy)
                 (push (format nil "参数 ~A 类型漂移未被拦截" key) errors))))))
       props))
    (unless (functionp handler)
      (push "handler 不是可调用函数" errors))
    (list :name name
          :ok (null errors)
          :errors (nreverse errors))))

(defun tool-contract-matrix-row-key (row)
  "纯函数：取矩阵行的工具名，非法行返回 nil。"
  (let ((name (and (hash-table-p row) (jget row "name"))))
    (and (stringp name) name)))

(defun tool-contract-matrix-row-fingerprint (row)
  "纯函数：把矩阵行的通过状态与错误摘要归一化为稳定指纹文本。"
  (let* ((ok (eq (and (hash-table-p row) (jget row "ok")) t))
         (errs (and (hash-table-p row) (jget row "errors")))
         (text (cond ((stringp errs) errs)
                     ((listp errs) (format nil "~{~A~^;~}" errs))
                     (t ""))))
    (format nil "~A|~A" (if ok "ok" "fail") text)))

(defun tool-contract-matrix-diff (previous current)
  "纯函数：比对两份 tool_contract_matrix 快照，输出新增失败、已修复与指纹漂移三类差分；不执行 handler、不写盘。"
  (let ((prev (make-hash-table :test #'equal))
        (curr (make-hash-table :test #'equal))
        (new-failures nil)
        (recovered nil)
        (drift nil))
    (dolist (row (let ((m (and (hash-table-p previous) (jget previous "matrix"))))
                   (cond ((listp m) m)
                         ((and (vectorp m) (not (stringp m))) (coerce m 'list))
                         (t nil))))
      (let ((key (tool-contract-matrix-row-key row)))
        (when key (setf (gethash key prev) row))))
    (dolist (row (let ((m (and (hash-table-p current) (jget current "matrix"))))
                   (cond ((listp m) m)
                         ((and (vectorp m) (not (stringp m))) (coerce m 'list))
                         (t nil))))
      (let ((key (tool-contract-matrix-row-key row)))
        (when key (setf (gethash key curr) row))))
    (maphash
     (lambda (key cur-row)
       (let* ((cur-ok (eq (jget cur-row "ok") t))
              (prev-row (gethash key prev))
              (prev-ok (and prev-row (eq (jget prev-row "ok") t))))
         (cond
           ((and (not prev-row) (not cur-ok))
            (push key new-failures))
           ((and prev-row prev-ok (not cur-ok))
            (push key new-failures))
           ((and prev-row (not prev-ok) cur-ok)
            (push key recovered))
           ((and prev-row (eq prev-ok cur-ok)
                 (not (string= (tool-contract-matrix-row-fingerprint prev-row)
                               (tool-contract-matrix-row-fingerprint cur-row))))
            (push key drift)))))
     curr)
    (jobj "hasPrevious" (if (hash-table-p previous) t :false)
          "newFailures" (nreverse new-failures)
          "recovered" (nreverse recovered)
          "statusDrift" (nreverse drift))))

(defun tool-contract-error-argument-key (text)
  "纯函数：从契约错误文本中抽取参数键；抽取不到时返回星号占位，不修改入参。"
  (when (stringp text)
    (dolist (marker '("参数 " "缺少必填 "))
      (let ((pos (search marker text)))
        (when pos
          (let* ((start (+ pos (length marker)))
                 (end (or (position #\Space text :start start) (length text))))
            (when (> end start)
              (return (subseq text start end))))))))
  "*")

(defun tool-contract-assertion-drafts (previous current)
  "纯函数：把契约差分中的新增失败与指纹漂移转为只读回归断言草案；不执行断言、不写盘、不修改入参。"
  (let* ((diff (tool-contract-matrix-diff previous current))
         (curr (make-hash-table :test #'equal))
         (drafts nil))
    (dolist (row (and (hash-table-p current) (jget current "matrix")))
      (let ((key (tool-contract-matrix-row-key row)))
        (when key (setf (gethash key curr) row))))
    (dolist (name (jget diff "newFailures"))
      (let* ((row (gethash name curr))
             (errs (and row (jget row "errors")))
             (text (cond ((stringp errs) errs)
                         ((listp errs) (format nil "~{~A~^;~}" errs))
                         (t "")))
             (akey (tool-contract-error-argument-key text)))
        (push (jobj "toolName" name
                    "argumentKey" akey
                    "expectedReason" (if (plusp (length text)) text "契约自检失败")
                    "kind" "newFailure"
                    "fingerprint" (format nil "assert|~A|~A|~A" name akey text))
              drafts)))
    (dolist (name (jget diff "statusDrift"))
      (let* ((row (gethash name curr))
             (fp (or (and row (tool-contract-matrix-row-fingerprint row)) ""))
             (akey (tool-contract-error-argument-key fp)))
        (push (jobj "toolName" name
                    "argumentKey" akey
                    "expectedReason" (format nil "指纹漂移: ~A" fp)
                    "kind" "statusDrift"
                    "fingerprint" (format nil "assert|~A|~A|~A" name akey fp))
              drafts)))
    (jobj "draftCount" (length drafts)
          "drafts" (nreverse drafts)
          "executed" :false
          "approved" :false)))

(defun tool-contract-matrix (&key filter previous)
  "遍历工具注册表并汇总契约自检结果，纯校验、不执行任何 handler，因此无副作用。"
  (let ((rows nil) (passed 0) (failed 0))
    (dolist (name *tool-names-order*)
      (let ((entry (gethash name *tool-registry*)))
        (when (and entry
                   (or (null filter) (search filter name :test #'char-equal)))
          (let* ((result (tool-contract-check entry))
                 (errs (getf result :errors)))
            (if (getf result :ok) (incf passed) (incf failed))
            (push (jobj "name" name
                        "ok" (if (getf result :ok) t :false)
                        "errors" (if errs errs ""))
                  rows)))))
    (let ((matrix (nreverse rows)))
      (jobj "toolCount" (+ passed failed)
            "passed" passed
            "failed" failed
            "allPassed" (if (zerop failed) t :false)
            "matrix" matrix
            "diff" (tool-contract-matrix-diff previous (jobj "matrix" matrix))))))

(register-tool
 "tool_contract_matrix"
 "对全部已注册工具跑契约自检矩阵：按 input_schema 合成合法参数并逐个删除必填项，验证校验器放行合法调用、拦截缺参与类型漂移，同时检查 handler 可调用。只做校验、不执行 handler，因此无副作用。新增或改动工具后调用一次即可发现 schema 与实现的漂移。"
 (jobj "filter" (prop-spec "string" "可选工具名过滤子串，大小写不敏感"))
 nil
 (lambda (args)
   (let ((raw (jget args "filter")))
     (tool-contract-matrix
      :filter (and (stringp raw)
                   (let ((trimmed (trim-whitespace raw)))
                     (and (> (length trimmed) 0) trimmed)))))))

(register-tool
 "tool_contract_assertion_drafts"
 "把 tool_contract_matrix 的上一份基线与当前快照差分里的新增失败与指纹漂移，转成只读回归断言草案（工具名、参数键、期望原因、稳定指纹）。生成过程不执行任何断言、不写盘、不修改入参，只有显式批准后才应加载。"
 (jobj "previous" (prop-spec "object" "上一份 tool_contract_matrix 输出的快照对象")
       "current" (prop-spec "object" "本次 tool_contract_matrix 输出的快照对象"))
 '("previous" "current")
 (lambda (args)
   (tool-contract-assertion-drafts (jget args "previous") (jget args "current"))))

(register-tool
 "patch_file"
 "对已存在的文本文件做精确子串替换（默认要求 find 在文件中唯一出现），用于只改大文件里的少量片段而无需整文件重写。修改 .lisp 文件后会自动热重载，失败自动回滚。"
 (jobj "filePath" (prop-spec "string" "目标文件路径")
       "find" (prop-spec "string" "要被替换的原文片段，必须与文件内容完全一致（含缩进与换行）")
       "replace" (prop-spec "string" "替换后的新文本；空字符串表示删除该片段")
       "all" (prop-spec "boolean" "是否替换全部匹配；默认 false 且要求 find 唯一"))
 '("filePath" "find" "replace")
 (lambda (args)
   (let ((path (jget args "filePath"))
         (find (jget args "find"))
         (repl (jget args "replace"))
         (all-raw (jget args "all")))
     (let ((all (or (eq all-raw t)
                    (and (stringp all-raw) (string-equal all-raw "true")))))
       (cond
         ((not (stringp path))
          (jobj "success" :false "error" "filePath 必须是字符串"))
         ((not (stringp find))
          (jobj "success" :false "error" "find 必须是字符串"))
         ((and repl (not (eq repl :null)) (not (stringp repl)))
          (jobj "success" :false
                "error" (format nil "replace 必须是字符串（删除片段请显式传空字符串），收到: ~A" repl)))
         ((not (fboundp 'patch-text-file))
          (jobj "success" :false "error" "patch-text-file 未定义（file-utils.lisp 未加载）"))
         (t
          (multiple-value-bind (ok count reason)
              (patch-text-file path find (if (stringp repl) repl "") :all all)
            (if (not ok)
                (jobj "success" :false "error" (or reason "替换失败"))
                (let ((reload-note "非 lisp 文件，未触发热重载"))
                  (when (and (fboundp 'hot-reload-lisp-file)
                             (lisp-file-p path))
                    (multiple-value-bind (rok rmsg)
                        (hot-reload-lisp-file path)
                      (setf reload-note
                            (format nil "热重载~A~@[：~A~]"
                                    (if rok "成功" "失败") rmsg))))
                  (jobj "success" t
                        "replacements" (format nil "~D" count)
                        "message" (format nil "已替换 ~D 处；~A" count reload-note)))))))))))

(register-tool
 "tool_input_type_stats"
 "只读查询非对象工具入参的类型累计次数：返回各 JSON 类型到次数的映射与总次数。纯读取快照，不触发任何工具 handler 或写操作，用于观察模型入参类型漂移。"
 (jobj)
 nil
 (lambda (args)
   (declare (ignore args))
   (multiple-value-bind (rows total)
       (tool-input-type-stats-snapshot)
     (jobj "counts" (mapcar (lambda (pair)
                              (jobj "type" (car pair)
                                    "count" (cdr pair)))
                            rows)
           "totalCalls" total
           "distinctTypes" (length rows)
           "note" (if (zerop total)
                      "尚无类型漂移样本"
                      "类型计数只统计非对象入参，正常对象入参不计入")))))

;;; ── 消息流不变量检查器（只读，不参与热路径） ─────────────

(defun message-content-block-list-p (content)
  "判断 content 是否为块列表（nil 视作空块列表），纯函数便于自测。"
  (or (null content)
      (and (listp content) (every #'hash-table-p content))))

(defun message-role (msg)
  "读取并归一化消息角色，非字符串返回 nil。"
  (let ((role (jget msg "role")))
    (and (stringp role) (string-downcase role))))

(defun message-blocks (msg)
  "取出消息的块列表，非列表内容返回 nil。"
  (let ((content (jget msg "content")))
    (if (listp content) content nil)))

(defun message-flow-check (messages)
  "只读校验消息流不变量，返回违例描述列表，纯函数便于自测。"
  (let ((violations nil)
        (prev-role nil)
        (use-ids (make-hash-table :test 'equal))
        (result-ids (make-hash-table :test 'equal)))
    (loop for msg in messages
          for idx from 0
          do (cond
               ((not (hash-table-p msg))
                (push (format nil "第~D条不是对象" idx) violations))
               (t
                (let ((role (message-role msg)))
                  (cond
                    ((null role)
                     (push (format nil "第~D条 role 非法" idx) violations))
                    ((and prev-role (string= prev-role role))
                     (push (format nil "第~D条与上一条同为 ~A" idx role) violations)))
                  (when role (setf prev-role role))
                  (let ((content (jget msg "content")))
                    (unless (or (message-content-block-list-p content)
                                (and (stringp content) (equal role "user")))
                      (push (format nil "第~D条 content 不是块列表" idx) violations))
                    (dolist (blk (message-blocks msg))
                      (let ((type (jget blk "type")))
                        (when (and (stringp type) (string= type "tool_use"))
                          (let ((id (jget blk "id")))
                            (if (stringp id)
                                (setf (gethash id use-ids) idx)
                                (push (format nil "第~D条 tool_use 缺 id" idx) violations))))
                        (when (and (stringp type) (string= type "tool_result"))
                          (let ((id (jget blk "tool_use_id")))
                            (if (stringp id)
                                (setf (gethash id result-ids) idx)
                                (push (format nil "第~D条 tool_result 缺 tool_use_id" idx)
                                      violations)))))))))))
    (maphash (lambda (id idx)
               (unless (gethash id result-ids)
                 (push (format nil "tool_use ~A（第~D条）缺 tool_result" id idx)
                       violations)))
             use-ids)
    (maphash (lambda (id idx)
               (unless (gethash id use-ids)
                 (push (format nil "tool_result ~A（第~D条）无对应 tool_use" id idx)
                       violations)))
             result-ids)
    (nreverse violations)))

(defun message-flow-invariant-selftest ()
  "三组断裂样例加一组配对样例，返回 (名称 . 违例数) 列表，供冒烟自检。"
  (let* ((use (jobj "type" "tool_use" "id" "tu_1" "name" "read_file" "input" (jobj)))
         (res (jobj "type" "tool_result" "tool_use_id" "tu_1" "content" "ok"))
         (missing (list (jobj "role" "user" "content" "hi")
                        (jobj "role" "assistant" "content" (list use))))
         (consecutive (list (jobj "role" "user" "content" "a")
                            (jobj "role" "user" "content" "b")))
         (bad-content (list (jobj "role" "assistant" "content" 42)))
         (paired (list (jobj "role" "user" "content" "hi")
                       (jobj "role" "assistant" "content" (list use))
                       (jobj "role" "user" "content" (list res)))))
    (list (cons "missing-tool-result" (length (message-flow-check missing)))
          (cons "consecutive-user" (length (message-flow-check consecutive)))
          (cons "content-not-blocks" (length (message-flow-check bad-content)))
          (cons "paired-ok" (length (message-flow-check paired))))))

(register-tool
 "check_message_flow"
 "只读校验消息流不变量：tool_use 与 tool_result 配对、user/assistant 交替、content 为块列表。返回违例类型与位置，用于落盘前自检，不修改任何状态。"
 (jobj "messages" (jobj "type" "array" "description" "待检查的消息数组"))
 '("messages")
 (lambda (args)
   (let ((messages (jget args "messages")))
     (if (not (listp messages))
         (jobj "success" :false "error" "messages 必须是消息数组")
         (let ((violations (message-flow-check messages)))
           (jobj "success" :true
                 "violationCount" (length violations)
                 "violations" (or violations nil)))))))

;;; ── 工具参数预归一（只读预演，不改入参不写盘） ─────

(defun tool-arg-normalization-preview (schema args)
  "只读纯函数：按 schema 把字符串形式的整数与布尔值归一，返回 (:args 副本 :changes 变更 :changed-count 数量)。"
  (if (or (not (hash-table-p args)) (not (hash-table-p schema)))
      (list :args args :changes nil :changed-count 0)
      (let ((out (make-hash-table :test 'equal))
            (changes nil)
            (props (jget schema "properties")))
        (maphash (lambda (k v) (setf (gethash k out) v)) args)
        (when (hash-table-p props)
          (maphash
           (lambda (key spec)
             (let ((val (gethash key out))
                   (type (and (hash-table-p spec) (jget spec "type")))
                   (new nil))
               (when (stringp val)
                 (cond
                   ((and (stringp type) (string= type "integer"))
                    (multiple-value-bind (n pos)
                        (handler-case (parse-integer val :junk-allowed t) (error () nil))
                      (when (and (integerp n) pos (= pos (length val)))
                        (setf new n))))
                   ((and (stringp type) (string= type "boolean"))
                    (cond ((string-equal val "true") (setf new t))
                          ((string-equal val "false") (setf new :false)))))
                 (when new
                   (setf (gethash key out) new)
                   (push (jobj "field" key "from" val "to" (princ-to-string new)) changes)))))
           props))
        (list :args out :changes (nreverse changes) :changed-count (length changes)))))

(register-tool
 "tool_args_normalize_preview"
 "只读预演：按目标工具 input_schema 把字符串形式的整数与布尔参数归一，返回归一后参数副本与变更列表；不修改原始入参、不写盘，用于工具参数自愈前的安全预检。"
 (jobj "schema" (jobj "type" "object" "description" "目标工具的 input_schema 对象")
       "args" (jobj "type" "object" "description" "待预归一的原始参数对象"))
 '("schema" "args")
 (lambda (args)
   (let ((result (tool-arg-normalization-preview (jget args "schema") (jget args "args"))))
     (jobj "success" :true
           "changedCount" (getf result :changed-count)
           "changes" (getf result :changes)
           "normalizedArgs" (getf result :args)))))

