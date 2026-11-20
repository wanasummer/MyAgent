;;;; lisp/config.lisp
;;;; DeepSeek 专属配置管理 (.env & ~/.myagent/config 加载与持久化)
;;;; 目前仅支持 DeepSeek 单一提供商

(in-package :cl-user)

(require :asdf)

(defparameter *deepseek-default-base-url* "https://api.deepseek.com/anthropic"
  "DeepSeek Anthropic 兼容接口地址。")

(defparameter *deepseek-default-model* "deepseek-flash"
  "DeepSeek 默认模型名称。")

(defvar *env-overrides* (make-hash-table :test 'equal)
  "从配置文件或运行时 /model 命令加载的配置项。")

(defun trim-whitespace (str)
  (if (stringp str)
      (string-trim '(#\Space #\Tab #\Return #\Newline #\ufeff #\Null) str)
      ""))

(defun strip-surrounding-quotes (str)
  "去掉值两端匹配的引号（单引号或双引号）。"
  (let ((len (length str)))
    (if (and (>= len 2)
             (or (and (char= (char str 0) #\") (char= (char str (1- len)) #\"))
                 (and (char= (char str 0) #\') (char= (char str (1- len)) #\'))))
        (subseq str 1 (1- len))
        str)))

(defun strip-inline-comment (value)
  "剥离 .env 行内注释：仅当 # 前带空白且值未被引号包裹时截断。
引号包裹的值（如 KEY=\"a#b\"）原样保留，避免误删合法内容。"
  (let* ((raw (if (stringp value) value ""))
         (str (trim-whitespace raw))
         (len (length str)))
    (if (or (zerop len)
            ;; 原值以空白开头且去空白后只剩 # 注释：说明等号后是「空白 + 行内注释」，
            ;; 按空值处理，避免把注释文本当成真实配置值（如 KEY= # 略）。
            (and (> (length raw) 0)
                 (member (char raw 0) '(#\Space #\Tab))
                 (char= (char str 0) #\#)))
        (if (zerop len) str "")
        (if (or (char= (char str 0) #\")
                (char= (char str 0) #\'))
            ;; 引号值只取到配对的收尾引号，其后内容视作行内注释丢弃；
            ;; 未找到收尾引号时整串保留，避免截断写坏的半截引号值。
            (let ((close (position (char str 0) str :start 1)))
              (if close (trim-whitespace (subseq str 0 (1+ close))) str))
            (let ((cut 0))
              (loop for i from 1 below len
                    when (and (char= (char str i) #\#)
                              (member (char str (1- i)) '(#\Space #\Tab)))
                      do (setf cut i) (return))
              (if (> cut 0)
                  (trim-whitespace (subseq str 0 cut))
                  str))))))

(defun get-nonempty-env (name)
  "读取环境变量，仅当去空白后非空时返回原值，否则返回 nil。"
  (let ((val (uiop:getenv name)))
    (and val (> (length (trim-whitespace val)) 0) val)))

(defun config-env-flag-on-p (name &optional (value (uiop:getenv name)))
  "纯函数：按统一规则判定开关型环境变量是否开启。
空值、0、false、no、off（大小写与首尾空白不敏感）视为关闭；其余非空值视为开启。
快照探针与配置探针共用本函数，避免两处开关语义分叉。"
  (let ((v (and (stringp value) (trim-whitespace value))))
    (and v
         (plusp (length v))
         (not (member (string-downcase v) '("0" "false" "no" "off") :test #'string=)))))

(defun get-user-home-dir ()
  "获取当前用户主目录字符串（不带末尾斜杠）。
环境变量为空字符串时不会误选，全部失效则回退到 user-homedir-pathname。"
  (let ((env-home (or (get-nonempty-env "USERPROFILE")
                      (get-nonempty-env "HOME")
                      (namestring (user-homedir-pathname))
                      ".")))
    (let ((trimmed (string-right-trim "/\\" (trim-whitespace env-home))))
      (if (> (length trimmed) 0) trimmed "."))))

(defun get-myagent-config-path ()
  "返回配置文件路径：默认 ~/.myagent/config；可用环境变量 MYAGENT_CONFIG 覆盖。
注意：该文件保存 API Key，切勿提交到仓库。"
  (let ((env (uiop:getenv "MYAGENT_CONFIG")))
    (if (and env (> (length (trim-whitespace env)) 0))
        ;; file-utils.lisp 提供 resolve-path；若其尚未加载则退化为直接构造路径名，
        ;; 避免跨文件依赖缺失导致 init-env-config 整体崩溃。
        (let ((raw (trim-whitespace env)))
          (if (fboundp 'resolve-path)
              (resolve-path raw)
              (namestring (pathname raw))))
        (format nil "~A/.myagent/config" (get-user-home-dir)))))

(defun load-dotenv-file (filepath &key (override t))
  "加载指定路径的配置文件到 *env-overrides*。
键名统一转为大写，避免用户在文件里写小写键（如 deepseek_api_key）
与 get-env 查询的大写键不匹配而静默失效。"
  ;; probe-file 对目录也返回真：当 MYAGENT_CONFIG 或 ~/.myagent/config 恰好是文件夹时，
  ;; with-open-file 会直接抛错并让整轮配置初始化中断，这里只接受真实文件。
  (when (and (uiop:file-exists-p filepath)
             ;; file-exists-p 对目录也返回真；这里显式排除目录，
             ;; 否则 with-open-file 打开目录会抛错并中断整轮配置初始化。
             (not (uiop:directory-exists-p filepath)))
    (handler-case
        (with-open-file (in filepath :direction :input :external-format :utf-8 :if-does-not-exist nil)
      (when in
        (loop for raw-line = (read-line in nil nil)
              while raw-line
              for line = (trim-whitespace raw-line)
              do (when (and (> (length line) 0)
                            (not (char= (char line 0) #\#))
                            (not (char= (char line 0) #\<))
                            (null (search "-->" line)))
                   (when (and (> (length line) 7)
                              (string= "export " (subseq line 0 7)))
                     (setf line (trim-whitespace (subseq line 7))))
                   (let ((eq-pos (position #\= line)))
                     (when eq-pos
                       (let ((key (string-upcase (trim-whitespace (subseq line 0 eq-pos))))
                             ;; 先剥行内注释再去引号：避免 KEY=值 # 说明 把说明并入配置值。
                             (val (strip-surrounding-quotes
                                   (strip-inline-comment (subseq line (1+ eq-pos))))))
                         (when (and (> (length key) 0)
                                    (or override (null (gethash key *env-overrides*))))
                           (setf (gethash key *env-overrides*) val)))))))))
          (error (e)
            (format t "~%  [警告] 配置文件 ~A 读取失败，已跳过该文件：~A~%" filepath e)
            (finish-output)))))

(defvar *config-keys-of-interest*
  '("DEEPSEEK_API_KEY" "DEEPSEEK_MODEL" "DEEPSEEK_BASE_URL")
  "配置溯源报告默认展示的关键配置键。")

(defun config-env-lookup (name)
  "纯查询：先按原键名、再按大写键名查系统环境变量，返回首个去空白后非空的值或 nil。
get-env 与 config-source-of 共用此函数，确保「实际生效值」与「溯源判定」不会分叉。"
  (when (stringp name)
    (or (let ((v (uiop:getenv name)))
          (and v (> (length (trim-whitespace v)) 0) v))
        (let ((v (uiop:getenv (string-upcase name))))
          (and v (> (length (trim-whitespace v)) 0) v)))))

(defun config-source-of (name)
  "判定配置键当前生效来源：:override（内存或配置文件覆盖）、:environment（系统环境）或 :default（未设置）。
只读查询、无副作用，可独立自测。"
  (let* ((key (if (stringp name) (string-upcase name) name))
         (cached (and key (gethash key *env-overrides*))))
    (cond ((and (stringp cached) (> (length (trim-whitespace cached)) 0)) :override)
          ;; 环境变量查询与 get-env 完全同参：都传原始键名给 config-env-lookup，
          ;; 由它自己先按原键名、再按大写键名查找；此前误传已大写的 key，
          ;; 会漏掉仅存在小写环境变量的场景，导致溯源结果与实际生效值分叉。
          ((config-env-lookup name) :environment)
          (t :default))))

(defun config-source-label (source)
  "把来源关键字转成可读中文标签。"
  (ecase source
    (:override "内存覆盖")
    (:environment "系统环境")
    (:default "默认值")))

(defun config-sensitive-key-p (key)
  "判断配置键名是否敏感（KEY/TOKEN/SECRET，大小写不敏感）。
非字符串键名一律视为不敏感，避免脏键名在报告路径触发 type-error。"
  (and (stringp key)
       (let ((normalized (string-upcase key)))
         ;; 覆盖密钥、令牌、密码与凭证类键名：快照脱敏与溯源掩码都依赖此判定，
         ;; 漏判 PASSWORD/CREDENTIAL 类键会把明文原样写进快照目录。
         (or (search "KEY" normalized)
             (search "TOKEN" normalized)
             (search "SECRET" normalized)
             (search "PASS" normalized)
             (search "CREDENTIAL" normalized)))))

(defun config-file-key-values (lines)
  "纯函数：把配置文件行解析成 (键名 . 值) 列表；跳过注释、空行与无等号行，键名统一大写。"
  (let ((acc '()))
    (dolist (raw lines (nreverse acc))
      (let* ((raw-line (trim-whitespace raw))
             ;; 与 load-dotenv-file 保持一致：先剥离 export 前缀，否则 export KEY=值
             ;; 会被解析成 "EXPORT KEY" 键，使漂移报告把真实键误判为「仅内存生效」。
             (export-stripped (if (and (> (length raw-line) 7)
                                       (string= "export " (subseq raw-line 0 7)))
                                  (trim-whitespace (subseq raw-line 7))
                                  raw-line))
             ;; 与 load-dotenv-file 同步跳过尖括号引导行与箭头分隔行，保证两份解析不分叉。
             (line (if (and (> (length export-stripped) 0)
                            (not (char= (code-char 60) (char export-stripped 0)))
                            (null (search "-->" export-stripped)))
                       export-stripped
                       ""))
             (len (length line))
             (eq-pos (and (> len 0)
                          (not (char= (code-char 35) (char line 0)))
                          (position (code-char 61) line))))
        (when (and eq-pos (> eq-pos 0))
          (let* ((raw-key (trim-whitespace (subseq line 0 eq-pos)))
                 ;; 与 load-dotenv-file 对齐：容忍 `export KEY=VALUE` 写法，
                 ;; 否则漂移检测会把 export 前缀并入键名，误报「仅内存生效」。
                 (norm-key (if (and (> (length raw-key) 7)
                                    (string= "export " (subseq raw-key 0 7)))
                               (trim-whitespace (subseq raw-key 7))
                               raw-key))
                 (key (string-upcase norm-key))
                 (val (strip-surrounding-quotes
                       (strip-inline-comment (subseq line (1+ eq-pos))))))
            (when (> (length key) 0)
              (push (cons key val) acc))))))))

(defun config-normalize-key-list (keys)
  "纯函数：把配置键集合归一为列表，供漂移检测与溯源报告共用。
nil 原样返回（表示不过滤），单个字符串按单键处理；列表中的非字符串或空键名
在此过滤，避免下游 member/string= 对脏键名抛 type-error；其余非法类型返回 nil。"
  (let ((raw (cond ((null keys) nil)
                   ((listp keys) keys)
                   ((stringp keys) (list keys))
                   (t nil))))
    (when raw
      (remove-if-not (lambda (k) (and (stringp k) (plusp (length k)))) raw))))

(defun config-drift-detect (file-entries memory-table &key (keys *config-keys-of-interest*))
  "纯函数：比对配置文件条目与内存覆盖表，返回漂移项 (:key 键名 :kind 类型)。
类型为 :only-memory、:only-file 或 :different。只返回键名与类型，绝不携带配置值。"
  (let* ((wanted-keys (config-normalize-key-list keys))
         (seen (make-hash-table :test 'equal))
         ;; 与 config-source-report 共用归一逻辑：keys 传单个字符串时
         ;; 不再让 member 对字符调用 string= 抛 type-error。
         (wanted (lambda (k) (or (null wanted-keys)
                                 (member k wanted-keys :test #'string=))))
         (result '()))
    ;; 与 load-dotenv-file 的 setf 覆盖语义对齐：同名键以文件中最后一次出现为准。
    ;; 逆序遍历配合 seen 去重可保留最后值，避免「旧值在前、新值在后」被误报为 :different。
    (dolist (pair (reverse file-entries))
      (let ((key (car pair))
            (file-val (cdr pair)))
        (when (and (stringp key) (funcall wanted key) (not (gethash key seen)))
          (setf (gethash key seen) t)
          (let ((mem (and memory-table (gethash key memory-table))))
            (cond ((not (and (stringp mem) (> (length (trim-whitespace mem)) 0)))
                   (push (list :key key :kind :only-file) result))
                  ((not (string= (trim-whitespace mem) (trim-whitespace file-val)))
                   (push (list :key key :kind :different) result)))))))
    (when memory-table
      (maphash (lambda (key val)
                 (when (and (stringp key) (funcall wanted key)
                            (stringp val)
                            (> (length (trim-whitespace val)) 0)
                            (not (gethash key seen)))
                   (push (list :key key :kind :only-memory) result)))
               memory-table))
    (nreverse result)))

(defun config-drift-report (&optional (stream *standard-output*))
  "只读报告：对比磁盘配置文件与内存覆盖的漂移键，仅打印键名与类型，不含任何明文值。"
  (let* ((path (get-myagent-config-path))
         (lines (when (and (uiop:file-exists-p path)
                           (not (uiop:directory-exists-p path)))
                  (handler-case
                      (with-open-file (in path :direction :input :external-format :utf-8
                                               :if-does-not-exist nil)
                        (when in (loop for raw = (read-line in nil nil)
                                       for total from 0
                                       ;; 与 config-preserved-lines 同步的扫描上限：
                                       ;; 异常大文件下也只在有界行数内做键名级漂移比对，避免整文件读入内存。
                                       while (and raw (< total 2000))
                                       collect raw)))
                    (error () nil))))
         (drift (config-drift-detect (config-file-key-values lines) *env-overrides*)))
    (when drift
      (format stream "~%  配置漂移（键名级，仅提示不阻断）：~%")
      (dolist (item drift)
        (format stream "    ~A [~A]~%" (getf item :key)
                (case (getf item :kind)
                  (:only-memory "仅内存生效，未落盘")
                  (:only-file "仅在文件，未进内存")
                  (:different "文件与内存值不一致")
                  (t "未知"))))
      (finish-output stream))
    drift))

(defun config-source-report (&optional (keys *config-keys-of-interest*) (stream *standard-output*))
  "打印关键配置键的最终值与来源，展示「内存/config 文件 > 系统环境 > 默认值」的生效顺序。"
  (format stream "~%  配置溯源（覆盖顺序：内存/config 文件 > 系统环境 > 默认值）~%")
  ;; entries 收集结构化结果：仅含脱敏后的值与来源，供自检探针或上层直接消费。
  (let ((entries '())
        ;; 边界：keys 允许传单个键名字符串，归一后避免 dolist 对字符串
        ;; 触发 type-error 中断整个溯源报告。
        (keys (config-normalize-key-list keys)))
    (dolist (key keys)
    (let ((value (get-env key))
          (source (config-source-of key)))
      (when (and (stringp value)
                 (plusp (length value))
                 (config-sensitive-key-p key))
        ;; 脱敏边界：不暴露任何原始字符，只给出长度档位，避免密钥前 4 位被拼凑。
        (setf value (format nil "***（已脱敏，长度 ~D）" (length value))))
      (format stream "    ~A = ~A  [来源：~A]~%"
              key (or value "(未设置)") (config-source-label source))
      (push (list :key key :value (or value "(未设置)") :source source) entries)))
  ;; 键名级漂移观测：仅在磁盘配置与内存覆盖不一致时补一段提示，不展示配置值。
  (let ((drift (config-drift-report stream)))
    (finish-output stream)
    ;; 机器可读审计摘要：只聚合键名与计数，便于上层直接消费而不接触明文值。
    (list :keys (nreverse entries) :drift drift :audit (config-audit-summary drift)))))

(defun config-effective-value (cached env-value &optional default)
  "纯函数：按「非空内存覆盖 > 环境变量 > 默认值」选出有效配置值并去掉首尾空白。
空串或全空白的 cached 不会遮蔽环境变量；全部为空时返回 default。"
  (let ((val (or (and (stringp cached)
                      (> (length (trim-whitespace cached)) 0)
                      cached)
                 env-value)))
    (if (and val (> (length (trim-whitespace val)) 0))
        (trim-whitespace val)
        default)))

(defun get-env (name &optional default)
  "优先从内存 *env-overrides* 获取配置，其次从系统环境变量获取。
内存中的空值（如配置里写了 KEY= 而未填内容）视作未设置，
以免空键把系统环境变量遮蔽掉。"
  ;; *env-overrides* 的键在 load-dotenv-file / save-deepseek-config 中统一为大写，
  ;; 查询端同样规范化，避免调用方传小写键时静默读不到内存配置。
  ;; 取值与遮蔽规则收进纯函数 config-effective-value，便于样例探针自测。
  (config-effective-value (gethash (if (stringp name) (string-upcase name) name)
                                   *env-overrides*)
                          (config-env-lookup name)
                          default))

(defvar *config-initialized* nil)

(defun init-env-config (&key (force nil))
  "初始化加载 .env 与 ~/.myagent/config。"
  (when (or force (not *config-initialized*))
    (let* ((cwd (namestring (uiop:getcwd)))
           (local-env (merge-pathnames ".env" cwd))
           (myagent-config (get-myagent-config-path)))
      (load-dotenv-file local-env :override t)
      (load-dotenv-file myagent-config :override t)
      (setf *config-initialized* t))))

(defun config-valid-base-url-p (url)
  "纯函数：判断 base-url 是否以 http:// 或 https:// 开头（协议大小写不敏感）。
用于在配置解析期拦截缺少协议的地址，避免把非法 URL 传给 HTTP 客户端后在首个请求才失败。"
  (and (stringp url)
       (plusp (length url))
       (or (eql 0 (search "http://" url :test #'char-equal))
           (eql 0 (search "https://" url :test #'char-equal)))))

(defvar *config-invalid-base-url-warned* nil
  "是否已就非法 base-url 告警过一次，避免每次解析配置都重复打印。")

(defstruct llm-config
  provider   ; 固定为 :deepseek
  api-key
  base-url
  model)

(defun resolve-llm-config (&key (allow-empty-key nil))
  "解析当前 DeepSeek 配置（支持 DEEPSEEK_API_KEY 或兼容 ANTHROPIC_API_KEY）。"
  (init-env-config)
  (let ((api-key (or (get-env "DEEPSEEK_API_KEY")
                     (get-env "ANTHROPIC_API_KEY")
                     ""))
        (base-url (let ((url (string-right-trim
                              "/"
                              (or (get-env "DEEPSEEK_BASE_URL")
                                  (get-env "ANTHROPIC_BASE_URL")
                                  *deepseek-default-base-url*))))
                    ;; 环境变量为 "/" 或纯斜杠时去尾后会变成空串，此处回退默认地址，
                    ;; 避免把空 base-url 传给 HTTP 客户端导致所有请求失败。
                    (cond ((not (> (length url) 0)) *deepseek-default-base-url*)
                          ((config-valid-base-url-p url) url)
                          (t (unless *config-invalid-base-url-warned*
                               (setf *config-invalid-base-url-warned* t)
                               (format t "~%  [警告] DEEPSEEK_BASE_URL 缺少 http(s) 协议，已回退默认地址。~%")
                               (finish-output))
                             *deepseek-default-base-url*))))
        (model (or (get-env "DEEPSEEK_MODEL")
                   (get-env "ANTHROPIC_MODEL")
                   *deepseek-default-model*)))
    (when (and (not allow-empty-key) (zerop (length api-key)))
      (error "尚未配置 DeepSeek API Key！请在控制台输入 /model 配置你的 DeepSeek Key。"))
    (make-llm-config
     :provider :deepseek
     :api-key api-key
     :base-url base-url
     :model model)))

(defun config-single-line-value (str)
  "把配置值中的换行/回车剔除，避免写坏 .env 的一行一键格式。"
  (if (stringp str)
      (remove-if (lambda (ch) (member ch '(#\Newline #\Return))) str)
      ""))

(defun config-path-to-pathname (path)
  "把配置路径统一成 pathname：兼容字符串与已是 pathname 的返回值。"
  (cond ((pathnamep path) path)
        ((stringp path) (uiop:parse-native-namestring path))
        (t (error "无效的配置路径：~S" path))))

(defparameter *managed-config-keys*
  '("DEEPSEEK_API_KEY" "DEEPSEEK_MODEL" "DEEPSEEK_BASE_URL"
    "ANTHROPIC_API_KEY" "ANTHROPIC_MODEL" "ANTHROPIC_BASE_URL")
  "由 /model 全权托管、每次保存都会重写的配置键。")

(defun config-generated-comment-p (line)
  "判断一行是否是 /model 自己生成的注释，避免保存时把旧注释反复复制累积。"
  (some (lambda (prefix) (eql 0 (search prefix line)))
        '("# MyAgent DeepSeek 配置文件" "# 以下条目由" "# 托管配置")))

(defun config-preserved-lines (filepath &key (limit 200))
  "读取既有配置文件，返回不应被 /model 覆盖的原始行（用户手写注释与外来键）。
边界：文件不存在、目标是目录或读取失败时返回 nil；最多保留 limit 行且最多扫描 2000 行，防止异常大文件拖慢保存。"
  (when (and (uiop:file-exists-p filepath)
             (not (uiop:directory-exists-p filepath)))
    (handler-case
        (with-open-file (in filepath :direction :input :external-format :utf-8
                                     :if-does-not-exist nil)
          (when in
            (let* ((safe-limit (if (and (integerp limit) (plusp limit)) limit 200))
                   (acc '())
                   (count 0))
              (loop for raw = (read-line in nil nil)
                    for total from 0
                    ;; 总扫描行上限：即使整文件全是托管键（永不进入保留集合），
                    ;; 也不会无界读入，保证保存流程耗时可控。
                    while (and raw (< count safe-limit) (< total 2000))
                    do (let* ((line (trim-whitespace raw))
                              (eq-pos (position #\= line))
                              (raw-key (and eq-pos
                                            (string-upcase (trim-whitespace (subseq line 0 eq-pos)))))
                              ;; 兼容 .env 的 export 前缀：否则旧托管键会被误判为用户键而保留，
                              ;; /model 保存后同一键出现两行，后续读取结果依赖行序。
                              (key (if (and raw-key (> (length raw-key) 7)
                                            (string= "EXPORT " (subseq raw-key 0 7)))
                                       (trim-whitespace (subseq raw-key 7))
                                       raw-key)))
                         (when (and (> (length line) 0)
                                    (not (config-generated-comment-p line))
                                    (not (and key (member key *managed-config-keys* :test #'string=))))
                           (push raw acc)
                           (incf count))))
              (nreverse acc))))
      (error () nil))))

(defun config-snapshot-mask (line)
  "纯函数：把配置行中的敏感值替换为脱敏占位，非 KEY=VALUE 行原样返回。"
  (let ((eq-pos (and (stringp line) (position #\= line))))
    (if (and eq-pos (> eq-pos 0)
             (config-sensitive-key-p (trim-whitespace (subseq line 0 eq-pos))))
        (concatenate 'string (subseq line 0 (1+ eq-pos)) "***")
        line)))

(defun config-snapshot-write (cfg-pn &key (keep 3))
  "把旧配置复制为带时间戳快照（敏感值脱敏），最多保留 keep 份。
边界：旧文件不存在、目标是目录或读写失败时静默返回 nil，绝不阻断保存主流程。"
  (when (and (uiop:file-exists-p cfg-pn)
             (not (uiop:directory-exists-p cfg-pn)))
    (handler-case
        (let* ((dir (let ((d (merge-pathnames ".myagent-config-snapshots/"
                                              (uiop:pathname-directory-pathname cfg-pn))))
                      ;; 首次保存时快照目录尚不存在，with-open-file 写入会直接失败并被
                      ;; 外层 handler-case 静默吞掉，导致脱敏快照永远不落盘；先建目录。
                      (ensure-directories-exist d)
                      d))
               (lines (with-open-file (in cfg-pn :direction :input :external-format :utf-8
                                                 :if-does-not-exist nil)
                        (when in (loop for raw = (read-line in nil nil)
                                       for total from 0 while (and raw (< total 2000)) collect raw)))))
          (when lines
            ;; 目录已在上面确保存在；不再创建无意义的 probe 子目录，避免快照目录被污染。
            (let* ((stamp (get-universal-time))
                   ;; 秒级时间戳在同一秒内连续保存会命中同一文件名并覆盖旧快照，
                   ;; 这里探测已存在的候选名并追加序号后缀，保证每次保存都留下独立快照。
                   (target (loop with base = (format nil "config-~D" stamp)
                                 for i from 0
                                 for candidate = (merge-pathnames
                                                  (if (zerop i)
                                                      (format nil "~A.env" base)
                                                      (format nil "~A-~D.env" base i))
                                                  dir)
                                 when (not (uiop:file-exists-p candidate))
                                   return candidate)))
              (with-open-file (out target :direction :output :if-exists :supersede
                                         :if-does-not-exist :create :external-format :utf-8)
                (dolist (line lines) (format out "~A~%" (config-snapshot-mask line))))
              ;; 只保留最近 keep 份快照，防止磁盘无限增长。
              ;; 按文件写入时间排序，确保淘汰的是最旧快照而不是名字最小的；
              ;; keep 至少按 1 处理，避免传入 0 或负数时把刚写的快照也删掉。
              (let ((old (sort (directory (merge-pathnames "config-*.env" dir))
                               #'< :key (lambda (pn) (or (file-write-date pn) 0)))))
                (loop while (> (length old) (if (integerp keep) (max 1 keep) 3))
                      do (ignore-errors (delete-file (pop old)))))
              target)))
      (error () nil))))

(defun config-snapshot-diff (old-text new-text)
  "纯函数：对两份脱敏快照文本做键名级差异比对，只返回 (:key 键名 :kind 差异类型)。
差异类型为 :added、:removed 或 :changed；敏感键只比较是否存在，绝不返回配置值。
入参非字符串时按空快照处理，调用过程不读写文件、不修改任何全局状态。"
  (labels ((lines-of (text)
             (when (stringp text)
               (with-input-from-string (in text)
                 (loop for raw = (read-line in nil nil)
                       while raw collect raw))))
           (table-of (pairs)
             (let ((h (make-hash-table :test 'equal)))
               (dolist (pair pairs h)
                 (setf (gethash (car pair) h) (cdr pair))))))
    (let* ((old (table-of (config-file-key-values (lines-of old-text))))
           (new (table-of (config-file-key-values (lines-of new-text))))
           (keys '()))
      (maphash (lambda (key val)
                 (declare (ignore val))
                 (push key keys))
               old)
      (maphash (lambda (key val)
                 (declare (ignore val))
                 (unless (nth-value 1 (gethash key old))
                   (push key keys)))
               new)
      (let ((result '()))
        (dolist (key (sort keys #'string<) (nreverse result))
          (let ((in-old (nth-value 1 (gethash key old)))
                (in-new (nth-value 1 (gethash key new))))
            (cond ((not in-new)
                   (push (list :key key :kind :removed) result))
                  ((not in-old)
                   (push (list :key key :kind :added) result))
                  ((and (not (config-sensitive-key-p key))
                        (not (string= (trim-whitespace (gethash key old))
                                      (trim-whitespace (gethash key new)))))
                   (push (list :key key :kind :changed) result)))))))))

(defvar *config-change-events* nil
  "键名级配置变更事件簿（仅存键名、来源与时间，绝不含明文值）。")

(defparameter *config-change-events-max* 200
  "事件簿容量上限：超过后滚动淘汰最旧事件，防止长时间会话内存无界增长。")

(defvar *config-change-events-overflow-count* 0
  "累计被容量上限淘汰的事件条数；仅统计条数，不含任何配置明文值。")

(defun config-change-events-overflow-stats (events max)
  "纯函数：返回 (values 保留事件 新淘汰条数)；max 非正数时按 1 处理。"
  (let* ((limit (max 1 (or (and (integerp max) max) 1)))
         (kept (if (> (length events) limit)
                   (subseq events 0 limit)
                   events)))
    (values kept (max 0 (- (length events) (length kept))))))

(defun config-change-event-make (key source &optional (timestamp (get-universal-time)))
  "纯函数：构造一条键名级变更事件，只含键名、来源与时间戳，永不携带配置值。"
  (list :key (if (stringp key)
                 (string-upcase (trim-whitespace key))
                 key)
        :source source
        :time timestamp))

(defun config-change-event-record (keys source &optional (timestamp (get-universal-time)))
  "把一组键名登记为一次变更事件；keys 可为字符串或列表，非法输入直接返回 nil。
只记录键名与来源，不接收、不保存任何配置明文值。"
  (let* ((raw (cond ((stringp keys) (list keys))
                    ((listp keys) keys)
                    (t nil)))
         ;; 只登记非空字符串键名：nil、关键字等脏数据在此被过滤，
         ;; 避免事件簿出现无键名条目、污染键名级审计与容量淘汰统计。
         (names (remove-if-not (lambda (k)
                                 (and (stringp k)
                                      (> (length (trim-whitespace k)) 0)))
                               raw)))
    (when names
      (let ((events (mapcar (lambda (k) (config-change-event-make k source timestamp)) names)))
        ;; 新事件在前，超过上限时只保留最新的一批，并累计淘汰条数。
        (multiple-value-bind (kept overflow)
            (config-change-events-overflow-stats (append events *config-change-events*)
                                                *config-change-events-max*)
          (setf *config-change-events* kept)
          (incf *config-change-events-overflow-count* overflow))
        events))))

(defun config-change-events-recent (&optional (n 5))
  "只读查询：返回最近 N 条键名级变更事件（键名、来源、时间）；n 非正数时返回空表。"
  (let ((limit (and (integerp n) (plusp n) n)))
    (if limit
        (subseq *config-change-events* 0 (min limit (length *config-change-events*)))
        '())))

(defun config-change-events-overflow-count ()
  "只读查询：返回累计因容量上限被淘汰的事件条数（不含明文值）。"
  *config-change-events-overflow-count*)

(defun config-audit-summary (&optional drift)
  "只读汇总：把键名级漂移、最近变更事件与容量淘汰统计聚合成 plist。
drift 为 config-drift-detect/config-drift-report 的返回值；非列表按无漂移处理。
整条链路只含键名、来源与计数，绝不读取或返回任何配置明文值。"
  (let ((items (if (listp drift) drift '())))
    (list :drift-count (length items)
          :drift-kinds (let ((kinds '()))
                         (dolist (item items (nreverse kinds))
                           (let ((kind (and (listp item) (getf item :kind))))
                             (when (and kind (not (member kind kinds)))
                               (push kind kinds)))))
          :recent-events (config-change-events-recent 5)
          :event-overflow-count (config-change-events-overflow-count))))

(defun save-deepseek-config (&key api-key model base-url)
  "更新当前内存中的 DeepSeek 配置并持久化写入 ~/.myagent/config。"
  (init-env-config)
  (let* ((current (resolve-llm-config :allow-empty-key t))
         (final-key (if (and api-key (> (length (trim-whitespace api-key)) 0))
                        (trim-whitespace api-key)
                        (llm-config-api-key current)))
         (final-model (if (and model (> (length (trim-whitespace model)) 0))
                          (trim-whitespace model)
                          (or (llm-config-model current) *deepseek-default-model*)))
         (final-url (let* ((u (if (and base-url (> (length (trim-whitespace base-url)) 0))
                                 (string-right-trim "/" (trim-whitespace base-url))
                                 nil))
                          (given (and u (> (length u) 0)))
                          ;; 保存边界与 resolve-llm-config 对齐：非法协议地址不落盘，
                          ;; 否则下次启动才被回退，磁盘上长期残留无效配置。
                          (valid (and given (config-valid-base-url-p u))))
                      (cond (valid u)
                            (given
                             (format t "~%  [警告] 传入的 DEEPSEEK_BASE_URL 缺少 http(s) 协议，已忽略并沿用当前配置。~%")
                             (finish-output)
                             (or (llm-config-base-url current) *deepseek-default-base-url*))
                            (t (or (llm-config-base-url current) *deepseek-default-base-url*)))))
         (changed-keys (remove nil
                               (list (unless (string= final-key (or (llm-config-api-key current) ""))
                                       "DEEPSEEK_API_KEY")
                                     (unless (string= final-model (or (llm-config-model current) ""))
                                       "DEEPSEEK_MODEL")
                                     (unless (string= final-url (or (llm-config-base-url current) ""))
                                       "DEEPSEEK_BASE_URL"))))
         (cfg-path (get-myagent-config-path)))
    ;; 更新内存配置（同时同步 DEEPSEEK_* 与 ANTHROPIC_* 键，彻底避免旧配置覆盖）
    (setf (gethash "DEEPSEEK_API_KEY" *env-overrides*) final-key
          (gethash "ANTHROPIC_API_KEY" *env-overrides*) final-key
          (gethash "DEEPSEEK_MODEL" *env-overrides*) final-model
          (gethash "ANTHROPIC_MODEL" *env-overrides*) final-model
          (gethash "DEEPSEEK_BASE_URL" *env-overrides*) final-url
          (gethash "ANTHROPIC_BASE_URL" *env-overrides*) final-url)
    ;; 键名级变更事件簿：只记实际变化的键名、来源与时间，绝不写入明文值。
    (when changed-keys
      (config-change-event-record changed-keys :save-deepseek-config))
    ;; 持久化保存到 ~/.myagent/config
    ;; 写盘失败（只读目录、路径被同名目录占用、磁盘异常）不应中断 /model 流程：
    ;; 内存配置已生效，此处只做告警，让用户自行检查配置文件权限后重试。
    (handler-case
        (let* ((cfg-pn (config-path-to-pathname cfg-path))
               ;; 持久化边界：/model 只重写托管键，用户手工追加的键与注释原样保留，
               ;; 避免整文件覆盖把其它配置一起抹掉。
               (preserved (config-preserved-lines cfg-pn)))
          ;; 先建目录再写快照；快照异常单独兜底，避免被外层 handler-case 误判为
          ;; 落盘失败而跳过真正的配置写入（与「快照失败不影响保存主流程」一致）。
          (ensure-directories-exist cfg-pn)
          (handler-case (config-snapshot-write cfg-pn)
            (error (e)
              (format t "~%  [警告] 配置快照生成失败，已跳过：~A~%" e)
              (finish-output)))
          (with-open-file (out cfg-pn :direction :output
                                      :if-exists :supersede
                                      :if-does-not-exist :create
                                      :external-format :utf-8)
            (format out "# MyAgent DeepSeek 配置文件 (由 /model 自动生成)~%")
            ;; 用户条目先写、托管键后写：即使出现同名键，托管值也总是最后生效。
            (when preserved
              (format out "# 以下条目由 /model 保存时原样保留~%")
              (dolist (line preserved) (format out "~A~%" line)))
            (format out "# 托管配置（每次保存重写）~%")
            (format out "DEEPSEEK_API_KEY=~A~%" (config-single-line-value final-key))
            (format out "DEEPSEEK_MODEL=~A~%" (config-single-line-value final-model))
            (format out "DEEPSEEK_BASE_URL=~A~%" (config-single-line-value final-url))))
      (error (e)
        (format t "~%  [警告] 配置已生效（本次会话可用），但写入 ~A 失败：~A~%"
                cfg-path e)
        (finish-output)))
    ;; 配置溯源接入点：保存后打印关键配置来源，便于确认覆盖链是否生效。
    (config-source-report)
    (make-llm-config
     :provider :deepseek
     :api-key final-key
     :base-url final-url
     :model final-model)))

(defun current-date-string ()
  "返回 YYYY-MM-DD 格式的今日日期。"
  (multiple-value-bind (sec min hour day month year)
      (decode-universal-time (get-universal-time))
    (declare (ignore sec min hour))
    (format nil "~4,'0D-~2,'0D-~2,'0D" year month day)))

;;; ── 配置解析样例探针（默认关闭，不影响真实配置读取） ─────────

(defun config-snapshot-probe-run (&optional (stream *standard-output*))
  "自检：在临时目录验证配置快照落盘、敏感值脱敏与 keep 份滚动淘汰。
只操作临时目录，绝不读取或改写真实用户配置。"
  (let ((pass 0) (fail 0))
    (flet ((check (name okp expected actual)
             (if okp
                 (incf pass)
                 (progn (incf fail)
                        (format stream "~&配置快照探针失败: ~A 期望 ~S 实际 ~S~%"
                                name expected actual)))))
      (let* ((root (merge-pathnames
                    (format nil "myagent-snapshot-probe-~D/" (get-universal-time))
                    (uiop:temporary-directory)))
             (cfg (merge-pathnames "probe.env" root)))
        (unwind-protect
             (progn
               (ensure-directories-exist cfg)
               (with-open-file (out cfg :direction :output :if-exists :supersede
                                        :if-does-not-exist :create :external-format :utf-8)
                 (format out "DEEPSEEK_API_KEY=sk-plain-secret~%DEEPSEEK_MODEL=deepseek-chat~%"))
               (let* ((first (config-snapshot-write cfg :keep 3))
                      (text (when (and first (uiop:file-exists-p first))
                              (uiop:read-file-string first))))
                 (check "首次保存即落盘" (and first (uiop:file-exists-p first)) t first)
                 (check "快照不含明文 Key"
                        (and text (not (search "sk-plain-secret" text))) nil text))
               (loop repeat 4 do (config-snapshot-write cfg :keep 3))
               (let* ((dir (merge-pathnames ".myagent-config-snapshots/"
                                            (uiop:pathname-directory-pathname cfg)))
                      (files (directory (merge-pathnames "config-*.env" dir))))
                 (check "滚动保留 3 份" (= (length files) 3) 3 (length files))))
          (ignore-errors
            (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))
      (format stream "~&配置快照探针: 通过 ~D 例 / 失败 ~D 例~%" pass fail)
      (cons pass fail))))

(defparameter *config-snapshot-probe-enabled*
  (config-env-flag-on-p "MYAGENT_SNAPSHOT_PROBE")
  "为真时加载期跑一次配置快照落盘探针（默认关闭；设 MYAGENT_SNAPSHOT_PROBE=1 开启）。")

(defvar *config-snapshot-last-probe-result* nil
  "最近一次加载期配置快照探针结果：(通过数 . 失败数)，未开启时为 nil。")

(when *config-snapshot-probe-enabled*
  (setf *config-snapshot-last-probe-result* (config-snapshot-probe-run)))

(defun config-probe-cases ()
  "配置解析样例集：每项为 (说明 实际值 期望值)。只调用纯函数，不读写磁盘与环境。"
  (list
   (list "trim 首尾空白" (trim-whitespace "  x  ") "x")
   (list "trim 全空白" (trim-whitespace "   ") "")
   (list "trim 非字符串" (trim-whitespace nil) "")
   (list "剥离双引号" (strip-surrounding-quotes "\"a#b\"") "a#b")
   (list "剥离单引号" (strip-surrounding-quotes "'v'") "v")
   (list "引号不配对保留" (strip-surrounding-quotes "\"v") "\"v")
   (list "行内注释截断" (strip-inline-comment "v # 说明") "v")
   (list "引号内井号保留" (strip-inline-comment "\"a#b\"") "\"a#b\"")
   (list "无空白井号保留" (strip-inline-comment "a#b") "a#b")
   (list "引号值后接注释" (strip-surrounding-quotes (strip-inline-comment "\"v\" # 说明")) "v")
   (list "引号内含井号去引号" (strip-surrounding-quotes (strip-inline-comment "\"a#b\"")) "a#b")
   (list "未闭合引号整串保留" (strip-inline-comment "\"unterminated") "\"unterminated")
   (list "空值不遮蔽环境" (config-effective-value "" "env" :d) "env")
   (list "空白值不遮蔽环境" (config-effective-value "   " "env" :d) "env")
   (list "内存覆盖优先于环境" (config-effective-value "cached" "env" :d) "cached")
   (list "全部为空回退默认" (config-effective-value nil "" :d) :d)
   (list "单行值剔除换行" (config-single-line-value (format nil "a~Cb" #\Newline)) "ab")
   (list "敏感键名大小写不敏感" (and (config-sensitive-key-p "deepseek_api_key") t) t)
   (list "非字符串键名不敏感" (config-sensitive-key-p :deepseek_api_key) nil)
   (list "密码类键名判为敏感" (and (config-sensitive-key-p "db_password") t) t)
   (list "凭证类键名判为敏感" (and (config-sensitive-key-p "aws_credential") t) t)
   (list "开关：0 视为关闭" (config-env-flag-on-p "MYAGENT_PROBE_TEST" "0") nil)
   (list "开关：带空白 FALSE 关闭" (config-env-flag-on-p "MYAGENT_PROBE_TEST" " FALSE ") nil)
   (list "开关：非空值视为开启" (and (config-env-flag-on-p "MYAGENT_PROBE_TEST" "1") t) t)
   (list "base-url 校验：https 通过"
         (and (config-valid-base-url-p "https://api.example.com") t) t)
   (list "base-url 校验：大写协议通过"
         (and (config-valid-base-url-p "HTTP://host") t) t)
   (list "base-url 校验：缺协议拒绝"
         (config-valid-base-url-p "api.deepseek.com") nil)
   (list "base-url 校验：非字符串拒绝" (config-valid-base-url-p nil) nil)
   (list "export 前缀键名归一"
         (config-file-key-values (list "export DEEPSEEK_MODEL=m1"))
         (list (cons "DEEPSEEK_MODEL" "m1")))
   (list "漂移：keys 混入非字符串不报错"
         (config-drift-detect (list (cons "DEEPSEEK_MODEL" "m1"))
                              (make-hash-table :test 'equal)
                              :keys (list 1 "DEEPSEEK_MODEL"))
         (list (list :key "DEEPSEEK_MODEL" :kind :only-file)))
   (list "漂移：keys 传单字符串"
         (config-drift-detect (list (cons "DEEPSEEK_MODEL" "m1"))
                              (make-hash-table :test 'equal)
                              :keys "DEEPSEEK_MODEL")
         (list (list :key "DEEPSEEK_MODEL" :kind :only-file)))
   (list "漂移：仅文件"
         (config-drift-detect '(("DEEPSEEK_MODEL" . "m1"))
                              (make-hash-table :test 'equal)
                              :keys '("DEEPSEEK_MODEL"))
         (list (list :key "DEEPSEEK_MODEL" :kind :only-file)))
   (list "漂移：一致无项"
         (let ((h (make-hash-table :test 'equal)))
           (setf (gethash "DEEPSEEK_MODEL" h) "m1")
           (config-drift-detect '(("DEEPSEEK_MODEL" . "m1")) h :keys '("DEEPSEEK_MODEL")))
         '())
   (list "漂移：重复键以最后一次为准"
         (config-drift-detect '(("DEEPSEEK_MODEL" . "old")
                                ("DEEPSEEK_MODEL" . "new"))
                              (let ((h (make-hash-table :test 'equal)))
                                (setf (gethash "DEEPSEEK_MODEL" h) "new")
                                h)
                              :keys '("DEEPSEEK_MODEL"))
         '())
   (list "快照差异：只返回键名与类型"
         (config-snapshot-diff
          (format nil "DEEPSEEK_MODEL=old~%DEEPSEEK_API_KEY=sk-a~%")
          (format nil "DEEPSEEK_MODEL=new~%DEEPSEEK_BASE_URL=u~%"))
         (list (list :key "DEEPSEEK_API_KEY" :kind :removed)
               (list :key "DEEPSEEK_BASE_URL" :kind :added)
               (list :key "DEEPSEEK_MODEL" :kind :changed)))))

(defun config-probe-run (&optional (stream *standard-output*))
  "跑配置解析样例集，返回 (通过数 . 失败数)；失败时打印说明、期望与实际。"
  (let ((pass 0) (fail 0))
    (dolist (case (config-probe-cases))
      (destructuring-bind (label actual expect) case
        (if (equal actual expect)
            (incf pass)
            (progn
              (incf fail)
              (when stream
                (format stream "~&配置探针失败: ~A 期望 ~S 实际 ~S~%"
                        label expect actual))))))
    (when stream
      (format stream "~&配置探针: 通过 ~D 例 / 失败 ~D 例~%" pass fail))
    (cons pass fail)))

(defun config-probe-enabled-p ()
  "读取 MYAGENT_CONFIG_PROBE 开关：空值、0、false、no、off 视为关闭（与快照探针共用同一判定）。"
  (config-env-flag-on-p "MYAGENT_CONFIG_PROBE"))

(defparameter *config-probe-on-load-p* (config-probe-enabled-p)
  "为真时加载期跑一次配置解析样例探针（默认关闭；设 MYAGENT_CONFIG_PROBE=1 开启）。")

(defparameter *config-probe-last-result*
  (when *config-probe-on-load-p* (config-probe-run))
  "最近一次加载期配置探针结果：(通过数 . 失败数)，未开启时为 nil。")
