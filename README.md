<div align="center">

# λ MyAgent

**会改自己代码的 Common Lisp Agent：写入即热重载，改坏了自己回滚。**

*纯 Common Lisp (SBCL) · 零第三方依赖 · DeepSeek 驱动 · 写入即热重载 · 四层自愈*

<p>
  <img alt="Language" src="https://img.shields.io/badge/language-Common%20Lisp-3f51b5?style=flat-square&logo=lisp&logoColor=white">
  <img alt="Runtime" src="https://img.shields.io/badge/runtime-SBCL-5c6bc0?style=flat-square">
  <img alt="LLM" src="https://img.shields.io/badge/LLM-DeepSeek-4d6bfe?style=flat-square">
  <img alt="Dependencies" src="https://img.shields.io/badge/dependencies-zero-success?style=flat-square">
  <img alt="Platform" src="https://img.shields.io/badge/platform-Windows%20%7C%20Linux%20%7C%20macOS-lightgrey?style=flat-square">
  <a href="LICENSE"><img alt="License" src="https://img.shields.io/github/license/wanasummer/MyAgent?style=flat-square"></a>
</p>

<img src="docs/assets/screenshot.jpg" alt="MyAgent 启动界面：岩仓玲音与 DeepSeek 蓝鲸半块像素画" width="860">

<sub>启动横幅：24-bit 半块像素画 · 岩仓玲音 (Iwakura Lain) × DeepSeek 蓝鲸 · 已加载 50 个工具</sub>

<p>
  <a href="#-为什么是-myagent">为什么</a> ·
  <a href="#-核心特性">特性</a> ·
  <a href="#-快速开始">快速开始</a> ·
  <a href="#-自愈架构">自愈架构</a> ·
  <a href="#-cli-指令">指令</a> ·
  <a href="#-配置">配置</a> ·
  <a href="#-项目结构">结构</a>
</p>

</div>

---

## ✨ 为什么是 MyAgent

大多数 Agent 的能力在发布那一刻就固定了。MyAgent 不一样：它利用 Lisp 的**同像性 (Homoiconicity)** 和运行时热编译（`load` / `eval`），在**对话过程中直接修改、扩展自己的核心代码，改完马上生效**，不用重启进程，也不用跑构建脚本。

> "说需求就行，我会直接改自己的代码并热重载。"

能放心让它改自己，靠的是一整套自愈机制：冒烟自检、两阶段快照、运行期自动回滚和旁路督导子 Agent。底层通信被改坏、代码里写出死循环，它都能自己退回到可用状态。

---

## 🚀 核心特性

<table>
<tr>
<td width="50%" valign="top">

### ⚡ 免重启自迭代
写入 `.lisp` 立即热重载进当前镜像；`eval_lisp` 可执行任意 S-表达式，第 N 轮注册的工具第 N+1 轮就能用。

</td>
<td width="50%" valign="top">

### 🛡️ 四层防失联自愈
冒烟自检 → 两阶段事务快照 → LLM 通信崩溃自动回滚重试 → 旁路督导子 Agent，层层兜底。

</td>
</tr>
<tr>
<td valign="top">

### 🧬 影子克隆验证
改动先落到 `.myagent/shadow/` 克隆，「编译 + 独立 SBCL 全量加载」双重验证通过、主进程空闲时才合并，适合 24 小时无人值守。

</td>
<td valign="top">

### 🔭 旁路督导器
进展心跳 + SBCL 非侵入式调用栈采样 + 轻量 LLM 裁决：`:EXTEND` / `:ABORT-TOOL` / `:ROLLBACK-CODE`，不靠固定超时一刀切。

</td>
</tr>
<tr>
<td valign="top">

### 🧠 空闲自省子 Agent
用户长时间不操作时低频自省，把可优化项写入迭代日志与待办，下次回到提示符时一行提示「发现了什么」。

</td>
<td valign="top">

### 💾 安全写入与崩溃恢复
「备份 → 临时文件 → 原子替换」+ `pending-edit` 恢复日志，窗口被强关也不会留下半截源码。

</td>
</tr>
<tr>
<td valign="top">

### 🎨 终端渲染
Markdown 流式逐行渲染、表格中文等宽对齐、24-bit 半块像素画、彩色语义标签代替 emoji，自动适配深浅色背景。

</td>
<td valign="top">

### 📉 上下文瘦身与缓存
head + omit + tail 压缩，历史只追加，前缀保持稳定以命中 DeepSeek 前缀缓存，每轮实时显示缓存命中率。

</td>
</tr>
<tr>
<td valign="top">

### 📦 开箱即用
内置 SBCL 运行时（`bin/`），只依赖系统 `curl`，一条命令启动。

</td>
<td valign="top">

### 🗂️ 持久化记忆
Markdown 文件存储，跨会话保留；仓库不含任何个人记忆与密钥，clone 下来就是一个空白 Agent。

</td>
</tr>
</table>

---

## 🏁 快速开始

### 1. 启动

**方式 A：内置运行时（推荐，零安装）**

```powershell
.\start.bat                         # Windows
```

```bash
chmod +x start.sh && ./start.sh     # Linux / macOS（需把对应平台运行时放入 bin/）
```

启动脚本会优先使用 `bin/` 里的 SBCL，并自动设置 `SBCL_HOME`。

> [!NOTE]
> `bin/` 可能不随仓库分发（约 48 MB 二进制）。获取方式见 [`bin/README.md`](bin/README.md)：把本机 SBCL 安装目录下的 `sbcl(.exe)`、`sbcl.core`、`contrib/` 复制进去即可。

**方式 B：系统已安装的 SBCL**

```bash
brew install sbcl                   # macOS
sudo apt install sbcl               # Debian / Ubuntu
scoop install sbcl                  # Windows（或 choco install sbcl）

./start.sh                          # 或 .\start.bat，脚本会自动探测 PATH
sbcl --noinform --load run.lisp     # 也可以直接启动
```

### 2. 配置 DeepSeek API Key

进入控制台后：

- `/model`：交互式向导，填入 API Key（默认模型 `deepseek-flash`），自动保存
- `/model sk-xxxx`：一行快捷配置

Key 保存在 `~/.myagent/config`，**不在项目目录内，不会被提交**。

### 3. 非交互用法

```bash
sbcl --noinform --load run.lisp -- --prompt "你好"
sbcl --noinform --load run.lisp -- --eval-lisp "(+ 1 2)"
```

---

## 🛡️ 自愈架构

MyAgent 的全部核心逻辑运行在一个常驻 SBCL 进程镜像里。只拦截编译期语法错误不够用：Agent 可能把 HTTP 通信参数改坏（编译能过，运行时报 `curl exit 2`），也可能在 `eval_lisp` 里写出死循环，结果就是 **「大脑失联」或「主线程死锁」**。所以系统设了四层运行期防线：

```mermaid
flowchart TD
    A["Agent 修改 .lisp 核心代码或执行 eval_lisp"] --> B["第一层：热重载冒烟自检<br/>(smoke-test-reloaded-file)"]
    B -- "符号缺失 / JSON 损坏 / 不支持的 curl 参数" --> R1["当场回滚磁盘与内存<br/>错误经 tool_result 返回"]
    B -- "通过" --> C["第二层：两阶段事务快照<br/>(Baseline / Verified / Unverified)"]
    C --> D["第三层：下一轮 LLM 通信自愈守护"]
    D -- "运行期崩溃且存在 Unverified 修改" --> R2["回滚 Unverified 文件<br/>注入 system-reminder 并原地重试"]
    D -- "LLM 响应成功" --> E["commit-verified-lisp-backups<br/>确认为 Verified 快照"]
    C --> F["第四层：旁路督导子 Agent<br/>进展心跳 + SBCL 实时栈采样"]
    F -- ":EXTEND" --> G["顺延观察窗口，不误杀长任务"]
    F -- ":ABORT-TOOL" --> H["精准中断工作线程 + 还原被篡改符号"]
    F -- ":ROLLBACK-CODE" --> R3["程序化回退未验证代码 + 注入干预指令"]
```

<details>
<summary><b>第一层：热重载冒烟自检（Post-Load Smoke Test）</b></summary>

<br>

每次热重载关键模块（`llm-client.lisp`、`json.lisp`、`agent-loop.lisp`、`tools.lisp`）后，在 `load` 阶段立即运行 [`smoke-test-reloaded-file`](lisp/reload-engine.lisp)：

- 检查核心入口函数符号仍为 `fboundp`；
- 验证 `json-encode` / `json-decode` 往返闭环；
- 探测系统 `curl` 的编译特性（`curl-supports-compressed-p`），拦截不支持的参数（如 Windows 自带无 `libz` 的 `curl.exe` 传入 `--compressed`）。

自检不过就在 `write_file` 当场回滚并报错。

</details>

<details>
<summary><b>第二层：两阶段事务快照（Two-Phase Snapshot）</b></summary>

<br>

[`lisp/reload-engine.lisp`](lisp/reload-engine.lisp) 维护三级源码快照，避免新代码刚编译通过就把唯一的好备份覆盖掉：

| 快照 | 含义 |
|---|---|
| `*lisp-baseline-backups*` | 进程启动时的**黄金基线**，永不覆盖，`/rollback baseline` 一键恢复 |
| `*lisp-file-backups*` | 当前已加载版本 |
| `*lisp-unverified-backups*` | 已热重载、但**尚未经过下一轮 LLM 通信验证**的改动前快照 |

只有下一轮 `chat-with-tools` 成功返回，才调用 `commit-verified-lisp-backups` 确认提交。

</details>

<details>
<summary><b>第三层：LLM 通信崩溃时自动回滚 + 原地重试</b></summary>

<br>

如果某次修改绕过了冒烟测试，却在下一轮 `chat-with-tools` 时触发运行期异常（[`lisp/agent-loop.lisp`](lisp/agent-loop.lisp)）：

- 检测到未验证修改（`unverified-lisp-backups-p`）时，自动调用 `rollback-unverified-lisp-files`，把磁盘文件和内存定义恢复到改动前；
- 把异常写入 `<system-reminder>` 注入消息流，并在**同一轮内自动重试一次**。这样即使改坏了核心模块，对话也能继续。

</details>

<details>
<summary><b>第四层：旁路督导子 Agent 与死循环程序化回退</b></summary>

<br>

所有工具调用与 `eval_lisp` 都在独立后台线程 `myagent-tool-worker` 中运行，主线程每 50ms 轮询 `ESC`，同时由 [`lisp/supervisor.lisp`](lisp/supervisor.lisp) 实时监听：

- **进展心跳豁免**：监测 `stdout` 增长、顶层 S-表达式推进、文件读写心跳，有进展就清零计时；
- **非侵入式栈采样**：连续 6 秒无进展时，每 2 秒用 `sb-thread:interrupt-thread` + `sb-debug:list-backtrace` 采样 3 次；
- **三态裁决** `supervisor-decide-action`：
  - `:EXTEND`：调用栈仍在推进或属于合理耗时，顺延观察窗口；
  - `:ABORT-TOOL`：栈冻结在输入等待或同一循环帧时，中断线程、还原被 mock 的控制台函数，并把调用栈返回给 Agent；
  - `:ROLLBACK-CODE`：死循环时存在未验证的热重载修改，直接程序化回退代码；
- **跨轮「鬼打墙」拦截**：连续 3 轮用几乎相同的参数调用同一工具，就自动回滚并注入 `<supervisor-intervention>`。

> 默认**不会**每轮自动扫描磁盘上的 `.lisp`，避免任务中途被外部改动打断；需要时把 `*auto-reload-before-turn*` 设为 `t`。

</details>

<details>
<summary><b>影子克隆自迭代与空闲自省</b></summary>

<br>

- **影子克隆（默认开启）**：改动先落在 `.myagent/shadow/`，必须通过「改动文件编译 + 独立 SBCL 进程全量加载」双重验证，主进程空闲时才合并；合并失败用原始内容回滚，用户中途退出直接丢弃克隆。门禁包含保护文件名单、改动大小上限、危险调用拦截与小时/天配额。强度由 `/self intensity low|medium|high` 控制（默认高档：安静 10 秒即触发、间隔 120 秒）。
- **空闲自省子 Agent**（[`lisp/self-iteration.lisp`](lisp/self-iteration.lisp)）：低频自省，结果写入 `notes/self-iteration-log.md` 与 `notes/self-iteration-backlog.md`。用 `/self [status|on|off|run|log|backlog]` 控制，`MYAGENT_SELF_ITERATION=0` 可关闭。状态栏最右侧状态灯：🔴 关闭 · 🟡 等待 · 🟢 执行。

</details>

---

## ⌨️ CLI 指令

| 指令 | 说明 |
|---|---|
| `/model` | 配置 DeepSeek API Key |
| `/tools` | 查看已注册工具 |
| `/compact` | 手动压缩历史：保留头尾，中段折叠为结构化摘要 |
| `/reload` | 热重载全部核心模块 |
| `/rollback` | 回滚最近未验证的热重载修改 |
| `/rollback baseline` | 所有核心模块恢复到进程启动时的黄金快照 |
| `/self [status\|on\|off\|run\|log\|backlog]` | 自省子 Agent 控制 |
| `/md on\|off` | 开关 Markdown 渲染 |
| `/color [on\|off\|auto]` | 开关 ANSI 颜色 |
| `/emoji [on\|off]` | 开关 emoji → 彩色标签转换 |
| `/clear` | 清空对话上下文 |
| `/help` · `/exit` | 帮助 · 退出 |
| `ESC` | 中断当前任务，已产生的上下文完整保留 |
| `,<s-expr>` 或 `/eval <s-expr>` | 直接求值 Common Lisp |

<details>
<summary><b>多行粘贴与行编辑</b></summary>

<br>

- 整段多行粘贴收集为**一条输入**，提示符后只显示 `You > [粘贴 12 行 · 486 字符]`，回车才发送；
- 输入层直接用 `ReadConsoleInputW` 读按键记录、由程序自己负责回显，不会出现「擦不掉的粘贴残影」；
- 终端分批注入的大粘贴会在续接窗口（`*paste-continuation-ms*`，默认 400ms）内自动合并；
- 逐字输入、中文输入法上屏不会被误判成粘贴；
- 退格逐字删除，600ms 内连按两次退格删掉整段粘贴；Ctrl+退格整段丢弃；Esc / Ctrl+U 清空；
- **Ctrl+E** 展开为多行编辑模式，方向键 / Home / End 自由移动，Ctrl+Enter 直接发送；
- `*cli-collapse-paste*` 设为 `nil` 可关闭折叠。

</details>

---

## ⚙️ 配置

### 数据与配置位置

| 内容 | 默认位置 | 是否入库 | 覆盖用环境变量 |
|---|---|---|---|
| 持久化记忆 | `<项目根>/memory/*.md` | 否 | `MYAGENT_MEMORY_DIR` |
| API Key 配置 | `~/.myagent/config` | 否 | `MYAGENT_CONFIG` |
| 本地环境变量 | `<项目根>/.env` | 否 | — |
| 内置运行时 | `<项目根>/bin/` | 二进制 | `MYAGENT_SBCL` |
| 项目根目录 | 自动检测（`run.lisp` 所在目录） | — | `MYAGENT_ROOT` |

<details>
<summary><b>全部环境变量</b></summary>

<br>

| 变量 | 作用 |
|---|---|
| `DEEPSEEK_API_KEY` | DeepSeek API Key（也可用 `/model` 写入配置文件） |
| `DEEPSEEK_MODEL` | 模型名，默认 `deepseek-flash` |
| `DEEPSEEK_BASE_URL` | 接口地址，默认 `https://api.deepseek.com/anthropic` |
| `MYAGENT_SBCL` | 指定 SBCL 可执行文件路径（优先级低于 `bin/`） |
| `MYAGENT_ROOT` | 覆盖项目根目录 |
| `MYAGENT_MEMORY_DIR` | 覆盖记忆目录 |
| `MYAGENT_CONFIG` | 覆盖配置文件路径 |
| `MYAGENT_CURL` | 覆盖 curl 可执行文件名 |
| `MYAGENT_SELF_ITERATION` | 设为 `0` 关闭空闲自省 |
| `MYAGENT_CONTEXT_WINDOW` | 覆盖状态栏的模型上下文上限（tokens） |
| `MYAGENT_COMPACT_CHARS` | 覆盖消息级压缩阈值（字符，默认 800000） |
| `MYAGENT_MAX_TOKENS` | 覆盖单次响应 max_tokens（默认 65536） |
| `NO_COLOR` | 禁用 ANSI 颜色输出 |

</details>

<details>
<summary><b>上下文压缩与 DeepSeek 缓存优化</b></summary>

<br>

- **单条工具结果写入即定型**：不超过 16000 字符时原样保留；更长的保留头尾，中段替换为「已省略 N 行 / M 字符」标记；
- **消息级压缩**（默认超过 800000 字符）：头 3 条 + 尾 12 条原样保留，中段折叠为结构化摘要，绝不拆散 `tool_use` / `tool_result` 配对；
- **前缀缓存友好**：System Prompt 静态、历史只追加、压缩为惰性一次性前缀重写（1.3x 滞后阈值）、省略标记幂等；
- **底部状态栏**（只统计，不做限制）：

```
本轮缓存命中 98% (834K/850K)  ·  deepseek-flash 上下文 3% (27K/1.0M)  ·  会话均 100%
```

可调参数集中在 [`lisp/context-manager.lisp`](lisp/context-manager.lisp) 顶部。

</details>

---

## 🗂️ 项目结构

```text
MyAgent/
├── run.lisp                     # SBCL 启动与模块引导入口
├── start.bat / start.sh         # 启动脚本（优先使用 bin/ 内置运行时）
├── Agents.md                    # 自我迭代纲领（每轮注入 System Prompt）
├── .env.example                 # 环境变量示例
├── bin/                         # 内置 SBCL 运行时
├── memory/                      # 持久化记忆（不入库）
├── docs/assets/                 # README 图片资源
└── lisp/
    ├── reload-engine.lisp       # 安全热重载引擎（三级快照 / 冒烟自检 / 事务回滚）
    ├── json.lisp                # 纯 CL 实现的 RFC 8259 JSON
    ├── config.lisp              # .env / 配置加载
    ├── ui.lisp                  # ANSI 颜色与语义标签
    ├── file-utils.lisp          # 文件读写、搜索、移动、删除
    ├── markdown.lisp            # 终端 Markdown 渲染
    ├── llm-client.lisp          # DeepSeek 客户端（Anthropic Messages 兼容 + SSE 流式）
    ├── cancel.lisp              # 后台工作线程 + ESC 实时中断
    ├── supervisor.lisp          # 旁路督导子 Agent
    ├── self-iteration.lisp      # 空闲自省子 Agent
    ├── self-iteration-shadow.lisp # 影子克隆验证与合并
    ├── tools.lisp               # 动态工具注册表 + eval_lisp 沙箱
    ├── agent-loop.lisp          # ReAct 主循环（含运行期自动回滚重试）
    ├── context-manager.lisp     # 上下文压缩 + 缓存命中观测
    └── cli.lisp                 # 交互式 REPL（行编辑器 / 粘贴折叠 / 像素画）
```

### 体积参考

| 项 | 大小 |
|---|---|
| SBCL 运行时（`bin/`） | 约 48 MB |
| 运行内存 | 启动约 40 MB，加载全部模块约 100 MB |

---

<div align="center">

**[MIT License](LICENSE)** · Made with λ and 🐋

<sub>Present day, present time. 🖤</sub>

</div>
