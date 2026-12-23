# rebuild UI 设计：函数式核心 API + 注入能力 + 纯渲染

> 目标：把核心 UI 状态、领域操作和宿主能力定义成一套干净的 API，把可定制部分
> 作为函数/数据交给用户；不引入通用事件/effect 数据流协议。

---

## 1. 核心原则

```text
状态       = 不可变数据（ui-state / input-view / editor-state / session）
操作       = 领域函数 API（ui-handle-key / ui-submit / ui-resize / ...）
能力       = 宿主注入的函数 bundle（ui-capabilities）
定制       = display-profile 数据 + 命令/prompt/theme/keymap 函数
渲染       = 纯函数 (state, context) -> screen
输出       = host: screen diff -> op IR -> output/sink -> ANSI
```

没有 `display-event` / `display-effect` ADT，也没有 `interpret-ui-effects`
回灌 event 的循环。需要执行命令/cursor/快照时，领域函数直接调用
`ui-capabilities` 里的函数。

---

## 2. 模块布局

```text
ui/
  core/                    核心状态、输入区、窗口/堆叠/焦点、领域 controller
    state.rkt              ui-state + 纯状态操作（不依赖宿主能力/应用）
    context.rkt            ui-capabilities + ui-context
    controller.rkt         默认 REPL 领域 API（key/paste/submit/notice/resize/theme/focus/close-window）
    window.rkt             统一窗口模型：view + 无限 edit 世界（editor-state + 视口偏移）
    stack.rkt              底部窗口堆叠：layer 上下堆叠、同层左右拆分、weight/ratio、平铺布局
    focus.rkt              焦点顺序/循环：input -> 底部 stack 顺序
    input-view.rkt         输入区纯视图（editor + prompt + mode + workspace + layout）
    input-mode.rkt         shell / sexp 输入模式定义
    workspace.rkt          终端/可用区/输入区几何与底部 dock reserve
    prompt-sync.rkt        prompt/face 与 mode/cwd/theme 同步辅助
  render/                  纯渲染模型与默认渲染器
    default-view.rkt       默认纯渲染器：ui-render -> screen
    geometry.rkt           rect / run / cursor / screen
    styled.rkt             styled-line / face / rgb
    viewport.rkt           vrow / viewport 投影
    frame.rkt              screen diff -> op IR
    op.rkt                 语义终端操作 IR
    prompt.rkt             prompt-spec -> styled-line（ANSI/ops 解析）
    theme.rkt              role -> face、主题预设
    syntax-theme.rkt       syntax role -> face（尊重 profile theme override）
    sexp-theme.rkt / shell-theme.rkt  输入模式语义 layer 合成
  profile/                 可 overlay 的显示配置与解析
    display-profile.rkt    theme / prompt / keymap / input-modes / commands
    profile-view.rkt       profile -> keymap / prompt / theme face 解析
  apps/                    基于核心结构的应用窗口/行为
    completion.rkt         补全应用：纯模型 + 投影到统一底部窗口 + 交互动作
    docs.rkt               文档窗口应用：docs 状态投影 + C-d 切换 + C-x d 查询 + 异步结果
    notices.rkt            notices/error 窗口：默认隐藏，仅在有 notice/error 时显示

docs/                      文档领域（目标解析、模型、man、Racket 文档、协议/helper）
  model.rkt / target.rkt / command-docs.rkt
  man.rkt / racket-docs.rkt / doc-html.rkt
  service.rkt / protocol.rkt / async.rkt / helper-main.rkt

os/linux/
  child-manager.rkt        统一子进程登记/等待/回收（单 owner waitpid）
  helper-process.rkt       独立 helper 进程 supervisor（pipe 协议、独立 pgroup）
  process.rkt / signal.rkt / fd.rkt / ffi.rkt / termios.rkt

output/
  host.rkt            display-host + present-screen!（screen diff -> sink）
  sink.rkt            唯一的 op IR -> ANSI 字节输出点

app/
  tui-loop.rkt        唯一 TUI host loop：input pump + signal + 领域 API 调用
  session-capabilities.rkt  真实 ui-capabilities 实现（lease、terminal、snapshot、docs）
  docs-runtime.rkt    懒启动 docs helper 进程 + supervisor/mailbox
  lease-runtime.rkt   前台 lease 下执行 shell/s-exp；仅未捕获内部异常转 notices
  snapshot-ops.rkt    会话快照文件 IO（只换 config-env，不动 runtime）
  signal-support.rkt  signalfd 事件汇总（TERM/HUP + SIGCHLD）
  input-pump.rkt      one-shot 输入读取泵
  repl-runner.rkt     组装 session/profile/state 并启动 tui-loop
  boot.rkt            signal policy + terminal open/close + 退出清理
```

---

## 3. 核心 API

### 3.1 状态 `ui/core/state.rkt`

```racket
(struct ui-state
  (input                 ; input-view：live 输入区
   notices               ; listof string（由 ui/apps/notices.rkt 投影为底部窗口）
   running?              ; boolean
   theme                 ; hash role -> face
   stack                 ; bottom-stack：底部窗口层 + 焦点 id
   key-prefix)           ; #f | 'c-x | 'c-w：两键命令前缀（C-x d / C-w d）
  #:transparent)
```

输入时状态窗口只有**底部窗口**一种：`input` 是独立输入区，不属于底部窗口
列表；所有状态窗口放在 `stack` 中。`bottom-stack`：

```racket
(struct bottom-slot  (window weight))      ; 同层宽度按 weight/ratio 分配
(struct bottom-layer (id slots height))    ; 一层横向 band；height #f=自动
(struct bottom-stack (layers focus))       ; layers 从上到下；focus='input|window-id
```

- 每一层上下堆叠；同一层可放多个窗口左右拆分，宽度按正数 weight 归一化分配。
- 层高：固定 `height` 优先；否则取可见窗口 `preferred-height` 最大值；
  都没有默认 3。
- 空间不足时从底部层往上分配，输入区永远至少保留 1 行，上层放不下会被裁掉。
- 所有底部窗口统一为 `window = editor-state(view + 无限 edit 世界) +
  top-line/left-column 视口偏移 + 可见/可聚焦/是否显示光标/边框/meta`。
  `show-cursor? = #f` 的窗口在聚焦时不产生窗口光标，终端光标随之隐藏。
  窗口不存 rect，rect 由 `layout-bottom-stack` 派生。
- `focus` 是 `'input` 或某个可见可聚焦窗口 id；隐藏/移除/不可聚焦自动回退 `'input`。
- 核心不实现窗口业务编辑/输入策略；应用更新 window 的 document/selection/meta，
  核心提供布局、焦点、view 滚动和通用渲染。

核心状态 API：

```racket
ui-state-set-input / ui-state-set-notices / ui-state-set-theme
ui-state-clear-notices
ui-state-resize / ui-state-set-mode / ui-state-toggle-mode
ui-state-reset-input / ui-state-set-input-view-text

ui-state-stack / ui-state-set-stack / ui-state-layout
ui-state-add-bottom-window / ui-state-add-bottom-layer
ui-state-split-window / ui-state-remove-window / ui-state-remove-layer
ui-state-update-window / ui-state-set-window-text / ui-state-set-window-visible
ui-state-set-window-weight / ui-state-set-layer-height

ui-state-focus-id / ui-state-focus-window / ui-state-set-focus
ui-state-completion / ui-state-set-completion
```

stack 总高度会作为 input-view 的 bottom dock reserve，输入区始终平铺在底部
窗口上方；高度变化导致 `layout-input` 的 `scroll-origin` 上移时，controller
调用 `scroll-up!` capability 把真实终端内容向上滚动，且滚动后把 input anchor
稳定到新的物理 top-row，避免在历史与输入之间留下空行或反复滚动空行。

`input-view` 自己持有：editor document/selection、prompt-line、mode/locked?、
workspace（terminal/usable/input-window 几何）、anchor、face override。

底部布局结果：

```racket
(struct bottom-layout
  (input-rect stack-rect layer-rects window-rects total-height))
```

`ui-state-layout` 从 state 纯计算得到当前 input rect、各层 rect、各窗口 rect。

### 3.2 上下文与能力 `ui/core/context.rkt`

```racket
(struct ui-capabilities
  (run-source        ; (session source) -> (values session' status exit-code-or-#f [notices])
   run-sexp          ; (session source) -> (values session' status values exit-code-or-#f [notices])
   print-values!     ; (listof any) -> void
   query-cursor      ; () -> (values ok? row col)
   commit-line!      ; () -> void           终端换行/scrollback 交接
   scroll-up!        ; (lines) -> void      输入区变高时滚动
   save-snapshot!    ; (session path) -> (values session' notice)
   load-snapshot!)   ; (session path) -> (values session' notice)
  #:transparent)

(struct ui-context (session profile capabilities) #:transparent)
```

`make-ui-capabilities` 接受全部 keyword 参数并校验为 procedure。测试注入 fake，
真实运行由 `app/session-capabilities.rkt` 提供 lease/terminal/snapshot 实现。
`run-source` / `run-sexp` 可在原有返回值后追加一个 `notices` 值
（listof string；也容忍单个 string）；老 fake 只返回基础值时 controller
视为无 notices。

真实执行路径中，`app/lease-runtime.rkt` 把命令 stderr 直接留给前台终端：
command not found、builtin/展开错误、shell 语法错误以及 s-exp read/runtime
错误都属于 shell 回显，不进入 notices 窗口。只有未捕获的内部/宿主异常
（项目问题）才转成 `magicsh: ...` notice；命令结束后把 notices 随 capability
返回值交回 controller，由 `ui-notice` 打开 notices/error 窗口。普通非零退出
状态不单独弹窗（仍写入 `$?`）。job Done/Stopped 等异步通知继续通过 notices
窗口展示。

### 3.3 领域 API `ui/core/controller.rkt`

```racket
;; 构造默认状态
(make-default-ui-state profile
  #:rows #:cols #:reserve #:anchor-row #:anchor-col #:cwd #:theme)

;; 所有 action 统一返回 (values state' context' exit-code-or-#f)
(ui-handle-key    state context key mods)
(ui-handle-paste  state context text)
(ui-submit        state context)
(ui-cancel        state context)
(ui-toggle-mode   state context)
(ui-set-theme     state context theme)
(ui-focus-window  state context id)        ; 焦点切换（'input | window-id；不可聚焦 no-op）
(ui-focus-cycle   state context [step])    ; 按 input -> 底部 stack 顺序循环
(ui-close-window  state context [id])      ; 通用关窗：默认关聚焦窗口，否则最上层可见

;; 纯状态/CSS 更新
(ui-resize state rows cols) -> state'
(ui-notice state lines) -> state'
(ui-clear-notices state) -> state'
(ui-submit-plan state) -> (list 'empty | 'newline | 'run-shell ...)
```

`ui-submit` 内部按功能组合：

```text
submit-plan
  ├─ 'empty     : commit-line! + query-cursor + reset/prompt + anchor
  ├─ 'newline   : 插入带缩进续行（incomplete shell / 未平衡 sexp）
  ├─ 'run-shell : commit-line! + run-source + 更新 session
  │               + notices -> ui-notice + (非退出) query-cursor/reclaim + reset/prompt
  └─ 'run-sexp  : commit-line! + run-sexp + print-values!
                  + 更新 session + notices -> ui-notice + reclaim/reset
```

编辑输入通过 `editor` 命令体系完成：`ui-handle-key` 先按**焦点**选择行为
（输入区 `mode/editor/global`、补全窗口 `completion/global`、其它底部窗口
只走全局命令 + 核心 view 滚动）→ 自定义 profile 命令或内置 UI 命令或 editor
command → outcome 处理。

核心对普通底部窗口只提供 **view 滚动**：Up/Down/PgUp/PgDn 纵向滚动、
Left/Right 横向滚动；文档编辑与业务键由应用自己处理。
补全窗口是应用实例：shell 模式仅 Tab 打开，s-exp 模式停顿 600ms 后自动打开（输入会重置 timer token）；打开时（即使焦点仍在输入区）临时拥有 `Up/Down/Tab/Enter/Esc/C-g`；`C-o` 立即打开/聚焦补全。
文档窗口是应用实例：`C-d` 唤出/关闭文档窗口，`C-x d` 始终查询输入光标处
命令/标识符（即使补全展开也不受选中候选影响；docs 已打开时补全选中项变化会
follow 更新文档；不抢输入焦点；全局 `C-g` 可关闭 docs）；
聚焦文档窗口时 `C-left` / `C-right`（或 `C-p` / `C-n`）切换历史、`C-l` 锁定、`C-g` 或 `Esc` 关闭，
其余方向键走核心 view 滚动。
notices/error 窗口是应用实例：默认隐藏，`ui-notice` 写入 notice/error 行时
才显示（`error`/`warning`/失败类行用 `error` face，其余用 `notice` face），
清空 notices 或关闭窗口后隐藏；聚焦时 `C-g` / `Esc` 可关闭。
通用关窗快捷键 `C-w d`：优先关闭当前聚焦的底部窗口；焦点在输入区时关闭
最上层可见底部窗口。completion/docs/notices 走各自关闭逻辑，普通窗口直接从
stack 移除。
焦点切换统一用按键 `C-Up` / `C-Down`，按输入区 + 底部窗口堆叠顺序
（input -> layers top-to-bottom / windows left-to-right）循环前进/后退。
补全聚焦时输入普通字符会回到输入区继续输入。
会话内输入历史（不持久化）按 `shell`/`sexp` 模式分道记录提交过的输入：
输入区首行按 `Up` 回溯上一条、末行按 `Down` 前进并在越过最新项时恢复原草稿；
多行输入内部 `Up/Down` 仍是光标行移动；手动编辑、取消或提交结束浏览。
鼠标/滚轮暂不接入（开启 mouse tracking 会阻止终端原生 scrollback）。

### 3.4 渲染 `ui/render/default-view.rkt`

```racket
(ui-render state context) -> screen
```

纯函数；尺寸来自 state 内 `input-view` workspace（`ui-resize` 显式更新状态）。
流程：

```text
input-view layout (top input rect) -> styled lines/viewport/runs -> base screen
  + bottom-stack layout:
      每一层按 rect 平铺，层内按 weight 左右拆分
      每个窗口从统一 editor-state document 绘制：
        top-line / left-column 裁剪到 content rect（细实线边框）
        可选 meta['line-faces] 逐行语义 face
  -> focus-aware cursor（输入区光标或聚焦窗口 editor 光标）
```

文档应用把自己的 `docs-state` 放在 window.meta['docs']，把文档行投影到
window.editor，把 `docs-title/docs-section/docs-body/...` 行 face 放在
meta['line-faces']；外部命令 man 与 Racket 库文档由独立 helper 进程
异步计算，通过 `ui-capabilities` 的 docs-submit/drain/ready 与 tui-loop 的
docs-ready 事件回灌，不阻塞输入循环。

补全应用把自己的 `completion-state` 放在 window.meta['completion]，同时将
候选写入 window.editor document、选中行写入 selection、滚动写入 top-line、
`preferred-height = min(count, 6) + 2`，`meta['line-faces]` 标记选中行；
notices 应用把 `ui-state.notices` 的行写入 window.editor document，行 face
（`notice` / `error`）放在 meta['line-faces']；窗口默认隐藏，只有
`window-visible? = #t`（即 notices 非空）时才参与布局；高度为
`min(count, 6) + 2` 并优先显示最新行。
补全、文档和 notices 窗口都设置 `show-cursor? = #f`，聚焦时不显示窗口/
终端光标。核心渲染器不认识 completion/notices；文档/notice/env diff 等窗口
同样只需更新统一 window 的 document/meta。

`screen`、`styled-line`、`op IR` 是渲染数据值；ANSI 只在 `output/sink.rkt` 生成。

### 3.5 宿主循环 `app/tui-loop.rkt`

```text
初始化 session/profile/state/context/capabilities
loop:
  input-pump / signalfd sync
  TUI key    -> ui-handle-key
  TUI paste  -> ui-handle-paste
  TUI resize -> terminal-update-size! + ui-resize state
  SIGCHLD    -> job-notice-tracker-poll! + ui-notice
  TERM/HUP   -> finish + session-hup-jobs!
  命令后尺寸变化 -> ui-resize state 同步
  screen = ui-render state context
  present-screen! display-host last-screen screen
```

宿主只做：读 TUI 事件、调用领域 API、执行注入能力、screen diff 输出。
没有任何 effect 解释器或 follow-up event 队列。

> ⚠️ 信号/进程不变量：shell 主进程依赖 signalfd 接收 SIGCHLD。所有主进程
> 子进程由 `os/linux/child-manager.rkt` 统一登记/回收；可能的阻塞或第三方
> 异步能力（如 docs helper）必须运行在独立 helper OS 进程（
> `os/linux/helper-process.rkt`）中。主进程不得使用 Racket `subprocess` 或
> 任何解除 SIGCHLD 阻塞的线程；正常路径纯事件驱动，仅保留每 5 分钟一次的
> watchdog 健康检查/超时重扫兜底。子进程 exit status 只由唯一 owner 消费
> （前台 wait / job reaper / helper supervisor），不存在会抢走 waitpid 状态
> 的通用 poll-all。详见 README §6。

---

## 4. 可定制部分

`display-profile` 是纯 overlay 数据：

```racket
(struct display-profile
  (theme prompt keymap input-modes commands meta) #:transparent)
```

- `theme`：`role -> face | theme-token`；主题预设 `default/bright/mono/solarized`。
- `prompt`：mode key -> prompt spec/token；默认 `default-shell-prompt` /
  `default-sexp-prompt` 使用当前 theme 的 `accent`/`muted`/`prompt` role 着色。
- `keymap`：layer -> `editor/keymap.rkt` 的 flat/layered keymap；默认基于
  `editor/commands.rkt` 的 default layered keymap，叠加 `escape -> cancel`、
  `C-l -> clear-notices`；profile layers 用 `keymap+` 合并。
- `input-modes`：mode-name -> input-mode / token（`resolve-input-mode`）。
- `commands`：
  - symbol key：覆盖按键/UI 命令，签名
    `(state, context, arg) -> (values state' context' exit-code-or-#f)`；
    `arg` 为 `(key . mods)`（按键命令）或调用方传入参数。

用户自定义直接操作 `ui-state` / `ui-context` / `ui-*` API，不需要认识任何
event/effect tag。

---

## 5. 与 `config-env` / `runtime-env` 的边界

- `ui-state` 不持有 `config-env` / `runtime-env`；它们只在 `ui-context.session` 中。
- `run-source` / `run-sexp` 能力返回新的不可变 session；controller 用
  `ui-context-with-session` 更新 context。
- 快照保存/加载通过 capability 完成；加载只替换 session 的 `config-env`，
  不改变 runtime cwd/env。
- `ui-state.theme` 是当前 UI 主题状态；profile 提供初始/默认可视配置。

---

## 6. 测试

- `test-input-view.rkt`：input-view 坐标/滚动/换行/prompt、ui-handle-key、
  ui-submit、capability 调用、cursor reclaim、sexp 模式、scroll-up。
- `test-display-surface.rkt`：纯渲染/ANSI sink、theme/prompt/keymap profile、
  ui-render、present-screen!。
- `test-display-tools.rkt`：UI mode/theme/notice API、`:命令` 按普通 shell
  输入处理、snapshot 文件 IO、profile key 命令覆盖。
- `test-tui-host.rkt`：input pump、job notice tracker、真实 session 下的
  headless UI 执行（shell export、s-expr、exit、notice）。
- `test-window-focus.rkt`：统一 window(view+edit)、底部 stack 层/左右拆分/
  weight、平铺布局与溢出裁剪、焦点顺序/循环、补全窗口投影/光标隐藏、
  通用文档窗口 view 滚动与可选光标、输入区/底部 stack 状态 API。
- `test-notices.rkt`：notices/error 窗口默认隐藏/按问题显示、error/notice
  face、高度上限与最新行、关闭清空回退输入焦点、`C-w d` 通用关窗
  （notices/docs/completion/普通窗口/无窗口 no-op）与未知第二键吞掉。
- `test-error-routing.rkt`：shell/s-exp stderr 直达终端且不产生 notices、
  未捕获内部异常转 notices、run-source / run-sexp capability notices 打开
  notices 窗口、单 string 兼容。
- `test-docs.rkt`：文档目标解析、状态/历史/锁定、异步请求/结果、`C-d`
  切换、`C-x d` 查询、补全 follow 联动、宽字符渲染、helper 进程/child manager
  与信号屏蔽字守卫。
- `test-job-control.rkt` / `test-env.rkt` / `test-runner.rkt` /
  `test-sexp-eval.rkt` / `test-shell-syntax.rkt`：shell 语法/执行/作业控制、
  环境快照与 session 边界。
- `ui-helpers.rkt`：fake capabilities/session/context 测试工具。
