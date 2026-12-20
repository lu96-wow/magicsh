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
  state.rkt           ui-state + 纯状态操作（不依赖宿主能力）
  context.rkt         ui-capabilities + ui-context
  controller.rkt      默认 REPL 领域 API（key/paste/submit/notice/resize/theme）
  prompt-sync.rkt     prompt/face 同步辅助
  default-view.rkt    默认纯渲染器：ui-render -> screen
  profile-view.rkt    display-profile -> keymap / prompt / theme face
  input-view.rkt      输入区纯视图（editor + prompt + mode + workspace + layout）
  window.rkt          多窗口逻辑状态：window / window-state / 几何/可见/聚焦元数据
  focus.rkt           纯焦点逻辑：可聚焦窗口、命中、方向导航、循环切换
  completion.rkt      底部补全文档：前缀/候选/滚动窗口/文档布局（纯）
  display-profile.rkt 可 overlay 的显示配置（theme/prompt/keymap/modes/commands）
  theme.rkt           role -> face、主题预设
  prompt.rkt          prompt-spec -> styled-line（ANSI/ops 解析）
  styled/geometry/viewport/workspace/frame/op  纯渲染模型
  syntax-theme.rkt    syntax role -> face（尊重 profile theme override）

output/
  host.rkt            display-host + present-screen!（screen diff -> sink）
  sink.rkt            唯一的 op IR -> ANSI 字节输出点

app/
  tui-loop.rkt        唯一 TUI host loop：input pump + signal + 领域 API 调用
  session-capabilities.rkt  真实 ui-capabilities 实现（lease、terminal、snapshot）
  lease-runtime.rkt   前台 lease 下执行 shell/s-exp
  snapshot-ops.rkt    会话快照文件 IO（只换 config-env，不动 runtime）
  signal-support.rkt  signalfd 事件汇总（TERM/HUP + SIGCHLD）
  input-pump.rkt      one-shot 输入读取泵
  repl-runner.rkt     组装 session/profile/state 并启动 tui-loop
  boot.rkt            signal policy + terminal open/close + 退出清理
```

---

## 3. 核心 API

### 3.1 状态 `ui/state.rkt`

```racket
(struct ui-state
  (input                 ; input-view
   notices               ; listof string (state only for now)
   running?              ; boolean
   theme                 ; hash role -> face
   windows)              ; window-state: 窗口列表 + 焦点窗口 id
  #:transparent)
```

纯状态操作：

```racket
ui-state-set-input / ui-state-set-notices / ui-state-set-theme
ui-state-clear-notices
ui-state-resize / ui-state-set-mode / ui-state-toggle-mode
ui-state-reset-input / ui-state-set-input-view-text
ui-state-windows / ui-state-set-windows / ui-state-focus-id / ui-state-focus-window
ui-state-set-focus / ui-state-completion / ui-state-set-completion
ui-state-sync-windows
```

默认窗口：`input`（输入区，depth 0）与 `completion`（底部补全文档，depth 10）。
两者是**平铺**关系：补全窗口出现时，输入窗口底部向上收缩（workspace dock
reserve），输入区不会落在补全窗口下面；补全窗口占终端底部行。补全文档窗口
可见/可聚焦但默认不抢焦点；隐藏/移除聚焦窗口时焦点自动回退到下一个可见
可聚焦窗口。

补全 dock 高度变化会改变输入区 `layout-input` 的 `scroll-origin`；controller
在完成补全刷新后比较新旧 origin，需要时调用 `scroll-up!` capability，把真实
终端内容向上滚动/送入 scrollback，从而给底部窗口腾出空间而不覆盖历史。
发生上滚后 controller 会把输入视图的 anchor 稳定到新的物理 top-row，后续
收起 dock / 输入变短不会把输入行再弹回旧底部锚点，避免在历史和输入之间留下
空行、以及反复开合补全时把空行不断推进 scrollback。

`input-view` 自己持有：editor document/selection、prompt-line、mode/locked?、
workspace（terminal/usable/input-window 几何）、anchor、face override。

### 3.2 上下文与能力 `ui/context.rkt`

```racket
(struct ui-capabilities
  (run-source        ; (session source) -> (values session' status exit-code-or-#f)
   run-sexp          ; (session source) -> (values session' status values exit-code-or-#f)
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

### 3.3 领域 API `ui/controller.rkt`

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
(ui-focus-window  state context id)        ; 焦点切换（隐藏/不可聚焦目标 no-op）
(ui-focus-move    state context dir)       ; up/down/left/right 几何最近
(ui-focus-cycle   state context [step])    ; 按窗口序循环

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
  │               + (非退出) query-cursor/reclaim + reset/prompt
  └─ 'run-sexp  : commit-line! + run-sexp + print-values!
                  + 更新 session + reclaim/reset
```

编辑输入通过 `editor` 命令体系完成：`ui-handle-key` 先按**焦点窗口 kind** 选择
keymap layers（输入区 `mode/editor/global`，补全文档 `completion/global`）→
自定义 profile 命令或内置 UI 命令或 editor command → 得到 `transition` outcome →
`submit/cancel/toggle` 交给 controller，其它 outcome 更新 `input-view`、自动
shell/sexp 模式、同步 prompt 并刷新补全。

补全文档打开时（即使焦点仍在输入区）它临时拥有交互键：
`Up/Down` 移动候选、`Tab` 下一个、`Enter` 接受候选、`Esc`/`C-g` 关闭；
`C-o` 打开/聚焦补全文档，`F6` 循环焦点，`M-方向` 方向移动焦点。补全聚焦时
输入普通字符会自动回到输入区继续编辑。候选池默认来自 config-env 的 shell
绑定/变量（shell 模式）或命令定义 + 常用 s-expr 词（sexp 模式）。

### 3.4 渲染 `ui/default-view.rkt`

```racket
(ui-render state context) -> screen
```

纯函数；尺寸来自 state 内 `input-view` workspace（`ui-resize` 显式更新状态）。
流程：

```text
input-view layout (tiled input rect) -> styled lines/viewport/runs -> base screen
  + visible non-input windows by (depth, list order)
  + completion document layout -> bottom tiled window (non-overlapping)
  -> focus-aware cursor (input cursor or focused completion cursor)
```

补全文档窗口固定在终端底部，高度随候选数（最多 6 行内容 + 边框）变化，
并从输入窗口底部预留同样高度；渲染只吃 `window-state` 的几何和
`completion-state`。notices 暂只保留状态。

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
- `test-window-focus.rkt`：多窗口状态/命中/焦点回退、方向导航与循环、
  补全前缀/候选/滚动窗口/底部布局、输入时弹出补全文档、焦点绑定按键分发。
- `ui-helpers.rkt`：fake capabilities/session/context 测试工具。
