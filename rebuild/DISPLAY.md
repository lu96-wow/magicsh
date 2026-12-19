# rebuild UI 设计：函数式核心 API + 注入能力 + 纯渲染

> 目标：把核心 UI 状态、领域操作和宿主能力定义成一套干净的 API，把可定制部分
> 作为函数/数据交给用户；不引入通用事件/effect 数据流协议。

---

## 1. 核心原则

```text
状态       = 不可变数据（ui-state / input-view / editor-state / session）
操作       = 领域函数 API（ui-handle-key / ui-submit / ui-resize / ...）
能力       = 宿主注入的函数 bundle（ui-capabilities）
定制       = display-profile 数据 + 命令/面板/prompt/theme/keymap 函数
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
  controller.rkt      默认 REPL 领域 API（key/paste/submit/colon/notice/resize/theme）
  colon-builtins.rkt  内置 colon 命令（:env/:mode/:theme/snapshot）
  prompt-sync.rkt     prompt/face 同步辅助
  default-view.rkt    默认纯渲染器：ui-render -> screen
  profile-view.rkt    display-profile -> keymap / prompt / theme face
  input-view.rkt      输入区纯视图（editor + prompt + mode + workspace + layout）
  display-profile.rkt 可 overlay 的显示配置（theme/prompt/keymap/modes/panels/commands）
  colon-command.rkt   :env / :help / :mode ... 命令文档与解析
  panels.rkt          panel-spec / help/config-diff/notice 面板
  theme.rkt           role -> face、主题预设
  prompt.rkt          prompt-spec -> styled-line（ANSI/ops 解析）
  styled/geometry/viewport/workspace/panel/frame/op  纯渲染模型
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
   notices               ; listof string
   show-help?            ; boolean
   config-diff           ; #f | config-diff
   running?              ; boolean
   theme)                ; hash role -> face
  #:transparent)
```

纯状态操作：

```racket
ui-state-set-input / ui-state-set-notices / ui-state-set-theme
ui-state-open-help / ui-state-open-config-diff / ui-state-close-panels
ui-state-clear-notices
ui-state-resize / ui-state-set-mode / ui-state-toggle-mode
ui-state-reset-input / ui-state-set-input-view-text
```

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
(ui-handle-colon  state context input)     ; ":env" / ":help" / ...
(ui-submit        state context)
(ui-cancel        state context)
(ui-toggle-mode   state context)
(ui-set-theme     state context theme)

;; 纯状态/CSS 更新
(ui-resize state rows cols) -> state'
(ui-notice state lines) -> state'
(ui-clear-notices state) -> state'
(ui-open-help state) -> state'
(ui-open-config-diff state diff) -> state'
(ui-close-panels state) -> state'
(ui-submit-plan state) -> (list 'empty | 'newline | 'colon ... | 'run-shell ...)
```

`ui-submit` 内部按功能组合：

```text
submit-plan
  ├─ 'empty     : commit-line! + query-cursor + reset/prompt + anchor
  ├─ 'newline   : 插入带缩进续行（incomplete shell / 未平衡 sexp）
  ├─ 'colon     : ui-handle-colon
  ├─ 'run-shell : commit-line! + run-source + 更新 session
  │               + (非退出) query-cursor/reclaim + reset/prompt
  └─ 'run-sexp  : commit-line! + run-sexp + print-values!
                  + 更新 session + reclaim/reset
```

编辑输入通过 `editor` 命令体系完成：`ui-handle-key` 查 keymap → 自定义 profile
命令或 editor command → 得到 `transition` outcome → `submit/cancel/toggle`
交给 controller，其它 outcome 更新 `input-view`、自动 shell/sexp 模式并同步 prompt。

### 3.4 渲染 `ui/default-view.rkt`

```racket
(ui-render state context) -> screen
```

纯函数；尺寸来自 state 内 `input-view` workspace（`ui-resize` 显式更新状态）。
流程：

```text
input-view layout -> styled lines/viewport/runs -> base screen
  + notices panel
  + display-profile panels
  + help/config-diff panels
  -> compose-panels -> screen
```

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
  (theme prompt keymap input-modes panels commands meta) #:transparent)
```

- `theme`：`role -> face | theme-token`；`:theme` 预设 `default/bright/mono/solarized`。
- `prompt`：mode key -> prompt spec/token；默认 `default-shell-prompt` /
  `default-sexp-prompt` 使用当前 theme 的 `accent`/`muted`/`prompt` role 着色。
- `keymap`：layer -> `editor/keymap.rkt` 的 flat/layered keymap；默认基于
  `editor/commands.rkt` 的 default layered keymap，叠加 `escape -> cancel`、
  `C-l -> clear-notices`；profile layers 用 `keymap+` 合并。
- `input-modes`：mode-name -> input-mode / token（`resolve-input-mode`）。
- `panels`：`panel-spec` 列表；render 时用 `panel-ctx`（含 `ui-context`、state、
  尺寸、notices、config-diff）转换为 panel 并 `compose-panels`。
- `commands`：
  - symbol key：覆盖按键/UI 命令，签名
    `(state, context, arg) -> (values state' context' exit-code-or-#f)`；
    `arg` 为 `(key . mods)`（按键命令）或调用方传入参数。
  - string key：覆盖 colon 命令，签名
    `(state, context, args-list) -> (values state' context' exit-code-or-#f)`。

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
  ui-render、panel overlay、custom panel、present-screen!。
- `test-display-tools.rkt`：colon 命令、:env/:help/:mode/:theme/:clear、
  snapshot 命令/文件 IO、profile key/colon 命令覆盖。
- `test-tui-host.rkt`：input pump、job notice tracker、真实 session 下的
  headless UI 执行（shell export、s-expr、exit、notice）。
- `ui-helpers.rkt`：fake capabilities/session/context 测试工具。
