# rebuild 显示面设计：display-profile + pure surface + semantic op IR

> 目标：把输入区/prompt/主题/keymap/面板/通知/配置差异视图统一成**纯数据 +
> 纯协议**，宿主只在最外层写终端和处理事件。显示面独立于 `config-env` 快照，
> 但与 `runtime-env` / `config-env` 一样可组合、可 overlay、可测试。

---

## 1. 分层与边界

```text
+--------------------------------------------------------------+
| host / TUI loop (tty lease, signalfd, input pump, DSR)       |
|   * read raw terminal events                                 |
|   * interpret display effects (write-ops/flush/query-cursor) |
|   * convert events -> display-event                          |
+-----------------------------+--------------------------------+
                              | events / effects
+-----------------------------v--------------------------------+
| surface (pure)                                                |
|   state/update/render/layout                                  |
|   update : (state, event, surface-ctx) -> (state', effects)  |
|   render : (state, size, surface-ctx) -> screen               |
|   layout : (state, size) -> workspace                         |
+-----------------------------+--------------------------------+
                              | uses tokens/specs
+-----------------------------v--------------------------------+
| display-profile (pure, overlayable)                           |
|   theme / prompt / keymap / input-modes / panels /            |
|   commands / handlers / meta                                  |
+-----------------------------+--------------------------------+
                              | renders to
+-----------------------------v--------------------------------+
| semantic UI IR (pure)                                         |
|   styled-line/face -> viewport -> screen(runs/cursors) ->     |
|   panel composition -> frame diff -> op IR                    |
|   render/sink: op IR -> ANSI bytes (ONLY here)                |
+--------------------------------------------------------------+
```

硬约束：

1. **surface 不写终端**：不调用 `current-output-port`、不读写 termios、不读事件。
2. **surface 不做进程/信号控制**：foreground command 由 host 在 cooked/raw 切换
   和信号策略安装后执行；surface 只产出 `run-command-effect`。
3. **不是 Racket signal handler**：host 事件循环用 signalfd/sync 等待输入/信号；
   surface 不接触 `exn:break`。
4. **配置数据与显示配置分离**：`config-env` 管命令/变量，`display-profile` 管
   主题/prompt/keymap/模式/面板；二者独立 overlay/快照。
5. **渲染与终端字节分离**：`ui/styled.rkt` 只存语义 `face`；ANSI 只在
   `render/sink.rkt` 生成。

---

## 2. display-profile：可组合显示配置

```racket
(struct display-profile
  (theme          ; hash role -> face | theme-token
   prompt         ; hash mode -> prompt-spec | prompt-token
   keymap         ; hash layer -> flat/layered keymap (or token)
   input-modes    ; hash mode-name -> input-mode | mode-token
   panels         ; listof panel-spec
   commands       ; hash command-name -> handler spec/procedure
   handlers       ; hash event-kind -> handler spec
   meta)          ; provenance / version
  #:transparent)
```

- `display-profile-overlay base overlay`：右值优先；`panels` 追加；keymap 对同一层
  的 keymap 值做 `keymap+` 合并（非 keymap token 直接覆盖）。
- `empty-display-profile` / `default-display-profile` 是纯值。
- profile 可以整体随 session 保存，也可独立 overlay：
  ```racket
  (define profile1
    (display-profile-overlay default-display-profile
      (display-profile
        #:theme (hash 'accent 'bright)
        #:panels (list config-diff-panel))))
  ```
- 可序列化策略：profile 内的 theme/prompt/keymap/mode/panel 原始描述尽量是数据；
  动态 prompt thunk、命令过程、事件 handler 属于宿主侧代码引用，不要求进快照。

### 2.1 主题 role -> face

- role 示例：`accent` `prompt` `error` `notice` `bracket-depth-N` `syntax-*`
  `word-color-N`。
- theme 值是 `face`（来自 `ui/styled.rkt`）或 token 符号；token 由
  `ui/theme.rkt` 的内置默认主题解析。这样测试/用户 profile 可保持轻量符号，
  同时支持直接 face/主题 overlay。
- face = `(fg bg attrs)`，不含 ANSI；只有 sink 转 SGR。

### 2.2 prompt

- profile `prompt` 以输入模式名为 key（`'shell` `'sexp` 或自定义）。
- prompt spec 复用 `ui/prompt.rkt`：支持普通 string、ANSI bytes/string、
  styled-line、tui/char ops、零参 thunk（动态 prompt，例如读取 runtime cwd）。
- prompt 在 `surface-ctx` 下解析为 `styled-line`；surface render 时拼接输入首行。

### 2.3 keymap

- profile `keymap` 以 layer 名为 key（`global` / `editor` / `shell` / `sexp` /
  自定义）。layer 值可以是 `editor/keymap.rkt` 的 flat/layered keymap，经
  `keymap-lookup` 按 mode -> editor -> global 查找。
- 查找结果是一个 command 名/符号或 `editor/command.rkt` 的 command 对象。
  `keypress` 事件先查 keymap；命中后交给 `commands` 表中同名 handler；未命中则
  走 input-mode 默认编辑行为。
- 默认 keymap：
  - `enter` -> `submit`
  - `C-c` / `escape` -> `cancel`
  - `C-t` -> `toggle-mode`
  - `backspace` -> 编辑退格（默认 surface 内置命令）
  - `C-l` -> `clear-notices`（示例显示命令）
- 后续可直接把旧 `editor/keymap.rkt` 的 layered/scope 语义完整暴露给配置。

### 2.4 input-modes

```racket
(struct input-mode
  (name           ; symbol
   kind           ; 'line | 'sexp | custom
   prompt-key     ; mode key used in profile prompt
   locked?        ; #t only via explicit toggle, follow buffer content otherwise
   submit-policy  ; 'always | 'balanced | 'nonblank
   meta)
  #:transparent)
```

- 默认 `shell-mode`：mode `'shell`，接受任意文本，空行/不完整输入可继续编辑。
- 默认 `sexp-mode`：`submit-policy = 'balanced`（括号/字符串平衡后才运行）。
- 自定义 mode 是纯数据；其 scanner/theme/submit 逻辑由 handler/commands 提供。
- `C-t` 切换规则：shell -> 锁定 sexp；任意 sexp -> shell；锁定态不被自动推导
  覆盖。

### 2.5 panels

```racket
(struct panel-spec
  (id placement render keymap events meta) #:transparent)
```

- `render : (panel-ctx) -> (values screen/style optional)`，纯函数；输出交给
  `ui/panel.rkt` 的 `compose-panels` 叠加到基础 screen。
- `placement` 描述锚点/尺寸策略（`float` / `bottom` / `top` / `center` 等），
  默认 surface 使用 `place-panel` 计算 `rect`。
- 内置示例面板：
  - `notice-panel`：异步 job Done/Stopped / 命令提示；
  - `help-panel`：显示 keymap/命令列表；
  - `config-diff-panel`：用 `env/snapshot.rkt` 的 `config-diff` 渲染
    `config-env-diff` 结果（定义/绑定/变量/导出变化）。
- 面板可覆盖/隐藏 live 输入光标；`compose-panels` 已处理被覆盖区域。

### 2.6 commands / handlers

- `commands` 是显示侧命令表：name -> 内置命令符号或过程
  `(state, event, surface-ctx) -> (values state' effects)`。
- 内置命令名：`submit` `cancel` `toggle-mode` `backspace` `insert-newline`
  `clear-notices` `open-help` `open-config-diff` `close-panel` 等。
- `handlers` 是事件扩展点：event kind -> handler spec/proc；用于插件/自定义事件，
  surface 处理完内置事件后可继续交给 handler。
- handler 只返回 state/effects，不直接 IO；需要写面板就改 state，需要执行命令
  就返回 `run-command-effect`。

---

## 3. surface 协议与 IR

```racket
(struct surface (state update render layout) #:transparent)

;; update : (state, display-event, surface-ctx) -> (values state' effects)
;; render : (state, size, surface-ctx)         -> screen
;; layout : (state, size)                      -> workspace
```

- `surface-ctx` 携带只读环境视图：
  ```racket
  (struct surface-ctx (config-env runtime-env racket-context profile) #:transparent)
  ```
  用于 prompt 动态取 cwd、config diff 面板显示 diff；surface 不修改它们。
- `size = (rows . cols)` 或 `(size rows cols)`；layout 用 `workspace` 表达
  usable / input-window / reserve。
- `render` 产出 `screen`（cells/runs/cursors/regions），不产生字节。host/适配层用
  `render-frame-ops old-screen new-screen` 做脏行 diff 得到 `op` 序列，再经
  `render/sink.rkt` 转 ANSI。
- 显示效果（`ui/display-effect.rkt`）：
  - `write-ops-effect`：携带 `op` 序列，host 调 `write-ops!`；
  - `flush-effect`：flush 输出端口；
  - `query-cursor-effect`：host 通过 DSR/tty lease 查询真实光标并回送
    `cursor-result-event`；
  - `run-command-effect` / `run-sexp-effect`：host 在交给 shell/racket 求值前做
    raw/cooked/tty 交接；
  - `exit-effect`：退出码；
  - `notice-effect`：仅通知宿主/面板，不直接打印。
- 显示事件（`ui/display-event.rkt`）：
  - `key-press`（key name + modifiers，解析自 key spec）
  - `resize`（rows/cols）
  - `notice`（lines）
  - `submit` / `cancel` / `toggle-mode`
  - `command-finished`（status）
  - `cursor-result`（ok? row col）
  - `custom-event`（插件自定义）
- 关键不变量：`render`/`update` 都不产生 ANSI，不做 I/O，不访问终端/全局状态；
  surface 的状态完全由输入事件驱动。

---

## 4. 默认 REPL surface

`ui/repl-surface.rkt` 提供基于 `display-profile` 的默认 pure surface：

- state 包含：profile、rows/cols、mode + locked?、input text/cursor、notice lines、
  panel open state、running?、last rendered screen（仅供 host 做 diff，可选）、
  meta。
- update：
  - `resize` -> 更新尺寸并重算 layout；
  - `key-press` -> profile keymap 查找 -> command/handler；否则按 input-mode
    编辑（插入字符、退格、enter/C-t/escape 等）；
  - `submit` -> 产出 `run-command-effect`（shell）或 `run-sexp-effect`（sexp），
    保留已提交输入到 notices/history（scaffold 阶段先清空输入）；
  - `cancel` -> 清空输入；
  - `toggle-mode` -> shell <-> locked sexp；
  - `notice` -> 更新 notice 面板/行；
  - `command-finished` -> 结束 running，产出 `query-cursor-effect` 或重绘；
  - `cursor-result` -> 重定位 live prompt 锚点。
  - 自定义事件转交 profile handlers。
- render：
  - 生成 prompt + 输入文本的 styled lines（主题 role -> face）；
  - viewport wrap/clip -> runs；
  - 叠加 profile.panels（notice / help / config-diff）；
  - 返回 screen（含 cursor）。
- 默认 profile（`default-repl-display-profile`）用 token 保持纯数据：
  - theme: role -> `'default`/`'accent`/`'error` 等 token；
  - prompt: `shell` -> `default-shell-prompt` token，`sexp` -> `default-sexp-prompt`；
  - input-modes: `shell-mode` / `sexp-mode`；
  - keymap: 默认 global/editor/shell/sexp 的 flat keymap；
  - panels: 默认 no panel（可 overlay 加 notice/config-diff）；
  - commands: 内置显示命令名。

---

## 5. 宿主适配与终端集成

`ui/display-host.rkt` 定义最小宿主接口：

```racket
(struct display-host
  (write-ops!     ; ops -> void
   flush!         ; () -> void
   query-cursor!) ; () -> (values ok? row col)
  #:transparent)
```

- `default-display-host` 使用 `render/sink.rkt` 写 `port`，flush port，
  query-cursor 返回 `(values #f 0 0)`（非 TTY 环境）或交给 tty lease。
- `interpret-display-effects` 顺序解释 effects，返回需要回送给 surface 的合成
  事件（例如 `cursor-result-event`）。
- REPL/TUI 集成阶段（后续）：
  - 输入泵（一次只在 idle arming）把 tui 事件转换成 `display-event`；
  - 主循环 `sync input-evt signal-monitor-evt`；
  - 前台命令执行前取消输入 pump，交给 shell host 的 tty/cooked/raw lease 和
    pgrp 逻辑；命令结束后 DSR 查真实光标 -> `cursor-result-event`；
  - `SIGCHLD` 经 signalfd 唤醒 -> reap jobs -> 产生 `notice-event` -> surface
    更新 notice 面板，不走轮询/不触发 Racket signal handler。

---

## 6. 与 config-env / runtime-env 的关系

- `surface-ctx` 是只读视图；surface 永不 `set!` config/runtime。
- prompt 需要 cwd 时通过 `runtime-env-cwd` 读取（只读）；`cd` 仍由 shell 语义改
  runtime-env，surface 下次 render 自然刷新。
- `config-diff-panel` 只接收两个 `config-env` 或一个 `config-diff`，纯渲染；
  不触发命令表修改。
- 显示命令若需改配置（如“应用快照”），返回 `run-...-effect` 或宿主定义的
  command 效果，由 shell/session 层执行，surface 不直接改 config-env。

---

## 7. 代码布局

```text
rebuild/magicsh/ui/
  display-profile.rkt   profile 纯数据 + overlay
  input-mode.rkt        input-mode struct + 默认 shell/sexp
  theme.rkt             role/token -> face 解析 + 默认调色板
  display-event.rkt     纯显示事件
  display-effect.rkt    纯显示效果
  surface.rkt           surface/surface-ctx 协议
  repl-surface.rkt      默认 pure REPL surface
  panels.rkt            panel-spec + notice/help/config-diff 面板
  op.rkt / styled.rkt / geometry.rkt / viewport.rkt /
  panel.rkt / frame.rkt / workspace.rkt / prompt.rkt   # 移植的纯渲染基元
rebuild/magicsh/render/
  sink.rkt              op IR -> ANSI bytes（唯一序列化点）
rebuild/magicsh/editor/
  command.rkt / keymap.rkt  # keymap/key binding 数据与解析
```

---

## 8. 实现阶段

- Phase D0（已实现）：设计文档 + 基元移植 + display-profile/input-mode/theme +
  display-event/effect + surface-ctx + display-host + 默认 REPL surface 骨架 +
  panel-spec/notice/config-diff 示例 + 单测。
- Phase D1（已实现）：
  - 移植完整 `editor/model/*`、`editor/{state,edit,motion,indent,dispatch,commands,
    shell-scan,sexp-scan}`、`editor/syntax/*`、`ui/{syntax-theme,shell-theme,
    sexp-theme}`、`ui/buoy/*`、`repl/{state,effects}` 到 rebuild；
  - 新增 `ui/buoy-surface.rkt`：把旧 buoy/editor/repl-state 包装成新 pure surface，
    从 display-profile 生成 prompt-config / layered keymap；profile 的
    `current-role->face-override` 可覆盖 scanner role 主题；
  - profile panels（含 help/config-diff）通过 panel-spec-> 叠加到 buoy screen；
  - 单测 `tests/test-buoy-surface.rkt` 覆盖编辑、提交/回收、incomplete 续行、
    C-t 模式切换、主题/keymap override、自定义面板、notice/resize。
- Phase D2（已实现）：
  - 移植 `os/linux/termios.rkt`、`tty/{terminal,lease}.rkt`、
    `app/input-pump.rkt` 到 rebuild；
  - 新增 `jobs/notices.rkt`（显式 job-runtime 的 Done/Stopped notice 跟踪）；
  - 新增 `app/effects.rkt`：可注入 runtime 的 display effect 解释器
    （write-ops/flush/query-cursor/run-command/run-sexp/notice/exit），
    测试可 headless 驱动 surface；
  - 新增 `app/tui-loop.rkt`：tui 事件 -> display-event 转换、one-shot input pump、
    signalfd 与输入 sync、rich buoy surface update/interpret、前台命令 lease
    handoff、命令后终端 resize 同步、SIGCHLD job notice 事件；
  - 新增 `app/runner.rkt` / `app/boot.rkt` / `repl.rkt`：默认 session +
    default-display-profile + rich buoy-surface 的交互入口（`make run-repl`）。
- Phase D3（已实现）：
  - `ui/display-command.rkt`：共享 colon 命令词汇与解析
    （`:env` `:diff` `:help` `:close` `:clear` `:mode` `:theme`
    `:snapshot-save` `:snapshot-load`）；
  - `ui/theme.rkt` 增加预设主题 `default` / `bright` / `mono` / `solarized`；
  - `ui/repl-surface.rkt` 与 `ui/buoy-surface.rkt` 的提交路径拦截 `:` 命令：
    env/diff 面板、help 面板、panel 关闭/清空、mode 热切换、theme 效果、
    snapshot 保存/加载效果；
  - `ui/display-effect.rkt` 新增 `save-config-snapshot-effect` /
    `load-config-snapshot-effect` / `set-display-profile-effect`；
  - `app/effects.rkt` 宿主解释器实现快照文件读写（沿用 config snapshot 格式、不改
    runtime cwd）和 display-profile 热替换，并产生 notice；
  - help 面板列出键盘与 colon 命令说明；
  - `tests/test-display-tools.rkt` 覆盖以上交互与 headless snapshot/theme 效果。

---

## 9. 测试关注点

- `display-profile-overlay` 纯数据、右值优先、panels 追加、keymap 同层合并；
- theme token -> face、prompt spec（ANSI/styled/thunk）-> styled-line；
- surface update/render 纯函数：resize/key/submit/cancel/toggle/notice/
  cursor-result 产生正确 state/effects/screen；
- 面板 overlay 不破坏 base screen、不越界；
- frame diff 只输出脏行、op IR 经 sink 编码为预期 ANSI 字节；
- `config-diff-panel` 输出包含 added-defs/added-bindings/vars/exports 变化；
- host effects 解释顺序与合成 cursor 事件反馈；
- 所有测试不依赖真实终端/TTY。
