# magicsh rebuild — 双环境 + 可快照配置 + 函数式 UI API

本目录是按 [`../DESIGN.md`](../DESIGN.md) 搭出的**新架构骨架**，目标是先把边界定死、
把纯数据层和可执行骨架跑通，再逐步把旧的 shell 语法/REPL/UI 实现迁进来。
它不依赖旧 `magicsh/` 代码，可单独编译和测试：

```bash
cd rebuild
make test     # raco make demo.rkt repl.rkt + raco test tests
make run      # 运行架构演示 demo.rkt
```

当前已实现 DESIGN.md 的 **Phase 0 + Phase 1 核心**（纯环境层 + 最小执行边界），
不是完整 shell/终端实现；未实现部分在文末列出。

---

## 1. 分层与模块图

```text
                     ┌─────────────────────────────────────────────┐
                     │ ui/state.rkt + ui/context.rkt                │
                     │   不可变状态 + 注入 capability 函数          │
                     │ ui/controller.rkt + ui/default-view.rkt      │
                     │   领域操作 API + 纯渲染 (state, ctx)->screen │
                     │ ui/display-profile.rkt                       │
                     │   可 overlay 的主题/prompt/keymap/面板/命令  │
                     └─────────────────────────────────────────────┘
                                  │
ast/（最底层纯数据）               │
  model.rkt         shell AST 结构 + parse error / incomplete 条件
  io.rkt            AST <-> sexpr 编解码（快照保存 shell-function 用）

env/（纯数据，可快照）             │
  command-spec.rkt  command-spec / sh-def-source / command-ref
  config.rkt        config-env + tombstone + 纯配置操作（含 config-env-overlay）
  default.rkt       空配置 + core builtins/external = default-config-env
  diff.rkt          纯 config-env diff 代数（不依赖序列化/codec）
  snapshot.rkt      sexpr codec / sha1 digest / snapshot envelope
  runtime.rkt       runtime-env（cwd / inherited env / $? / args）
  process-env.rkt   进程环境边界转换（非 shell 状态）
  effective.rkt     effective-process-env（派生给子进程的环境）

racket/（Racket 侧环境，不快照）
  context.rkt       Racket namespace + requires + session 编译缓存

os/（OS 能力边界 + Linux FFI，完全绕开 Racket subprocess/signal 机制）
  process-ops.rkt   spawn/pipe/fd/fa/wait/signal 能力 bundle（jobs 依赖）
  signals.rkt       shell-interrupted / shell-signaled / signal-name
  linux/ffi.rkt     libc FFI 基础
  linux/fd.rkt      pipe2(O_CLOEXEC)/close/isatty/fd->port
  linux/process.rkt posix_spawnp + file actions + pgroup + waitpid
  linux/signal.rkt  sigprocmask + signalfd 事件循环（无 Racket signal handler）
  linux/termios.rkt cooked/raw termios 快照与恢复

tty/
  terminal.rkt      main-screen 终端生命周期 / raw-cooked / paste / cursor
  lease.rkt         foreground handoff lease / DSR cursor query

app/
  input-pump.rkt    one-shot 输入读取泵（foreground 期间不挂起 read-event）
  lease-runtime.rkt 前台 lease 下执行 shell/s-exp 的共享适配
  signal-support.rkt signalfd 事件汇总（TERM/HUP + SIGCHLD）
  snapshot-ops.rkt  会话快照文件 IO（只改 config-env，不动 runtime）
  session-capabilities.rkt 真实 ui-capabilities（lease/terminal/snapshot）
  tui-loop.rkt      唯一 TUI host loop：直接调用 ui-* 领域 API
  repl-runner.rkt   组装 session/profile/state 并启动 tui-loop
  boot.rkt          signal policy 前置 + terminal open/close + 退出清理

jobs/（作业控制语义）
  table.rkt         job / job-runtime（存于 runtime-env.extra，不进快照）
  reap.rkt          waitpid(WNOHANG|WUNTRACED) 回收
  select.rkt        job 选择 %/%+/%-/pid、格式化
  operations.rkt    fg/bg/wait/kill/HUP
  notices.rkt       Done/Stopped 异步 notice 跟踪（显式 job-runtime）

exec/（显式执行边界）
  io.rkt            读/写/错误输出能力对象
  effect.rkt        语义效果描述符
  session-hook.rkt  session 局部 sh-run 回调（非全局状态）
  host.rkt          host = spawn-external + 可选 process-ops 后端
  linux-backend.rkt 默认 Linux process-ops + spawn-external 桥接
  foreground.rkt    前台 pgrp/tty 交接 + signalfd 信号转发等待
  resolve.rkt       PATH/相对路径 executable 解析
  context.rkt       sh-ctx(config,runtime,rctx,io,host,invoker,source-runner,effects)
  computation.rkt   sh-comp + 组合子（seq/and/or/not/subshell/sh-bind）
  control.rkt       break/continue/return/exit 控制流条件
  expand.rkt        带 ctx 的运行期 word/redir 展开（cmdsub/glob/tilde）
  pipeline.rkt      管道 dispatcher：有 process-ops 走真实并发，否则顺序回退
  process-pipeline.rkt 真实 OS pipe/posix_spawn/pgroup/job 执行引擎
  stage.rkt         stage IO/redirection/临时 assignment 共享辅助
  transform.rkt     完整 AST -> 计算值（控制流/函数/子shell/管道）
  builtins.rkt      builtin 协议 + 核心 handlers + 注册表
                    （echo/pwd/cd/export/unset/source/eval/set/shift/
                    break/continue/return/exit/help/true/false/:）
  builtin-test.rkt  test / [ 谓词表达式求值器
  builtin-jobs.rkt  jobs/fg/bg/wait/kill 作业控制适配
  compile.rkt       command-spec -> handler；sh-def 在 racket-context 中编译并缓存
  forms.rkt         sh-cmd / sh-seq / sh-and / sh-or / sh-not / sh-subshell
  parse.rkt         shell-parse：shell source -> lazy sh-comp（可放进 define-sh）
  run.rkt           sh-run / sh-run/string（通过 session hook 走显式边界）
  api.rkt           命令计算聚合 API（sh-def 编译环境绑定集合）
  runner.rkt        run-source / run-command 执行边界

sexp/
  evaluator.rkt     s-exp 求值器：define-sh / bind-shell-command / Racket eval

ui/
  state.rkt         ui-state 不可变状态 + 纯状态操作 + 窗口/补全同步
  context.rkt       ui-capabilities + ui-context
  controller.rkt    领域 API：key/paste/submit/notice/resize/theme/focus
  prompt-sync.rkt   prompt / face 与 mode/cwd/theme 同步的纯辅助
  default-view.rkt  默认纯渲染器：ui-render -> screen（输入区 + 窗口组合）
  profile-view.rkt  display-profile -> keymap / prompt / theme face
  input-view.rkt    输入区纯视图与坐标/layout
  window.rkt        多窗口逻辑状态（几何/可见/聚焦/堆叠）
  focus.rkt         焦点逻辑（命中/方向导航/循环）
  completion.rkt    底部补全文档（前缀/候选/滚动窗口/布局）
  display-profile.rkt 可 overlay 显示配置

syntax/
  lexer/parser/word-expand/pattern/display  shell 语法层

editor/
  model/ command/ commands/ dispatch/ edit/ keymap/ state/ motion/ indent
  pair.rkt         输入符号自动配对（括号/引号、skip-over、成对删除；specs 可覆盖）
  shell-scan.rkt / sexp-scan.rkt   编辑器高亮扫描
  highlight/        bracket roles / word color / racket keywords

output/（终端输出宿主，唯一 ANSI 产生点）
  host.rkt          display-host + present-screen!
  sink.rkt          唯一 op IR -> ANSI 字节输出点

session.rkt         session = config-env + runtime-env + racket-context + host + io
                    （display-profile 属于 ui-context，不在 session 中）
demo.rkt            架构演示（make run）
repl.rkt            交互 TUI 入口（make run-repl）
```

依赖方向保持单向（已用 require 图核对：无模块级循环、无分层互指）：

```text
ast/ 是最底层：env/snapshot、syntax/*、exec/*、ui/controller 都可依赖它
env/ + syntax/ -> exec/（computation/forms/api -> compile -> runner）
exec/ -> jobs/ -> os/（process-ops/signals/linux FFI）
sexp/evaluator -> exec/（反向不再成立）
ui/（纯状态 + 领域 API + 纯渲染）-> session/context；session 不依赖 ui
output/ -> ui/（frame/op/styled 纯数据）
app/ 是唯一组合根：组装 session/profile/ui-context/capabilities
```

---

## 2. 已落实的核心不变量

1. **只有配置操作产生新 `config-env`**
   - `ls` / `whoami` 等外部命令：`config-env` 原值返回（测试断言 `eq?` + digest 不变）。
   - `echo` / `pwd` / `true` / `false` / `:`：同样不改配置。
   - `cd`：只替换 `runtime-env` 的 `cwd` / `previous-cwd`，`config-env` 不变。
   - `export` / `unset`：只改 `config-env` 的 vars/exports，`runtime-env` 不变。
   - `run-source` 从不改变 Racket 进程的 `current-directory`；需要进程 cwd/env 时
     只在 host 适配层临时 `parameterize`。
2. **命令定义与 shell 名字绑定分开**
   - `config-env-define-sh` 只写 `command-defs`，不写 `shell-bindings`。
   - `config-env-bind-shell-command` 只写 `shell-bindings`。
   - `bind` 默认存 `def-ref`（跟随重定义），`capture-ref` 显式捕获旧 spec。
   - 绑定指向已删除定义时明确报错并返回 127，绝不静默落到外部程序。
3. **`config-env` 里没有可执行闭包**
   - `command-spec` 只保存 `kind / payload / env-effect / meta`；
     `sh-def` 保存源码 `sh-def-source(name, params, body)`。
   - 编译后的 handler 缓存在 `racket-context` 的 session 侧 cache 中，不进快照。
4. **tombstone 支持 overlay/删除语义**
   - `command-defs`、`shell-bindings`、`var-table`、`export-table`、`option-table`
     都以 tombstone 表示“显式删除/解绑/unset”，overlay 右值优先，旧快照不被修改。
5. **Racket 侧环境独立**
   - `racket-context` 持有 namespace/requires/编译缓存；
   - `sh-def` body 在 `racket-context` 中求值，可引用 `format` 等 Racket 侧函数；
   - 快照只保存 `sh-def-source` 源码，不保存 namespace/依赖/闭包。
6. **PWD/OLDPWD 从 runtime 派生**
   - `cd` 只更新 `runtime-env`；
   - `effective-process-env` 用 runtime cwd/previous-cwd 覆盖/派生 `PWD`/`OLDPWD`，
     再叠加 config 的 vars/exports 和 tombstone 删除。
7. **函数式 UI 核心与宿主能力分离**
   - `display-profile` 是独立纯数据，可单独 `display-profile-overlay`；
   - UI 核心是 `ui-state` 不可变状态 + `ui-*` 领域函数 API；
     宿主能力通过 `ui-capabilities` 函数 bundle 注入；
   - `ui-render` 是纯函数 `(state, context) -> screen`，宿主只负责
     screen diff、终端写入、输入泵与信号；没有通用 event/effect 协议或解释器。
8. **完整 shell 语法 + 原生进程/信号语义**
   - lexer/parser 覆盖引号/展开/glob/cmdsub/重定向/管道/控制流/case/函数；
   - 默认 host 用 posix_spawnp + OS pipe + pgrp + signalfd 实现真实并发管道与
     前台信号转发，完全绕开 Racket subprocess/signal handler；
   - job 表存在于 `runtime-env.extra`（会话运行态，不进配置快照），支持
     jobs/fg/bg/wait/kill/Stopped/Done 与退出 HUP。

---

## 3. 关键 API / 最小体验

```racket
(require "magicsh/session.rkt"
         "magicsh/env/config.rkt"
         "magicsh/env/default.rkt"
         "magicsh/env/runtime.rkt"
         "magicsh/env/snapshot.rkt"
         "magicsh/env/effective.rkt"
         "magicsh/exec/runner.rkt")

(define cfg0 default-config-env)
(define rt0 (initial-runtime-env))          ; cwd/env/args/$? 属于 runtime
(define rctx (make-racket-context))         ; Racket 侧环境，不快照

;; 观察命令：cfg/rt 不脏
(define-values (cfg1 rt1 status1 effects1)
  (run-source cfg0 rt0 rctx "ls -l"))

;; cd：只改 runtime-env
(define-values (cfg2 rt2 status2 effects2)
  (run-source cfg1 rt1 rctx "cd /tmp"))

;; 第一步：只定义 s-exp 命令
(define cfg3
  (config-env-define-sh cfg2 '(greet who)
                        '(sh-cmd "echo" (format "hello ~a" who))))

;; 第二步：显式绑定 shell 名字
(define cfg4
  (config-env-bind-shell-command cfg3 "greet-who" 'greet))

;; shell 调用 -> 输出 hello world
(define-values (cfg5 rt5 status5 effects5)
  (run-source cfg4 rt2 rctx "greet-who world"))

;; 配置 diff：定义与绑定分开显示
(config-env-diff default-config-env cfg4)
;; added-defs = (greet), added-bindings = ("greet-who")

;; 快照只含 config-env；恢复不改当前 cwd / process env
(define snap (config-env-snapshot cfg4))
(define restored (config-env-from-snapshot snap))
```

组合计算与 `sh-bind`：

```racket
(define comp
  (sh-seq (sh-cmd "echo" "a")
          (sh-and (sh-cmd "true") (sh-cmd "echo" "b"))
          (sh-or  (sh-cmd "false") (sh-cmd "echo" "c"))))

(run-source default-config-env rt0 rctx comp)
```

`session` 包装：

```racket
(define sess (make-session #:io (current-io)))
(define-values (sess' status effects)
  (session-run-source sess "export FOO=bar"))
```

---

## 4. 当前实现 vs 下一阶段

已实现：

- `config-env` 纯操作：defs/bindings/vars/exports/options/meta + tombstone
- `config-env-define-sh` / `bind-shell-command` / `unbind` / `capture-ref`
- `config-env->sexpr` / 反序列化 / sha1 digest / `=?` / diff / overlay / snapshot
- `runtime-env` 与 `effective-process-env`
- 核心 builtins：`echo` `pwd` `cd` `export` `unset` `true` `false` `:`
  `test` `[` `source`/`.` `eval` `set` `shift` `break` `continue` `return`
  `exit` `help` `jobs` `fg` `bg` `wait` `kill`
- 外部命令默认 host：Linux posix_spawnp/pipe/signalfd 后端（使用派生 env/cwd，
  不污染宿主；无 Racket subprocess/signal 机制依赖）
- `sh-comp` 计算层与 seq/and/or/not/subshell/bind 组合子
- `sh-def` 源码在 racket-context 中编译执行，可引用 Racket 侧函数
- s-exp 求值器（`eval-sexp-source` / `session-eval-sexp`）：
  - 顶层 `(define-sh (name params) body ...)` / lambda 糖 / 零参
    `(define-sh name body ...)` 简写
  - `(shell-parse "ls -a | grep .")` 把 shell source 解析成 lazy `sh-comp`，
    可直接作为 `define-sh` body；额外参数按 Racket `format` 的 `~a` 占位
    顺序替换：
    `(define-sh (search pat) (shell-parse "ls -a | grep -- ~a" pat))`
  - `(env-print)` / `(print-env)` / `(env->lines)` 分类打印环境：
    无参数打印当前会话（config-env/runtime-env/racket-context）；
    `(env-print env)` 打印 env 快照（带 digest，只含 vars/exports/options/
    command-defs/shell-bindings/meta 分类）。输出缩进分层、无前置符号，
    类型以 `[builtin]`/`[external]`/`[sh-def]` 等文字后缀保留，颜色仅作
    辅助；默认隐藏与定义同名的规范绑定（`#:all? #t` 可展开），导出变量
    直接附值；`#:color?` 默认 `'auto`（仅终端上色，支持 `#t`/`#f`），
    并支持 `#:sections`（如 `'(vars shell)`）、`#:max-width`、
    `#:max-entries`；`env->lines` 总是纯文本并接受同样的过滤参数。
    `env-add` 覆盖同名项和 `env-sub` 删除不存在的项时向 stderr 输出 warning
  - 环境计算 API：`env` 是可操作快照对象（config-env + snapshot/digest）。
    `(current-env)` / `(env-empty)` / `(env-default)` /
    `(env-add env1 env2 ...)`（两个及以上 env，右优先 overlay） /
    `(load-env PATH)` / `(save-env ENV PATH)` / `(env-use env)`；
    `(env-ref 类别 env [key])` 查分类数据；
    `(env-ref-vars env)` / `(env-ref-sexp-func env)` /
    `(env-ref-shell-func env)` / `(env-ref-shell env)` 返回子 env 快照；
    单条修改用独立的 `env-set-var` / `env-unset-var` / `env-set-exported` /
    `env-define-sh` / `env-set-def` / `env-bind-shell-command` /
    `env-set-option` / `env-unset-option` / `env-set-meta` 等
  - 顶层 `(bind-shell-command "x" def)` / `(unbind-shell-command "x")`
  - 普通 Racket `define` / `require` 只改 racket-context，不脏 config/runtime
  - `(sh-run comp)` 通过 session-local hook 走 `run-source` 并回写 config/runtime
- `command-spec` `alias` 支持（动态解析目标定义；missing 报 127）
- 完整 shell 语法层：上述 lexer/parser/expand/redirection/pipeline/control flow/
  function/source/eval/command-substitution/glob 已接通 `run-source`
- 未知命令名会按 POSIX shell 语义走 PATH 外部程序解析；显式 unbind tombstone
  和指向缺失定义的绑定仍然报 127，不会静默 fallback 到外部程序
- 函数式 UI 核心（详见 [`DISPLAY.md`](DISPLAY.md)）：
  - `ui/state.rkt`：不可变 `ui-state`（input-view + notices/running/theme +
    `window-state` 多窗口逻辑状态：窗口列表 + 焦点窗口 id）
  - `ui/window.rkt` / `ui/focus.rkt`：窗口几何/堆叠/可见/聚焦，命中测试、
    方向焦点导航与循环切换；焦点只落在可见且可聚焦窗口
  - `ui/completion.rkt`：底部补全文档纯模型（当前词前缀、候选过滤、滚动窗口、
    文档布局）；候选池来自 config-env shell 绑定/变量或 s-expr 定义/关键词
  - `ui/context.rkt`：`ui-capabilities` 注入函数 bundle + `ui-context`
    （session/profile/capabilities）
  - `ui/controller.rkt`：领域 API `ui-handle-key` / `ui-handle-paste` /
    `ui-submit` / `ui-resize` / `ui-notice` / `ui-focus-window` /
    `ui-focus-move` / `ui-focus-cycle` / ...；`ui-handle-key` 按焦点窗口 kind
    选择 keymap layer；补全文档打开时拥有 Up/Down/Tab/Enter/Esc 交互键，
    `C-o` 聚焦补全、`F6` 循环焦点、`M-方向` 移动焦点；`ui/prompt-sync.rkt`
    承载 prompt/theme 同步
  - `ui/default-view.rkt`：纯渲染 `ui-render state ctx -> screen`，组合平铺的
    输入区与可见窗口（底部补全文档带边框/选中样式/焦点光标，不覆盖输入行或
    历史；打开 dock 时通过 `scroll-up!` 把终端内容上推）；notices 仅保留状态
  - `ui/profile-view.rkt`：display-profile 到 keymap/prompt/theme face 解析
  - `display-profile` 可 overlay：theme/prompt/keymap/input-modes/commands
  - profile `commands` 支持按 symbol 覆盖按键/UI 命令
  - 不存在通用 event/effect 协议或 effect 解释器
- 纯渲染与显示工具：
  - styled/geometry/viewport/frame/workspace/prompt/op/sink
  - 没有 `:命令` 形式的命令语言；冒号前缀输入按普通 shell 输入处理
- TUI host 集成：
  - `tty/terminal.rkt` + `tty/lease.rkt`：raw/cooked、paste、DSR、foreground lease
  - `app/tui-loop.rkt`：input pump + signalfd；直接调用 ui-* 领域 API；
    SIGCHLD -> job notices；命令后终端 resize 同步；screen diff -> sink
  - `app/session-capabilities.rkt`：真实 capability 实现（lease/terminal/snapshot）
  - `app/snapshot-ops.rkt`：会话快照文件 IO，加载只改 config-env
  - `app/repl-runner.rkt` / `app/boot.rkt` / `repl.rkt`：默认 TUI 入口
- 102 个单元测试覆盖 env/语法/进程/作业控制、UI 状态/窗口/焦点/补全/渲染/
  snapshot 与 headless session 执行

下一阶段（对应 DESIGN.md Phase 1-4）：

1. **shell 语法剩余边界**：heredoc/here-string、算术 `(( ))`、高级参数展开
   （`${VAR:-default}` 等）、`printf`/`read`、alias/trap。
2. **补全 command-spec 能力**：`alias` / `composition` / `sh-pipe`、更多 builtins
   （`test` `source` `eval` `shift` `set` 等）以及 `source` 脚本对 config-env 的更新。
3. **s-exp 求值增强**：当前已实现顶层 `define-sh` / `bind-shell-command` /
   `sh-run` 与 Racket 侧边界；后续补 `define-sh` 嵌套/宏形式、s-exp 输出显示、
   `require` 记录到 racket-context requires、动态 def 查找/capture 的更多语法。
4. **UI 后续增强**：先确定平铺窗口模型，再实现窗口功能/布局；
   显示 profile 的独立序列化/快照、更多主题/输入模式自定义。
5. **终端/REPL 集成增强**：真实 TTY 交互场景下的回归测试与终端能力扩展。
7. **可选的更纯 s-exp 子集**：按 DESIGN.md 讨论项收敛 `define-sh` 语法、
   绑定跟随/capture 规则、独立赋值是否进快照等。

---

## 5. 待讨论项在骨架中的临时取舍

- `define-sh` 语法：纯配置 API 接受源码 datum（`'(greet who)` + body forms），
  s-exp 语法糖留到 evaluator 阶段。
- 命令引用：`def-ref` 默认动态跟随重定义；`capture-ref` 稳定捕获。
- 独立赋值/`unset`：独立赋值写 `config-env-var-table`；`unset` 写 tombstone，
  因此能覆盖继承 env；`FOO=bar cmd` 前缀赋值只作为 stage 临时 overlay，不残留
  到 config-env。
- `PWD` / `OLDPWD`：作为 runtime 派生值写入有效进程 env；`previous-cwd` 只存在
  runtime-env，不进配置快照。
- 显示 profile 与 config-env：二者独立，session 同时持有；各自可独立快照/overlay。
- 文件边界：按 DESIGN.md §8 放在本目录 `magicsh/env/*`、`magicsh/exec/*`、
  `magicsh/sexp/*`、`magicsh/ui/*`；稳定后再决定是否回填主目录。
