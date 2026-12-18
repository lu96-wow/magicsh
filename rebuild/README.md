# magicsh rebuild — 双环境 + 可快照配置 + 显示面骨架

本目录是按 [`../DESIGN.md`](../DESIGN.md) 搭出的**新架构骨架**，目标是先把边界定死、
把纯数据层和可执行骨架跑通，再逐步把旧的 shell 语法/REPL/UI 实现迁进来。
它不依赖旧 `magicsh/` 代码，可单独编译和测试：

```bash
cd rebuild
make test     # raco make main.rkt + raco test tests
make run      # 运行架构演示 main.rkt
```

当前已实现 DESIGN.md 的 **Phase 0 + Phase 1 核心**（纯环境层 + 最小执行边界），
不是完整 shell/终端实现；未实现部分在文末列出。

---

## 1. 分层与模块图

```text
                     ┌──────────────────────────────┐
                     │  ui/display-profile.rkt      │ 显示配置（纯数据，可 overlay）
                     │  ui/surface.rkt              │ 纯状态 + update/render/layout 协议
                     └──────────────────────────────┘
                                  │
env/（纯数据，可快照）             │
  command-spec.rkt  command-spec / sh-def-source / command-ref
  config.rkt        config-env + tombstone + 纯配置操作
  default.rkt       空配置 + core builtins/external = default-config-env
  snapshot.rkt      sexpr / sha1 digest / diff / overlay / snapshot
  runtime.rkt       runtime-env（cwd / inherited env / $? / args）
  process.rkt       进程环境边界转换（非 shell 状态）
  effective.rkt     effective-process-env（派生给子进程的环境）
  racket-context.rkt Racket namespace + requires + session 编译缓存（不快照）

os/linux/（Linux FFI，完全绕开 Racket subprocess/signal 机制）
  ffi.rkt           libc FFI 基础
  fd.rkt            pipe2(O_CLOEXEC)/close/isatty/fd->port
  process.rkt       posix_spawnp + file actions + pgroup + waitpid
  signal.rkt        sigprocmask + signalfd 事件循环（无 Racket signal handler）
  termios.rkt       cooked/raw termios 快照与恢复

tty/
  terminal.rkt      main-screen 终端生命周期 / raw-cooked / paste / cursor
  lease.rkt         foreground handoff lease / DSR cursor query

app/
  input-pump.rkt    one-shot 输入读取泵（foreground 期间不挂起 read-event）
  effects.rkt       display effect 解释器（可注入 headless runtime）
  tui-loop.rkt      D2 TUI host loop：事件转换/input pump/signalfd/surface/lease
  runner.rkt        组装默认 session/profile/surface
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
  process-ops.rkt   spawn/pipe/fd/fa/wait/signal 能力 bundle
  linux-backend.rkt 默认 Linux process-ops + spawn-external 桥接
  foreground.rkt    前台 pgrp/tty 交接 + signalfd 信号转发等待
  signals.rkt       shell-interrupted / shell-signaled / signal-name
  resolve.rkt       PATH/相对路径 executable 解析
  context.rkt       sh-ctx(config,runtime,rctx,io,host,invoker,source-runner,effects)
  computation.rkt   sh-comp + 组合子（seq/and/or/not/subshell/sh-bind）
  control.rkt       break/continue/return/exit 控制流条件
  expand.rkt        带 ctx 的运行期 word/redir 展开（cmdsub/glob/tilde）
  pipeline.rkt      管道 dispatcher：有 process-ops 走真实并发，否则顺序回退
  process-pipeline.rkt 真实 OS pipe/posix_spawn/pgroup/job 执行引擎
  display.rkt       pipeline/command 可读描述
  transform.rkt     完整 AST -> 计算值（控制流/函数/子shell/管道）
  builtins.rkt      echo/pwd/cd/export/unset/test/[/source/eval/set/
                    shift/break/continue/return/exit/help/true/false/:
                    jobs/fg/bg/wait/kill
  compile.rkt       command-spec -> handler；sh-def 在 racket-context 中编译并缓存
  runner.rkt        run-source / run-command 执行边界

sexp/
  forms.rkt         sh-cmd / sh-seq / sh-and / sh-or / sh-not / sh-subshell
  run.rkt           sh-run / sh-run/string（通过 session hook 走显式边界）
  evaluator.rkt     s-exp 求值器：define-sh / bind-shell-command / Racket eval
  api.rkt           s-exp 侧聚合 API（也是 sh-def 编译环境需要的绑定集合）

session.rkt         session = config-env + runtime-env + racket-context
                               + display-profile + host + io
repl.rkt            交互 TUI 入口（make run-repl）
```

依赖方向保持单向：

```text
command-spec -> config -> snapshot
process -> runtime
config + runtime -> effective
context -> computation -> forms/api -> compile -> runner
runner + session 负责装配；ui 只依赖自身纯数据。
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
7. **显示配置与 shell 配置分离**
   - `display-profile` 是独立纯数据，可单独 `display-profile-overlay`；
   - `surface` 只声明 `state/update/render/layout` 纯协议，宿主才写终端。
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
  - 顶层 `(define-sh (name params) body ...)` / lambda 糖
  - 顶层 `(bind-shell-command "x" def)` / `(unbind-shell-command "x")`
  - 普通 Racket `define` / `require` 只改 racket-context，不脏 config/runtime
  - `(sh-run comp)` 通过 session-local hook 走 `run-source` 并回写 config/runtime
- `command-spec` `alias` 支持（动态解析目标定义；missing 报 127）
- 完整 shell 语法层：上述 lexer/parser/expand/redirection/pipeline/control flow/
  function/source/eval/command-substitution/glob 已接通 `run-source`
- 未知命令名会按 POSIX shell 语义走 PATH 外部程序解析；显式 unbind tombstone
  和指向缺失定义的绑定仍然报 127，不会静默 fallback 到外部程序
- 显示面 D0（详见 [`DISPLAY.md`](DISPLAY.md)）：
  - 移植纯渲染基元：styled/geometry/viewport/panel/frame/workspace/prompt/op/sink
  - `display-profile` 纯 overlay（theme/prompt/keymap/input-modes/panels/commands/handlers）
  - `theme` token -> face、`input-mode` shell/sexp、旧 `editor/keymap` layer 查找
  - 纯 `surface` 协议：`surface-ctx` / `surface-size` / `update` / `render` / `layout`
  - 默认 `repl-surface`：编辑/提交/取消/C-t 模式切换/incomplete 检查、notice/help/
    config-diff 面板、自定义命令与事件 handler、无任何终端 I/O
  - `display-host`：解释 write-ops/flush/query-cursor，`present-screen!` 做 frame diff
    并经 `render/sink` 输出 ANSI
  - `config-diff->lines` / `config-diff-panel-spec` / `make-config-diff-panel`
- 显示面 D2（TUI host 集成，详见 [`DISPLAY.md`](DISPLAY.md)）：
  - `tty/terminal.rkt` + `tty/lease.rkt`：raw/cooked 切换、paste 暂停/恢复、
    DSR cursor query、foreground lease handoff
  - `app/tui-loop.rkt`：tui key/paste/resize -> display-event；one-shot input pump；
    `sync input-evt signal-monitor-evt`；SIGCHLD -> job notices；run-command 前后
    lease release/acquire + terminal resize 同步
  - `app/effects.rkt`：display effects 顺序解释（write-ops/flush/query-cursor/
    run-command/run-sexp/notice/exit），可注入 fake runtime 做 headless 测试
  - `app/runner.rkt` / `app/boot.rkt` / `repl.rkt`：默认 session + rich buoy
    surface 的 TUI 入口；boot 在 tui resize monitor 之前安装 signalfd 信号策略
- 显示面 D3（交互工具）：
  - 输入 `:env` / `:diff` 打开 config-env diff 面板；`:help` 打开含 keymap 与
    colon 命令说明的帮助面板；`:close` / `:clear` 关闭/清空面板与通知
  - `:mode shell|sexp` 热切输入模式；`:theme default|bright|mono|solarized`
    通过 `set-display-profile-effect` 热切主题
  - `:snapshot-save FILE` / `:snapshot-load FILE` 导出/导入 config-env 快照
    （host effect 执行文件 IO，不改 runtime cwd）
  - D0 surface 与 rich buoy-surface 都支持 colon 命令
- 74 个单元测试覆盖上述不变量、完整语法层、进程/信号/作业控制与显示面 D0-D3

下一阶段（对应 DESIGN.md Phase 1-4）：

1. **shell 语法剩余边界**：heredoc/here-string、算术 `(( ))`、高级参数展开
   （`${VAR:-default}` 等）、`printf`/`read`、alias/trap。
2. **补全 command-spec 能力**：`alias` / `composition` / `sh-pipe`、更多 builtins
   （`test` `source` `eval` `shift` `set` 等）以及 `source` 脚本对 config-env 的更新。
3. **s-exp 求值增强**：当前已实现顶层 `define-sh` / `bind-shell-command` /
   `sh-run` 与 Racket 侧边界；后续补 `define-sh` 嵌套/宏形式、s-exp 输出显示、
   `require` 记录到 racket-context requires、动态 def 查找/capture 的更多语法。
4. **显示面后续增强**：命令面板/过滤列表、`:env` diff 面板交互式导航、
   显示 profile 的独立序列化/快照、更多主题/输入模式自定义，以及完整迁移旧
   config 配置入口。
5. **终端/REPL 集成**：把 `tty/*` lease/DSR、输入 pump、job notices 与
   session/signal signal-monitor-evt 接到 REPL 事件循环；IO 效果与 display op
   解释器分开。
6. **交互环境工具**：`:env` / diff 面板、快照文件导入导出、overlay 交互命令。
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
