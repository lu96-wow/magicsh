# magicsh — 交互式 shell + repl + 函数式 TUI

magicsh 是一个交互式 shell + 可编程 repl + 自绘 TUI：
POSIX shell 子集、可快照配置环境、`define-sh` 命令定义、类型化参数绑定、
会话内输入历史，以及纯函数式 UI 核心。

架构、UI 边界、repl/shell 分离以及 shell 语法子集见
[`ARCHITECTURE.md`](ARCHITECTURE.md)。

```bash
racket build.rkt test           # 编译 + raco test tests
racket build.rkt run            # 运行架构演示 demo.rkt
racket build.rkt run-repl       # 启动交互 TUI
racket build.rkt run-tui-demo   # 脚本输入驱动 TUI 演示
racket build.rkt debug-tui-demo # 无头回放并打印每步缓冲区/UI 状态
```

---

## 1. 分层与模块图

```text
                     ┌─────────────────────────────────────────────┐
                     │ ui/core/state.rkt + ui/core/context.rkt      │
                     │   不可变状态 + 注入 capability 函数          │
                     │ ui/core/controller.rkt                       │
                     │   领域操作 API                               │
                     │ ui/render/default-view.rkt                   │
                     │   纯渲染 (state, ctx) -> screen              │
                     │ ui/profile/display-profile.rkt               │
                     │   可 overlay 的主题/prompt/keymap/命令       │
                     │ ui/apps/completion.rkt                       │
                     │   基于核心结构的补全应用                     │
                     │ ui/apps/docs.rkt                             │
                     │   文档窗口：本地/异步文档投影                │
                     │ ui/apps/notices.rkt                          │
                     │   notices/error 窗口：有问题时才显示         │
                     └─────────────────────────────────────────────┘
                                  │
settings.rkt（集中管理的纯设置，外部 config 文件加载暂缓）
  completion-settings  shell/repl 补全开关、repl auto、debounce delay、显示行数
  docs-settings        docs 开关、completion follow 开关、窗口高度、历史上限
  app-settings         默认值 + make-app-settings；随 ui-state 传递，不进 config-env/快照

ast/（最底层纯数据）               │
  model.rkt         shell AST 结构 + parse error / incomplete 条件
  io.rkt            AST <-> sexpr 编解码（快照保存 shell-function 用）

env/（纯数据，可快照）             │
  command-spec.rkt  command-spec / sh-def-source / command-ref
  arg-spec.rkt      参数声明解析 + argv 选项/位置绑定器（类型化参数）
  config.rkt        config-env + tombstone + 纯配置操作（含 config-env-overlay）
  default.rkt       空配置 + core builtins/external = default-config-env
  diff.rkt          纯 config-env diff 代数（不依赖序列化/codec）
  snapshot.rkt      sexpr codec / sha1 digest / snapshot envelope
  runtime.rkt       runtime-env（cwd / inherited env / $? / args / shell-state / extra）
  shell-state.rkt   不可变 shell 运行态寄存器（options/aliases/traps/hash/
                    getopts/umask/$0/$!/fd-table），不进快照
  fd.rkt            shell fd table entry（存于 shell-state.fd-table，不进快照）
  process-env.rkt   进程环境边界转换（非 shell 状态）
  effective.rkt     effective-process-env + shell-var-value（unset/empty 区分）

completion/（函数式补全核心与 provider）
  core.rkt          request/candidate/result + provider 组合代数
  context.rkt       prefix 提取 + shell 上下文分类
  shell.rkt         command/variable/file providers（bindings/alias/keyword/PATH/环境/文件）
  repl.rkt          包装 Racket 补全候选为同类 provider

racket/（Racket 侧环境，不快照）
  context.rkt       Racket namespace + requires + session 编译缓存
                    （含 raw require specs / 本地定义摘要的运行期缓存）
  source.rkt        Racket 源码顶层 form / require spec / 定义扫描
  analysis.rkt      局部绑定（lambda/let/for/match/define-sh ...）分析
  local-docs.rkt    当前输入/会话本地定义摘要
  lex.rkt           Racket symbol token / identifier-at
  pool.rkt          require spec（only-in/prefix-in/rename-in）-> 导出名 + 绑定反查
  module-index.rkt  已安装模块路径索引（require/#lang 补全）
  completion.rkt    repl Racket 语法补全候选池（namespace + 当前输入 + require；
                   project API 候选名来自 project-docs/catalog.rkt）
  docs-source.rkt   Racket 文档查找来源：当前输入/会话本地定义 + require spec
                    绑定反查 + 候选模块（与项目文档分开）

docs/（文档窗口领域与 helper 服务）
  target.rkt        光标词提取 + 来源分发（项目文档 / Racket 文档 / 外部 man）
  model.rkt         文档窗口状态/历史/锁定/失败回退
  text.rkt          集中管理全部文档/提示文本（全英文）
  man.rkt           man(1) capture（helper 内 child-manager 管理）
  racket-docs.rkt + doc-html.rkt   Racket xref/bluebox/HTML 库文档
  service.rkt + protocol.rkt + async.rkt + helper-main.rkt  独立 helper 协议

project-docs/（项目文档：定义与查找来源独立于 Racket 语法/文档）
  catalog.rkt       内置 shell builtin、repl/project API、magicsh-* 主题页
                    （纯数据、全英文）
  source.rkt        command-spec（builtin/sh-def/shell-function/alias/
                    composition/external 目标）、静态 repl API 与项目主题查找

os/（OS 能力边界 + Linux FFI，完全绕开 Racket subprocess/signal 机制）
  process-ops.rkt   spawn/pipe/fd/fa/wait/signal 能力 bundle（jobs 依赖）
  linux/child-manager.rkt 统一子进程登记/等待/回收（前台/后台/helper/capture）
  linux/helper-process.rkt 独立 helper 进程 supervisor（pipe 协议、独立 pgroup）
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
  lease-runtime.rkt 前台 lease 下执行 shell/repl 的共享适配；shell stderr
                   直达终端，仅未捕获的内部异常转 notices
  signal-support.rkt signalfd 事件汇总（TERM/HUP + SIGCHLD）
  snapshot-ops.rkt  会话快照文件 IO（只改 config-env，不动 runtime）
  docs-runtime.rkt  懒启动 docs helper 进程 + supervisor/mailbox
  session-capabilities.rkt 真实 ui-capabilities（lease/terminal/snapshot/docs）
  tui-loop.rkt      唯一 TUI host loop：直接调用 ui-* 领域 API
  startup-config.rkt 启动脚本加载：~/.config/magic/boot（shell）+
                    ~/.config/magic/boot-r（repl，含 env 自动加载）；config 为配置文件名占位
  startup-check.rkt 启动前置检查：Linux/终端/启动目录与 boot/boot-r 语法（不执行；config 占位）
  repl-runner.rkt   加载启动配置 + 组装 session/profile/state 并启动 tui-loop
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
  lookup.rkt        command binding/alias 分类解析（pipeline/compile 共享）
  context.rkt       sh-ctx(config,runtime,rctx,io,host,invoker,source-runner,effects)
                    + 子 shell/pipeline 状态恢复辅助
  computation.rkt   sh-comp + 组合子（seq/and/or/not/subshell/pipe/sh-bind）
  control.rkt       break/continue/return/exit 控制流条件 + errexit 抑制
  expand.rkt        带 ctx 的运行期 word/redir 展开（cmdsub/glob/tilde）
  pipeline.rkt      管道 dispatcher：有 process-ops 走真实并发，否则顺序回退
  process-pipeline.rkt 真实 OS pipe/posix_spawn/pgroup/job 执行引擎
  stage.rkt         stage IO/redirection/临时 assignment 共享辅助
  transform.rkt     完整 AST -> 计算值（控制流/函数/子shell/管道）
  builtins.rkt      builtin 协议 + 核心 handlers + 注册表
                    （echo/pwd/cd/export/unset/source/eval/set/shift/
                    break/continue/return/exit/exec/help/true/false/:）
  builtin-test.rkt  test / [ 谓词表达式求值器
  builtin-jobs.rkt  jobs/fg/bg/wait/kill 作业控制适配
  compile.rkt       command-spec -> handler；sh-def/composition 在 racket-context
                   中编译并缓存
  forms.rkt         sh-cmd / sh-seq / sh-and / sh-or / sh-not / sh-subshell /
                   sh-group / sh-pipe
  parse.rkt         sh-parse：shell source -> lazy sh-comp（可放进 define-sh）
  run.rkt           sh-run / sh-run/string（通过 session hook 走显式边界）
  api.rkt           命令计算聚合 API（sh-def 编译环境绑定集合）
  runner.rkt        run-source / run-command 执行边界

repl/
  evaluator.rkt     repl 求值器：顶层 require 依赖记录 / Racket eval / 注入 api
  api.rkt           define-sh 宏 + bind-shell-command / unbind-shell-command
  prompt-api.rkt    prompt generator API：set-prompt!/set-shell-prompt!/set-repl-prompt!、
                    prompt-* 状态读取/组合子、prompt-run/string
  value.rkt         sh-def-value：define-sh 返回的可调用定义句柄

prompt.rkt          prompt-context + generator 注册表（racket-context 运行期 cache）
                    + 默认 generator + 纯 prompt 函数/组合子

ui/
  core/
    state.rkt       ui-state 不可变状态 + 纯状态操作（应用无关）
    context.rkt     ui-capabilities + ui-context
    controller.rkt  领域 API：key/paste/submit/notice/resize/theme/focus/close-window
    window.rkt      统一窗口模型：view + 无限 edit 世界（editor-state + top/left）
    stack.rkt       底部窗口堆叠：layer 上下堆叠、同层左右拆分、weight/ratio、平铺布局
    focus.rkt       焦点顺序/循环：input -> 底部 stack 顺序
    input-view.rkt  输入区纯视图与坐标/layout
    input-mode.rkt  shell / repl 输入模式定义
    workspace.rkt   输入区/底部 dock 几何
    prompt-sync.rkt prompt / face 与 mode/cwd/theme 同步的纯辅助
  render/
    default-view.rkt 默认纯渲染器：ui-render -> screen（输入区 + 底部 stack）
    geometry.rkt / styled.rkt / viewport.rkt / frame.rkt / op.rkt
    prompt.rkt / theme.rkt / syntax-theme.rkt / repl-theme.rkt / shell-theme.rkt
  profile/
    display-profile.rkt 可 overlay 显示配置
    profile-view.rkt    display-profile -> keymap / prompt / theme face
  apps/
    completion.rkt      补全应用：纯模型 + 投影到统一底部窗口 + 交互动作
    docs.rkt            文档窗口应用：docs 状态投影 + 切换/查询/异步结果处理
    notices.rkt         notices/error 窗口：默认隐藏，有 notice/error 才显示

syntax/
  lexer/parser/word-expand/display  shell 语法层
  arithmetic.rkt    shell 算术表达式（$((...))、((...))、for ((...))）
  quote.rkt         sh-quote：把任意字符串安全引用为单个 POSIX shell word

posix/（POSIX 兼容实现：状态纯函数化 + 内建/模式/选项）
  state.rkt         trap/hash/getopts cursor 的纯函数状态操作（基于 shell-state）
  options.rkt       runtime shell 选项（set -a/-e/-u/-n/-f/-C/-x/-o pipefail）
  alias.rkt         runtime alias table（纯函数更新 shell-state）
  alias-expand.rkt  runtime first-word alias 展开（simple alias 值）
  traps.rkt         signal 归一化/格式化 + trap 表状态操作
  getopts.rkt       纯 getopts option-string 求值
  umask.rkt         纯 umask 八进制/符号模式解析与格式化
  pattern.rkt       POSIX pattern matcher（字符类/范围/取反/转义）
  builtin-meta.rkt  POSIX special builtin 元数据/集合
  common.rkt        builtin 共享 helper（输出/名正则/special-fail）
  printf.rkt        printf 格式与转义实现
  builtins.rkt      POSIX 工具 builtins 注册入口
  builtins/         command/read/getopts/umask/misc(readonly/times/hash)/
                    trap/alias handlers 拆分模块

editor/
  model/ command/ commands/ dispatch/ edit/ keymap/ state/ motion/ indent
  pair.rkt         输入符号自动配对（括号/引号、skip-over、成对删除；specs 可覆盖）
  shell-scan.rkt / repl-scan.rkt   编辑器高亮扫描
  highlight/        bracket roles / word color / racket keywords

output/（终端输出宿主，唯一 ANSI 产生点）
  host.rkt          display-host + present-screen!
  sink.rkt          唯一 op IR -> ANSI 字节输出点

session.rkt         session = config-env + runtime-env + racket-context + host + io
                    （display-profile 属于 ui-context，不在 session 中）
build.rkt           构建/测试/运行入口（Racket）
demo.rkt            架构演示（racket build.rkt run）
repl.rkt            交互 TUI 入口（racket build.rkt run-repl）
```

依赖方向保持单向（已用 require 图核对：无模块级循环、无分层互指）：

```text
ast/ 是最底层：env/snapshot、syntax/*、posix/*、exec/*、ui/controller 都可依赖它
env/ + syntax/ + posix/{pattern,state,options,alias} -> exec/
  (computation/forms/api -> compile -> runner；runner/exec builtins 注册 posix/builtins)
exec/ -> jobs/ -> os/（process-ops/signals/linux FFI）
repl/evaluator -> exec/（反向不再成立）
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

### 2.1 Env 概念：有哪些 env，哪些操作会影响它

magicsh 里“env”不是单一对象，而是按快照/运行态/宿主角逐层分开的几类数据：

| 名称 | 内容 | 是否进配置快照 | 生命周期 / 用途 |
|---|---|---|---|
| `config-env` | `command-defs`、`shell-bindings`、`var-table`、`export-table`、`option-table`、`metadata`，含 tombstone | **是**（`config-env-snapshot`） | 纯配置；`default-config-env` 是默认基线，所有配置 API 返回新值 |
| `env`（`env-*` API） | `config-env` + 规范化 `config-snapshot`/digest | 是（只看 config-env） | `current-env`/`env-empty`/`env-add`/`load-env` 等可组合快照对象；**不含 runtime-env / racket-context** |
| `runtime-env` | `cwd`、`previous-cwd`、`inherited-env`、`status ($?)`、`args`、`shell-state`（options/aliases/traps/hash/getopts/umask/shell-name/last-bg-pid/fd-table）、`extra`（interactive?、job-runtime） | **否** | 会话/进程运行态；`cd`/`set`/`alias`/`trap` 等只改这里 |
| `racket-context` | Racket `namespace`、`requires`、raw `require-specs`、local-def 摘要、session 编译缓存、generation | **否** | Racket repl 求值环境；`define`/顶层 `require`/sh-def/composition 编译缓存只改这里 |
| `effective-process-env` | 子进程环境派生结果：inherited env + runtime `PWD`/`OLDPWD` + config exports/tombstone 删除 | 否（派生值） | 只在 spawn/exec 子进程时使用，不写回全局进程 env |
| 宿主 Racket 进程 env/cwd | 进程环境的 `current-directory` / `getenv` | 否 | `run-source`/快照/`cd` 都不修改；仅外部子进程按派生 env/cwd spawn，`exec CMD` 才替换当前进程镜像 |

补充：`display-profile` 属于 UI 显示配置，不是 env，也不进 config 快照。

#### 操作对 env 的影响

| 操作 / API | `config-env` | `runtime-env` | `racket-context` | 说明 |
|---|---|---|---|---|
| `echo` / `pwd` / `true` / `false` / `:` / `test` / `[` / `printf` / `times` / `help` / 外部命令（`ls` 等） | 不变 | 仅 `status ($?)` 更新；外部命令另记 effects | 不变 | 观察类命令不脏配置；`status` 是一次执行的返回值 |
| `cd` | 不变 | `cwd` / `previous-cwd` 更新 | 不变 | 不改宿主 Racket 的 `current-directory` |
| `export` / `unset` | vars / exports（tombstone）更新 | 不变 | 不变 | 不修改继承的 inherited-env，只影响派生子进程 env |
| 独立赋值 `FOO=bar` | vars 更新（`set -a` 时同时 export） | 不变 | 不变 | 前缀赋值 `FOO=bar cmd` 只是 stage 临时 overlay，不残留 |
| `read` | 写入目标变量（遵守 readonly） | 不变 | 不变 | `IFS` 切分；`-r` 禁止转义 |
| `getopts` | 写入 `VAR`/`OPTARG`/`OPTIND` | shell-state 的 getopts cursor 更新 | 不变 | 两者需要保持一致 |
| `readonly` | 变量值/readonly metadata 更新 | 不变 | 不变 | readonly 属性随 config 快照保存 |
| `set` | 无参数只读打印，不改 | options / args 更新 | 不变 | `set -- args`、`set -e` 等只进 shell-state |
| `shift` | 不变 | `args` 更新 | 不变 | |
| `alias` / `unalias` | 不变 | shell-state aliases 更新 | 不变 | alias 是运行期状态，不快照 |
| `trap` | 不变 | shell-state traps 更新 | 不变 | EXIT trap 在脚本结束时执行，不写 config |
| `umask` | 不变 | shell-state umask 更新 | 不变 | 影响之后创建文件/子进程 |
| `hash` | 不变 | shell-state hash table 更新（无参数只打印，`-r` 清空） | 不变 | |
| `jobs` / `fg` / `bg` / `wait` / `kill`、后台 `&` | 不变 | `extra` 中 job-runtime 更新/可变运行态 | 不变 | job 表是会话运行态，不进快照 |
| `exec`（无 CMD） | 不变 | 当前 fd table 持久化到 shell-state | 不变 | `exec >out` / `exec 3>file` 对后续命令持续生效 |
| `source` / `.` / `eval` / shell function | 取决于内部命令 | 取决于内部命令 | 不变 | 在当前 session 边界内执行，内部配置变更回写 |
| 多 stage pipeline / `( )` / `sh-subshell` | **隔离**：stage/子 shell 内的配置/运行态修改不泄漏 | 仅保留 status/effects 与共享 job-runtime | 不变 | 单 stage 命令仍正常回写 |
| `define-sh` | `command-defs` 更新 | 不变 | 编译缓存 cached | 同时绑定 repl 名字到 `sh-def-value` |
| `bind-shell-command` / `unbind-shell-command` | `shell-bindings` 更新（tombstone） | 不变 | 不变 | 与定义分离 |
| `env-*` / `config-env-*` 纯函数 | 返回新值；**不自动改 session** | 不变 | 不变 | 只有 `(env-use ...)` 会替换当前 session 的 config-env |
| `env-use` | 整个 config-env 被替换（快照语义） | 不变 | 不变 | 不动 cwd/inherited env/racket namespace |
| `load-env` / `env-load` / `save-env` / `env-save` | 读写文件或返回 env，不改当前 session | 不变 | 不变 | 需要组合后显式 `env-use` |
| `config-env-snapshot` / `config-env-from-snapshot` | 只做纯序列化/恢复 | 不变 | 不变 | 快照不含 runtime-env / racket-context |
| 普通 Racket `define` / 顶层 `require` | 不变 | 不变 | namespace / requires / generation 更新 | 不脏 shell 配置快照；顶层 `require` 记录依赖供补全/文档用 |
| `sh-parse` / `sh-parse-ast` / `sh-quote` | 不变 | 不变 | 不变 | 纯构造/解析；不读取 env |
| `sh-run` / `sh-run/string` | 取决于内部命令，回写 session | 取决于内部命令，回写 session | 取决于内部命令 | 通过 session hook 走正常执行边界 |
| 启动脚本 `boot` / `boot-r` | 取决于脚本内容 | 取决于脚本内容 | boot-r 可改 | 只改当前 session；不修改宿主进程 cwd/env；`config` 配置功能暂留空占位 |
| 集中设置 `settings.rkt` | 否 | 否 | 否（经 `ui-state` / `ui-set-settings`） | 仅补全/文档开关与小量 tunables；未来外部 `config` 只暴露开关，不进 env 快照 |

关键边界：

- `runtime-env`、`racket-context`、job-runtime **永远不进** `config-env` 快照；恢复快照不会改当前 cwd/进程 env/namespace。
- 任何 shell 命令执行后 `runtime-env.status` 都会更新为本次 status；上表“不变”指除 `$?` 外的配置/运行态。
- `effective-process-env` 是派生结果，不是可编辑状态；要改子进程环境请用 `export`/`unset` 或 `env-*` + `env-use`。
- 多 stage pipeline / subshell 的子阶段隔离配置/运行态，只有 status、effects 和共享 job-runtime 回到外层。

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

;; 第一步：只定义 repl 命令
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

### 启动脚本

默认 TUI 启动时在挂载实时 UI 前（cooked 模式下）依次加载两个启动脚本：

```text
~/.config/magic/boot        shell 源码；走 run-source，只改 session
~/.config/magic/boot-r      repl 源码；走完整求值器，可自动加载 env
~/.config/magic/config      配置文件名保留；配置功能暂留空占位（当前不加载）
```

- `boot`：适合简单 shell 启动脚本，例如 `export EDITOR=vim`、`alias ll='ls -l'`、
  shell 函数/绑定、`cd` 等；只更新 session 的 `config-env` / `runtime-env`，
  不改 Racket 进程 cwd/env。
- `boot-r`：完整功能入口，支持顶层 `define-sh` / `bind-shell-command` /
  `require` / Racket `define`，以及环境快照 API（`load-env` / `env-use` /
  `env-add` / `env-print` 等），用于启动时自动加载并应用 env：

```racket
;; ~/.config/magic/boot-r
(env-use (load-env "/home/me/.config/magic/env"))
;; 或与 shell boot 合并（右侧优先）：
;; (env-use (env-add (load-env "/home/me/.config/magic/env") (current-env)))
(define greet
  (define-sh (greet who) (sh-cmd "echo" (format "hello ~a" who))))
(bind-shell-command "greet" greet)
```

- 加载顺序：先 shell `boot`，后 `boot-r`，后者可读取/覆盖前者。
  注意 `env-use (load-env PATH)` 会整体替换当前 `config-env`（快照语义）；
  要保留 shell `boot` 中的设置请先 `env-add` 再 `env-use`。
- `config` 是预留的配置文件名，配置加载/格式功能当前为空占位，不会在启动时执行。
- 文件缺失静默跳过；读取/解析/求值错误写入终端 stderr 并继续启动，不会阻塞进入 REPL。
- API：`app/startup-config.rkt` 提供 `default-config-dir`、`boot-path`、
  `boot-r-path`、`config-path`、`load-startup-config`（返回
  `(values session' startup-result)`；测试可传 `#:config-dir` /
  `#:boot-file` / `#:boot-r-file`，旧别名 `#:shell-file` / `#:repl-file` 仍兼容）。

---

## 4. 当前实现 vs 下一阶段

已实现：

- `config-env` 纯操作：defs/bindings/vars/exports/options/meta + tombstone
- `config-env-define-sh` / `bind-shell-command` / `unbind` / `capture-ref`
- `config-env->sexpr` / 反序列化 / sha1 digest / `=?` / diff / overlay / snapshot
- `runtime-env` 与 `effective-process-env`
- 核心 builtins：`echo` `pwd` `cd` `export` `unset` `true` `false` `:`
  `test` `[` `source`/`.` `eval` `set` `shift` `break` `continue` `return`
  `exit` `exec` `command` `type` `read` `getopts` `umask` `readonly` `times` `hash`
  `printf` `trap` `alias` `unalias` `help` `jobs` `fg` `bg` `wait` `kill`
- 外部命令默认 host：Linux posix_spawnp/pipe/signalfd 后端（使用派生 env/cwd，
  不污染宿主；无 Racket subprocess/signal 机制依赖）
- `sh-comp` 计算层与 seq/and/or/not/subshell/bind/pipe 组合子（`sh-pipe`
  顺序连接计算：前一阶段捕获的 stdout 作为后一阶段 stdin，stderr 直通外层，
  状态取最后一阶段；单阶段为恒等值）
- `sh-def` 源码在 racket-context 中编译执行，可引用 Racket 侧函数
- repl 求值器（`eval-repl-source` / `session-eval-repl`）：
  - `(define-sh (name params) body ...)` / lambda 糖 / 零参
    `(define-sh name body ...)` 简写；`define-sh` 是表达式并返回可调用的
    `sh-def-value` 定义句柄（同时写入 `config-env.command-defs` 并把 repl 名字
    绑定到该句柄），可直接传给 `bind-shell-command`，不需要手写 `'name`：
    ```racket
    (define greet (define-sh (greet who) (sh-cmd "echo" who)))
    (bind-shell-command "greet-who" greet)
    ```
    也支持 `(bind-shell-command "greet-who" (define-sh (greet who) ...))`。
  - `define-sh-lambda`：与 `define-sh` 相同的参数声明/绑定/快照语义，但 body
    是普通 Racket 函数，返回值由 `racket-command-comp` 自动提升，不需要写
    `make-comp`：`string`/`bytes`/`char` 原样写 stdout、`exact-integer` 作为
    status、boolean 映射 0/1、`void` 为 0、`(values status output)` 同时输出，
    或返回 `sh-comp`/`sh-ctx -> (values sh-ctx status)` 过程保留完整控制：
    ```racket
    (define-sh-lambda (up (who string #:positional? #t))
      (string-upcase who))          ; 名字只写一次，repl 名字 up 已绑定句柄
    (bind-shell-command "up" up)
    ```
  - **参数绑定**（`env/arg-spec.rkt`）：除了原来的裸 symbol 位置字符串参数，
    `define-sh` 的参数还可是类型化声明 `(name type kwarg ...)`。带类型的声明
    默认是**位置无关的可选选项**：shell 按 `(选项 . 参数)` 成对消费并映射到
    canonical key；选项名前导 `-`/`--` 不是必须的，匹配时忽略：`-a 10`、
    `a 10`、`--alpha 10`、`--alpha=10` 都绑定到同一声明；`--` 结束选项解析。
    支持类型 `string`/`integer`/`number`/`boolean`/`flag`/`path`/`(enum ...)`/
    `(list T)`/`(maybe T)`；支持 `#:aliases`、`#:short`、`#:long`、`#:default`、
    `#:required?`、`#:positional?`、`#:repeat?`。选项缺省时用默认值，必填项/
    类型错误/未知选项/缺参数按 status 2 报错并打印到 stderr。
    ```racket
    (define cmd
      (define-sh (cmd
                  (a integer #:aliases '("-a" "--alpha" "a"))
                  (b string  #:aliases '("-b" "--beta" "b"))
                  (v flag    #:aliases '("-v" "verbose")))
        (sh-cmd "echo" (format "~a|~a|~a" a b v))))
    (bind-shell-command "cmd" cmd)
    ;; shell: cmd -b hello a 10 -v  -> 10|hello|#t
    ```
  - `(sh-parse "ls -a | grep .")` 把 shell source 解析成 lazy `sh-comp`，
    可直接作为 `define-sh` body；额外参数按 Racket `format` 的 `~a` 占位
    顺序替换：
    `(define-sh (search pat) (sh-parse "ls -a | grep -- ~a" pat))`
  - `(sh-quote STRING)` 把参数安全引用为单个 shell word（例如含 `||`、空格、
    引号、`$`、`;` 的值），搭配 `sh-parse` 的 `~a` 占位使用，避免特殊字符被当作
    shell 语法；固定 argv 场景仍优先 `sh-cmd`。
  - repl 公共 API 同时导出 config-env 快照/diff（`config-env-snapshot` /
    `config-env-from-snapshot` / `config-env-diff` / `config-env-digest` /
    `config-env=?`）、`runtime-env` 纯数据类型与选择器，以及 `sh-def-value?`
    等定义句柄检查函数。
  - `sh-parse` / `sh-parse-ast` 是纯解析边界；它们不读取
    `config-env`/`runtime-env`，也不做 dialect/profile 切换；当前实现的语法
    子集见 [`ARCHITECTURE.md`](ARCHITECTURE.md) §11，未实现语法在解析阶段失败。
  - `(env-print)` / `(print-env)` / `(print-save-env)` / `(env->lines)` 分类打印环境：
    无参数打印当前会话（config-env/runtime-env/racket-context）；
    `(env-print env)` 打印 env 快照（带 digest，只含 vars/exports/options/
    command-defs/shell-bindings/meta 分类）；`(print-save-env PATH)` 从保存的
    env 快照文件加载并按同样的规范格式打印（无参数或空路径打印当前会话），
    每行以换行结束、值内换行按字符串转义，返回 void；REPL 顶层自动输出会
    抑制内部运行时对象：`env` / `config-env` / `config-snapshot` 快照、
    `sh-comp` 惰性计算和 `sh-def-value` 定义句柄（如 `save-env` / `load-env` /
    `env-use` / `sh-cmd` / 直接顶层 `define-sh` 的返回值），需要查看时显式用
    `env-print` / `print-save-env` / `comp-display`；shell 的 `help` / `type` /
    `jobs` 等帮助/显示输出仍由命令自身正常打印。输出缩进分层、无前置符号，
    类型以 `[builtin]`/`[external]`/`[sh-def]` 等文字后缀保留，颜色仅作
    辅助；默认隐藏与定义同名的规范绑定（`#:all? #t` 可展开），导出变量
    直接附值；`#:color?` 默认 `'auto`（仅终端上色，支持 `#t`/`#f`），
    并支持 `#:sections`（如 `'(vars shell)`）、`#:max-width`、
    `#:max-entries`；`env->lines` 总是纯文本并接受同样的过滤参数。
    `env-add` 覆盖同名项和 `env-sub` 删除不存在的项时向 stderr 输出 warning
  - 环境计算 API：`env` 是可操作快照对象（config-env + snapshot/digest）。
    `(current-env)` / `(env-empty)` / `(env-default)` /
    `(env-add env1 env2 ...)`（两个及以上 env，右优先 overlay） /
    `(load-env PATH)` / `(save-env ENV PATH)` / `(print-save-env PATH)` /
    `(env-use env)`；
    `(env-ref 类别 env [key])` 查分类数据；
    `(env-ref-vars env)` / `(env-ref-repl-func env)` /
    `(env-ref-shell-func env)` / `(env-ref-shell env)` 返回子 env 快照；
    单条修改用独立的 `env-set-var` / `env-unset-var` / `env-set-exported` /
    `env-define-sh` / `env-set-def` / `env-bind-shell-command` /
    `env-set-option` / `env-unset-option` / `env-set-meta` 等
  - `(bind-shell-command "x" def-value)`（第二个参数直接是 `define-sh` 返回值）
    / `(unbind-shell-command "x")`
  - 普通 Racket `define` / `require` 只改 racket-context，不脏 config/runtime；
    顶层 `require` 会把模块依赖（含 `only-in` / `prefix-in` 等包装）记录到
    `racket-context.requires` 并推进编译 generation
  - `(sh-run comp)` 通过 session-local hook 走 `run-source` 并回写 config/runtime
- `command-spec` `alias` 支持（动态解析目标定义；missing 报 127）
- `command-spec` `composition` 支持：payload 是可在 racket-context 中求值的
  可序列化 shell computation 描述（也接受 shell 源码字符串简写），懒编译并
  缓存；不接受 argv（传参报错 status 2）；可快照往返；本地 docs 可展示描述
- 完整 shell 语法层：上述 lexer/parser/expand/redirection/pipeline/control flow/
  function/source/eval/command-substitution/glob 已接通 `run-source`
- POSIX 内建/运行期语义补充：
  - POSIX special builtin 元数据（`posix/builtin-meta.rkt` + command-spec meta，
    覆盖 `:` `.` `break` `continue` `eval` `exec` `exit` `export` `readonly`
    `return` `set` `shift` `times` `trap` `unset` 等）；special builtin 前缀赋值
    （除 `exec` 外不导出）在命令后保留。special builtin 失败在非交互会话中按
    POSIX 中止并退出（对应状态）；交互会话（`runtime-env` `interactive?`）
    返回状态并继续执行。
  - `readonly` 变量属性存于 config-env metadata（可快照）；赋值/`unset`/`export`
    受只读保护，`read`/`getopts` 等也遵守。
  - `read [-r]` 带 IO 层共享行缓冲与 IFS 切分（支持反斜杠续行、`IFS=: read`）；
    `getopts` 支持 option cluster、OPTARG/OPTIND/静默模式与前导 `:` 错误处理；
    `command` 支持 `-p`/`-v`/`-V` 与绕过 shell function；`type` 报告关键字/alias/
    builtin/function/外部文件路径（不存在返回非 0）；
    `umask` 支持八进制/符号模式并作用到重定向文件权限与外部子进程继承；
    `printf` 支持常用格式/宽度/精度/整数/浮点/`%b`/`\c`/八进制与 hex 转义；
    `times`、`hash [-r]`、`alias`/`unalias`（含简单 first-word alias 展开与递归
    防环）、`trap`（trap 表、`-l`/`-p`、脚本自然结束/errexit/显式 `exit` 时
    执行 EXIT trap）。POSIX pattern matcher 支持 `[:alpha:]` 等字符类、范围、
    `!`/`^` 取反、首字符 `]`、字面 `-`/`\` 与未闭合 `[` 的字面处理。
- POSIX/bash 常用语法补充：`$(...)`、`$'...'`、`${var:-word}` / `${#var}` /
  `${var#pat}` / `${var%pat}` / `${var:off:len}`、IFS 字段切分、`"$@"`/`"$*"`、
  `<<`/`<<-` heredoc、`<<<` here-string、`&>`/`&>>`/`>|`、`[`/`test`、
  `$((...))`/`$[...]`/`((...))`/`for ((...))` 算术命令；`[ ]` 不再被误当 group
- runtime shell 选项受控子集：`set -a`（allexport，赋值自动导出）、`set -n`（noexec，不执行后续命令）、
  `set -e`（errexit，条件/&&/||/!/pipeline 规则内抑制）、
  `set -u`（nounset，未设置参数报错）、`set -f`（noglob）、`set -C`（noclobber，
  `>|` 绕过）、`set -x`/`set -o xtrace`（展开后命令与赋值按 `PS4` 输出到 stderr）、
  `set -o pipefail`（取最右非零 stage 状态）；支持组合短选项、`set +e`、
  `set -o`/`+o` 与 `set -- args`；选项存 runtime-env.shell-state，不进快照。
- 特殊参数：`$0`（runtime-env shell-name，默认 magicsh）、`$$`、`$!`（后台 pid）、
  `$-`（当前短选项字母）；`$?`/`$#`/`$@`/`$*`/位置参数已接通；nounset 对未设
  特殊参数（如初始 `$!`）生效，`${var:-default}` 等测试型算子不误报。
- 已实现语法子集与非目标：当前单一语言是“已实现的 POSIX 子集 + 少量已实现
  扩展”，不提供运行期 profile/dialect 切换；完整清单见 [`ARCHITECTURE.md`](ARCHITECTURE.md) §11。
  **明确放弃**（不再列入路线图）：
  - 数组/关联数组、`declare -a/-A`、`mapfile`/`readarray`、nameref、`${!var}`、
    `${var@Q}`：扁平 string 变量表 + 可序列化快照不支持变量属性/下标/多字段切分；
  - `[[ ... ]]`、`=~`、`select`、`time`、`case ;;&`/`;&`、`shopt`、完整 `set -o`、
    `${var/pat/repl}`、brace expansion：非 POSIX 或需独立语法/求值器，低价值；
  - 进程替换 `<(...)`/`>(...)`、`coproc`、zsh 扩展：需异步双向管道生命周期，与同步
    纯 `sh-comp` 模型冲突；
  - 复合后台命令列表（`cmd1 && cmd2 &` / `a; b &`）：后台 job 仅支持单条 pipeline，
    任意 `sh-comp` 异步化需要 fork 整套 shell 求值循环，当前模型不支持；
  - 完整词法 alias 展开：保持「简单 simple-command 首词 alias」；
  - `local`/函数作用域：POSIX 不要求，需调用帧与作用域栈；
  - 信号 trap 的实际 signalfd 派发：保留 trap 表/`-l`/`-p` 与 EXIT trap（显式
    `exit`、脚本自然结束、errexit 时执行），不做 INT/TERM 等信号派发；
  - `times` 子进程 CPU 精确统计保留占位 0；`ulimit` 等宿主资源接口不做。
- 当前语法实现补充：算术展开 `$((...))` 已支持变量读写回写（`$((n=4))`）；
  alias 支持解析为单个普通 simple command 的首词展开（递归防环）。
- 未知命令名会按 POSIX shell 语义走 PATH 外部程序解析；显式 unbind tombstone
  和指向缺失定义的绑定仍然报 127，不会静默 fallback 到外部程序
- 函数式 UI 核心（详见 [`ARCHITECTURE.md`](ARCHITECTURE.md) §8）：
  - `ui/core/state.rkt`：不可变 `ui-state`（input-view + notices/running/theme +
    `bottom-stack` 底部窗口堆叠 + 焦点 id + 会话内输入历史）；核心状态/API 应用无关，提供输入区/
    底部 stack：add window/layer、split left/right、weight、layer height、
    update/remove、`ui-state-layout`、focus 相关
  - `ui/core/window.rkt` / `ui/core/stack.rkt`：所有底部窗口统一为
    `view + 无限 edit 世界`（editor-state + top-line/left-column）；layer 上下
    堆叠、同层窗口左右拆分并按 weight/ratio 分配宽度；窗口可选
    `show-cursor?` 控制聚焦时是否显示窗口光标；自动层高取 preferred-height；
    空间不足从底部保留、input 至少 1 行
  - `ui/core/focus.rkt`：input 与底部窗口按堆叠顺序循环焦点；焦点只落可见可聚焦
    窗口，隐藏/移除回退 input
  - `completion/`：函数式补全核心。`core.rkt` 定义 request / candidate /
    result 和 provider 运算（map/filter/merge/fallback/guard/dispatch/run）；
    `context.rkt` 负责 prefix 与 shell 上下文（命令/参数/变量/重定向/赋值）；
    `shell.rkt` 通过组合提供命令名（bindings + alias + keyword + PATH 外部命令）、
    变量（config + inherited env + runtime 派生 + 特殊参数）、文件/目录（cwd、
    `~`、隐藏文件、shell quoting）补全；`repl.rkt` 复用现有 Racket 补全候选。
  - `ui/apps/completion.rkt`：补全应用（菜单/滚动窗口 + 交互动作）；补全状态
    挂在 window.meta['completion]，候选投影到统一 window.editor
    document/selection，窗口不显示光标，核心 state/stack/render 不认识 completion。
    触发策略：shell 输入不自动弹补全，按 Tab 才打开；repl 输入使用 600ms
    debounce 自动补全（输入时先隐藏旧菜单并重置待触发 token，旧 timer 事件
    自动失效；显式刷新/C-o 可立即打开）。候选列表第一项固定为当前前缀本身
    （接受它保持输入不变，避免误把完整命令替换成建议）；接受其他候选时按
    result 的替换范围插入（支持 quoted 文件名/`${...}` 整体替换）。
    repl 模式的候选是 Racket 语法补全：session namespace 绑定（racket/base +
    已 require 模块 + 已 define 名字）、当前输入局部定义/绑定/symbol、当前
    `(require ...)` 导出（支持 only-in / prefix-in / rename-in / prefix-rename-in）、
    关键字与 magicsh repl API；在 `(require ...)` / `#lang` 模块路径位置补全
    已安装模块和当前目录本地模块；按 exact-first + 短名优先排序
  - `ui/apps/docs.rkt`：文档窗口；状态在
    window.meta['docs]，本地 builtin/sh-def/静态 repl 文档以及当前输入/会话
    记录的 Racket 本地定义同步显示；repl 模式的 Racket 库文档会合并当前输入
    `(require ...)` 模块并按 prefix-in/rename-in 反查原始标识符与来源模块；
    外部命令 `man(1)` 与 Racket xref/bluebox/HTML 文档由独立 helper 进程
    异步查询，结果经 docs-ready 事件回到 tui-loop；`C-d` 唤出/关闭文档窗口，
    `C-x d` 查询输入光标处的词/前缀（即使补全展开，前缀不在候选里也照常查询）；
    `C-Up/C-Down` 聚焦文档，`C-left/C-right`（或 `C-p/C-n`）历史、`C-l` 锁定；
    `C-g` 全局关闭 docs（聚焦文档时 `Esc` 也可关闭）；文档窗口不显示光标；
    docs 已打开时补全选中项变化会以 follow 模式联动文档
  - `ui/apps/notices.rkt`：notices/error 窗口；默认隐藏，只有 `ui-notice`
    写入 notice/error 行时才显示；error/warning 类行用 `error` face，其余用
    `notice` face；窗口高度上限 6 行并优先显示最新行；清空 notices 即隐藏；
    聚焦 notices 时 `C-g` / `Esc` 也可关闭（等价于清空并隐藏）
  - shell 输出与 notices 分离：`app/lease-runtime.rkt` 不捕获命令 stderr；
    command not found、builtin 失败、shell 语法错误、repl read/runtime 错误等
    shell 回显全部直达前台终端。只有未捕获的内部/宿主异常（项目问题）转成
    `magicsh: ...` notice；`run-source` / `run-repl` capability 在原有返回值
    后追加 notices 列表，`ui-submit` 用 `ui-notice` 投影到 notices/error 窗口。
    普通非零退出状态不弹窗（仍保存在 `$?`）；job Done/Stopped 等异步通知仍走
    notices 窗口。
  - `docs/`：`target.rkt` 目标解析与来源分发、`model.rkt` 状态/历史、
    `text.rkt` 统一全英文提示文本、`man.rkt` man capture、
    `racket-docs.rkt` + `doc-html.rkt` 库文档、`service.rkt` + `protocol.rkt`
    查询/协议、`async.rkt` mailbox、`helper-main.rkt` 独立 docs helper 进程入口；
    `command-docs.rkt` 仅保留旧 API 兼容 re-export
  - `project-docs/`：**项目文档**（定义逻辑与查找来源和 Racket 语法/文档查找分开）：
    `catalog.rkt` 集中定义全部内置 shell builtin、repl/project API（sh-comp/env/
    snapshot/config/repl 定义与绑定等）以及 `magicsh-*` 项目主题页（全英文）；
    `source.rkt` 只解析项目自身的 command-spec（builtin/sh-def/shell-function/
    alias/composition/external 目标）、静态 repl API 与项目主题，不依赖
    `racket/source|analysis|local-docs|pool`。`racket/docs-source.rkt` 负责
    Racket 当前输入/会话本地定义与库文档目标；`docs/target.rkt` 只做光标词提取
    和三类来源分发（项目文档 / Racket 文档 / 外部 man）。
  - `os/linux/child-manager.rkt`：统一 child registry + 显式 per-pid waitpid
    + 超时兜底；status 只由唯一等待者消费；shell 作业、helper 进程、capture
    子进程（含 helper 内的 man capture）统一登记回收
  - `os/linux/helper-process.rkt`：独立 OS 进程 helper（pipe sexpr 协议、
    独立 pgroup、stdio 不接 tty、不参与 shell job table）
  - `app/docs-runtime.rkt`：懒启动 docs helper 进程 + supervisor、结果
    mailbox 与 ready evt；`ui-capabilities` 注入 docs-submit/drain/ready/stop
  - `ui/core/context.rkt`：`ui-capabilities` 注入函数 bundle + `ui-context`
    （session/profile/capabilities）
  - `ui/core/controller.rkt`：领域 API `ui-handle-key` / `ui-handle-paste` /
    `ui-submit` / `ui-resize` / `ui-notice` / `ui-focus-window` /
    `ui-focus-cycle` / `ui-close-window` / ...；核心对普通底部窗口只提供
    view 滚动，编辑/业务键由应用处理；补全窗口保留应用键；`C-o` 聚焦补全，
    `C-Up` / `C-Down` 按输入区 + 底部窗口堆叠顺序循环切换焦点；`C-w d` 是
    通用关窗口快捷键（关闭聚焦窗口，否则关闭最上层可见窗口；docs/补全/
    notices 走各自关闭逻辑，其它窗口直接从 stack 移除）；`ui/core/history.rkt`
    提供仅会话内、不持久化的输入历史：提交的命令按 shell/repl 模式分道记录，
    输入区首行按 `Up` 回溯上一条、末行按 `Down` 前进并恢复草稿，手动编辑或
    取消结束浏览；`ui/core/prompt-sync.rkt` 承载 prompt/theme 同步
  - `ui/render/default-view.rkt`：纯渲染 `ui-render state ctx -> screen`，输入区与
    底部 stack 平铺（细实线边框）；通用渲染读取 window.editor document 并按
    top-line/left-column 裁剪，支持 meta['line-faces] 与聚焦窗口光标
    （`show-cursor? = #f` 时窗口不显示光标并隐藏终端光标）；打开
    stack 时通过 `scroll-up!` 上推终端内容并稳定 input anchor；notices 通过
    notices 应用投影为普通底部窗口（默认隐藏）；终端 resize 时清空/重绘
    旧屏幕与新屏幕的 UI 行（空行保持不动以保留命令输出/历史），退出时清理
    文档/补全/notices 等临时底部窗口并复位光标
  - `ui/profile/profile-view.rkt`：display-profile 到 keymap/prompt/theme face 解析；
    prompt 由 `prompt-context -> string` generator 生成，优先 profile 覆盖，其次
    session 的 prompt register，否则内置默认；generator 异常回退默认 prompt
  - `display-profile` 可 overlay：theme/prompt/keymap/input-modes/commands
  - `prompt.rkt` + `repl/prompt-api.rkt`：prompt 不是模板/转义语言。
    每个 prompt 是 Racket 函数 `(prompt-context -> prompt-output)`，在显示前由
    `ui/core/prompt-sync.rkt` 构造不可变上下文并求值。`prompt-output` 可以是
    字符串、`prompt-segment`（支持 `#:fg`/`#:bg` 自定义 RGB 颜色及 attrs），或
    它们的列表；`prompt-color`/`prompt-style` 可给整段输出着色，组合子保留
    分段结构。上下文含 mode/cwd/previous-cwd/status/shell-name/user/host/now/
    config-env/runtime-env/session；基本函数 `prompt-cwd`/`prompt-cwd-short`/
    `prompt-status`/`prompt-var` 等 + 组合子 `prompt-text`/`prompt-concat`/
    `prompt-join`/`prompt-if`/`prompt-when`/`prompt-map`/`prompt-wrap`/
    `prompt-format`。可在 `~/.config/magic/boot-r` 用 `set-shell-prompt!` /
    `set-repl-prompt!` / `set-prompt!` 安装；closure 存在 racket-context 运行期
    cache，不进 config-env/快照。`prompt-run/string` 可同步捕获 shell s-exp
    输出（不提交其状态变更）。
  - profile `commands` 支持按 symbol 覆盖按键/UI 命令
  - 不存在通用 event/effect 协议或 effect 解释器
- 纯渲染与显示工具：
  - styled/geometry/viewport/frame/workspace/prompt/op/sink
  - 没有 `:命令` 形式的命令语言；冒号前缀输入按普通 shell 输入处理
- TUI host 集成：
  - `tty/terminal.rkt` + `tty/lease.rkt`：raw/cooked、paste、DSR、foreground lease
  - 正常路径纯事件驱动（signalfd + input/docs wake）；前台/后台等待带 5 分钟
    watchdog 超时并在超时后 `waitpid(WNOHANG)` 重扫；tui-loop 每 5 分钟通过
    job reaper 做一次 job/信号屏蔽字健康检查，作为最后兜底（不做会抢走 owner
    status 的通用 poll-all）
  - 启动 helper 进程后检查 `/proc/self/task/*/status` 的 `SigBlk` 不变量：
    主进程所有线程必须保持 shell 信号/SIGCHLD blocked
  - `app/tui-loop.rkt`：input pump + signalfd；直接调用 ui-* 领域 API；
    SIGCHLD -> job notices；repl 补全 debounce timer；命令后终端 resize 同步；
    screen diff -> sink
  - `app/session-capabilities.rkt`：真实 capability 实现（lease/terminal/snapshot）
  - `app/snapshot-ops.rkt`：会话快照文件 IO，加载只改 config-env
  - `app/startup-config.rkt`：启动脚本加载（`~/.config/magic/boot` +
    `~/.config/magic/boot-r`，支持 boot-r 自动 env 加载；`config` 配置功能占位）
  - `app/repl-runner.rkt` / `app/boot.rkt` / `repl.rkt`：默认 TUI 入口
- 213 个单元测试覆盖 env/语法/进程/作业控制、sh-pipe/composition/require
  记录、函数式补全核心/provider/文件/变量/命令补全、命令参数绑定/选项解析、
  会话内输入历史、启动配置、UI 状态/底部堆叠/焦点/文档窗口/notices 窗口/shell 回显与内部异常
  分流/通用 `C-w d` 关窗/窗口光标/两键前缀与异步结果、渲染/snapshot 与
  headless session 执行

repl 形式边界（必要原生 vs sh-parse 桥接）：

- **必要原生**：`sh-cmd`/`sh-seq`/`sh-and`/`sh-or`/`sh-not`/`sh-subshell`/`sh-group`/`sh-pipe`/`sh-bind`（`sh-comp` 组合原语）、Racket 控制流、`define-sh`/`bind-shell-command`、`env-*`/快照/查询 API、`sh-run`/`sh-parse` 边界。
- **交给 sh-parse**：重定向、heredoc/here-string、后台 `&`、赋值/前缀赋值、算术命令、shell `if/for/while/case/function` 语法、`${...}`/glob/tilde/IFS 等 word 语法、shell builtin 调用。
- **解析边界**：`sh-parse`/`sh-parse-ast` 是纯解析（source -> AST/sh-comp），不读取 `config-env`/`runtime-env`/alias/cwd/options；不要把环境传入解析器（不提供 `sh-parse-env`）。不存在显式 dialect/profile 切换：parser 只接受当前实现的语法子集，未实现语法自然解析失败；命令/变量/alias/展开等全部在执行期由 `sh-ctx` 解析。
- 不新增 `sh-redir`/`sh-if`/`sh-case`/`sh-heredoc` 等重复 DSL；内部 AST / `ast->sexpr` 只做序列化/快照/显示，不作为第二套执行器。

下一阶段：

1. **shell 能力收敛**：不再扩展语法面；数组/`[[ ... ]]`/进程替换/coproc/
   完整 alias 展开/`local`/信号 trap 派发等已列为明确非目标（见上）。
   仅按需补低成本 POSIX 兼容项（如 `read`/`getopts`/`printf` 边角语义、
   `source` 脚本支持）。
3. **repl 求值增强**：当前已实现顶层 `define-sh` / `bind-shell-command` /
   `sh-run`、顶层 `require` 记录到 racket-context requires；后续补 `define-sh`
   嵌套/宏形式、repl 输出显示、动态 def 查找/capture 的更多语法。
4. **UI 后续增强**：补全候选/文档历史/布局的更多交互；
   显示 profile 的独立序列化/快照、更多主题/输入模式自定义。
5. **终端/REPL 集成增强**：真实 TTY 交互场景下的回归测试与终端能力扩展。
6. **可选的更纯 repl 子集**：收敛 `define-sh` 语法、
   绑定跟随/capture 规则、独立赋值是否进快照等。

---

## 5. 待讨论项在骨架中的临时取舍

- `define-sh` 语法：纯配置 API 接受源码 datum（`'(greet who)` + body forms），
  repl 语法糖留到 evaluator 阶段。
- 命令引用：`def-ref` 默认动态跟随重定义；`capture-ref` 稳定捕获。
- canonical IR：`ast/io.rkt` 输出带 `(ir (version 3) (node ...))` 版本包装的
  repl；`sexpr->ast` 兼容旧的无包装 node，所有当前 AST 节点（含结构化
  param / cmdsub / heredoc / arith / direct-command）可 roundtrip。`${...}`
  已升级为 `(param name op operand split?)`；`$(...)`/反引号 normalized 为嵌套
  program IR；heredoc body 为结构化 word parts。
- 单一语法子集：没有 `shell-mode`/profile 切换；当前 parser 只识别已实现语法，
  未实现语法在解析阶段失败。支持范围、扩展项和架构性偏差记录在 [`ARCHITECTURE.md`](ARCHITECTURE.md) §11。
- 展开副作用：`expand-word-token/result` 返回 fields + assignments；
  `expand-word-token/ctx-result` / `expand-redirs/ctx-result` 把
  `${var:=word}` / `${var=word}` / `$((x=...))` 的赋值回写到 `config-env`，
  pipeline / process-pipeline / transform 的展开路径已线程化 `ctx`；
  动态 fd 复制目标 `2>&$fd` 在运行期展开并解析。
- Pipeline 子 shell 隔离：多 stage pipeline 的每个 stage 在独立 ctx 上展开/执行，
  `${var:=}` / `$((x=...))` / 变量赋值不会泄漏到父 shell；单 stage 命令仍回写
  config-env。隔离恢复由 `sh-ctx-restore-isolated` 统一处理，仅保留 status/
  effects 与共享 job-runtime，不泄漏 config 或父 shell-state（options/fd table 等）；pipeline 展开与
  assignment 辅助收敛到 `expand-words/ctx-result` / `expand-assignments/ctx-result`。
- Shell fd table：`env/fd.rkt` + `io.fds` + `runtime-env.shell-state.fd-table`
  支持任意 fd 重定向（`3>file` / `3>&1` / `2>&1` / `-` 关闭）、compound/function
  内嵌套命令继承、外部进程通过 posix_spawn fd actions 传播；`exec` 无命令会
  持久化 redirection（`exec >out` / `exec 3>file` / `exec 2>&1`），后续命令
  与外部子进程都可见。`exec CMD ...` 会把当前 fd table 交给 host 替换 capability。
  外部 spawn 前会把 fd table 中的 OS fd 快照到高位 CLOEXEC 临时 fd，避免 dup2/
  close action 互相覆盖源 fd；父进程 spawn 后关闭临时 fd。
- `exec` 替换：builtin `exec CMD ARG...` 通过 `host-exec-replace` capability
  替换 shell 进程镜像（默认 Linux host 走 `execve`，先按 fd table 重写当前进程
  fds（含 `exec cmd >file` / `3>file`），同步 runtime cwd/env，终端 lease 在
  执行前已恢复 cooked mode）。
- 独立赋值/`unset`：独立赋值写 `config-env-var-table`；`unset` 写 tombstone，
  因此能覆盖继承 env；`FOO=bar cmd` 前缀赋值只作为 stage 临时 overlay，不残留
  到 config-env。
- `PWD` / `OLDPWD`：作为 runtime 派生值写入有效进程 env；`previous-cwd` 只存在
  runtime-env，不进配置快照。
- POSIX special builtin：`command-spec` meta `'special?` 与 `builtin-meta.rkt`
  静态集合双重识别旧快照；stage plan 记录 special? 决定前缀赋值保留方式。
  失败时非交互会话按 POSIX 中止，交互会话返回普通状态继续执行。
- readonly 属性存 config-env metadata（进快照）；alias/trap/umask/hash/
  getopts 等 POSIX 运行时状态集中存于 `runtime-env.shell-state`（不可变结构化
  寄存器，纯函数更新，不进快照）；仅 job-runtime 等宿主可变态留在
  runtime-env.extra。
- runtime shell 选项与特殊参数：options/`$0`/`$!`/umask/fd-table 均存于
  runtime-env.shell-state，不进 config-env/snapshot；`set` 不写 config-env。
- POSIX 兼容代码集中在 `magicsh/posix/`：state/options/alias/traps/getopts/
  umask 负责纯状态转换，pattern 负责 POSIX pattern，builtins/ 与 builtins.rkt
  负责内建注册；exec/builtins.rkt 只做注册，不再感知 magic extra key。
- 显示 profile 与 config-env：二者独立，session 同时持有；各自可独立快照/overlay。
- 模块目录：`magicsh/` 按层分层（`env/`、`exec/`、`posix/`、`repl/`、`ui/` 等），
  测试位于 `tests/`，入口为 `repl.rkt`。

---

## 6. 踩坑记录：docs helper / 统一子进程管理

> 这是一个非常隐蔽的进程/信号状态 bug，也是引入统一 child manager 和独立
> helper 进程的直接原因。

### 现象

正常使用文档窗口后（打开 docs → `C-down` 聚焦文档 → `C-up` 回输入）：

1. 输入区可以正常执行第一条件命令；
2. 之后输入变成“只回显”，按 Enter 不提交；
3. 回显字符甚至直接覆盖到文档窗口区域。

看起来像输入区状态机坏了，实际 `ui-state` 完全正常。

### 根因

- 旧实现用 Racket `place` 跑 docs 后台任务。`place` 不是进程隔离，只是同一
  OS 进程内的独立 Racket instance/线程。
- 旧的 `man.rkt` 在后台任务里使用 Racket `subprocess`。
- Racket CS 的 `subprocess` 会创建一个内部子进程回收线程，该线程**解除了
  SIGCHLD 阻塞**：

```text
主线程          SigBlk: ... SIGCHLD blocked   ← signalfd 依赖
place 线程      SigBlk: ... SIGCHLD blocked
subprocess 线程 SigBlk: ... SIGCHLD unblocked ← 偷走 SIGCHLD
```

之后 shell 启动的前台子进程退出时，SIGCHLD 被送到那个未阻塞的 Racket 线程，
`signalfd` 收不到事件：

1. `wait-pids-foreground!` 永远等不到 SIGCHLD，子进程变成 zombie；
2. `lease-run!` 已经释放终端（cooked + ECHO），但永远走不到 `lease-acquire!`；
3. 主循环卡在 `run-source`，终端留在 cooked/echo；
4. 用户后续输入只是内核回显，所以“只回显 / Enter 不提交”；
5. 回显光标停在终端当前行（可能位于 docs 窗口），所以输入会覆盖文档区域。

### 现在的处理方式

1. **统一 child manager**（`os/linux/child-manager.rkt`）
   - 所有 spawn 的子进程统一登记：shell 前台/后台、helper、capture（包括
     独立 helper 进程内执行的 man capture）；
   - 显式 per-pid `waitpid(pid, WNOHANG|WUNTRACED)`，绝不 `waitpid(-1)`；
   - status 只由唯一等待者消费（前台 wait / job reaper / helper supervisor），
     不提供会抢走 status 的通用 poll-all；
   - 正常路径纯事件驱动：signalfd 收到 CHLD 后一次性回收；
   - 仅保留 5 分钟 watchdog 超时/健康检查作为最后兜底（非周期轮询）；
   - tui-loop 的 5 分钟 watchdog 通过 job reaper 重扫 job，并检查 SigBlk
     不变量给出一次性 warning；
   - exited 记录立即回收，不在长会话里累积。

2. **docs 后台任务改为真正的独立 helper 进程**
   - `docs/helper-main.rkt` 由 `os/linux/helper-process.rkt` 通过 posix_spawn
     启动，独立 pgroup、stdio 全 pipe、不继承 tty 语义、不进入 shell job 表；
   - 主进程完全不加载 xref/bluebox/man 相关执行逻辑；
   - helper 内即使使用 Racket subprocess/线程，也发生在独立 OS 进程里，不会
     影响主 shell 的 signalfd/SIGCHLD；
   - 主进程/helper 协议仍是 plain list/hash/string（`docs/protocol.rkt`）。

3. **主进程内部禁止 Racket `subprocess` 和未知线程**
   - `man.rkt` 在 helper 进程内也通过 child manager 登记 capture 子进程
     （posix_spawn + pipe + 显式 per-pid waitpid），不再绕过统一管理；
   - docs helper 启动后会检查 `/proc/self/task/*/status` 的 `SigBlk`，如果主
     进程出现未屏蔽 shell 信号/SIGCHLD 的线程就拒绝启动 docs helper；
   - `shell-signal-mask-ok?` 也在测试中验证；
   - tui-loop 对未预期异常也会执行 `finish!`（停 docs helper、刷新并 HUP
     jobs），然后交由 boot 恢复终端。

### 必须保持的不变量

- shell 主进程依赖 signalfd 接收 SIGHUP/SIGINT/SIGQUIT/SIGTERM/SIGCHLD；
- 所有主进程 OS 线程必须保持这些信号 blocked；
- 不得在主进程使用 Racket `subprocess` / Racket signal handler / 任何会解除
  SIGCHLD 阻塞的库或线程；
- 可能阻塞或使用第三方进程/线程的异步能力（docs、未来的 indexer 等）一律
  放到独立 helper 进程，由 child manager 统一管理生命周期。

### 关联修复

- 通用底部窗口渲染器 `ui/render/default-view.rkt` 原来按字符下标写 grid，
  中文宽字符会让 run 重叠并冲掉窗口边框；现在按显示列写并标记宽字符 `tail`。
- docs/补全键主切换：`C-d` 唤出 docs、`C-x d` 查询时会关闭瞬时补全，避免补全
  在回到输入区后继续抢 Enter；通过 `C-Up`/`C-Down` 或窗口 API 移动焦点不再关闭
  补全窗口（窗口保持可见，但焦点不在 input/completion 时补全不抢按键）。
- 回归测试：`tests/test-docs.rkt` 覆盖宽字符渲染、焦点切换后提交、
  补全 key owner、session/input 状态保持、man capture、helper process
  roundtrip、docs runtime helper 进程和信号屏蔽字守卫。
