# magicsh 架构设计

> 本文是项目唯一的架构文档，按**当前实际代码**整理，而不是最初讨论稿。
> 功能清单与用法见 [`README.md`](README.md)。
>
> 仓库布局：
> - 根目录：当前实现（179 个 Racket 模块 ≈ 3.2 万行，含 271 个单元测试）。
> - `magicsh/`：按层组织的模块；`tests/`：单元测试；`repl.rkt`：交互 TUI 入口。

---

## 1. 项目是什么

magicsh 是一个**交互式 shell + 可编程 s-expression 环境 + 自绘 TUI**：

- 支持一个明确的 shell 语法子集（已实现的 POSIX 核心 + 已实现扩展；见 §11）；
- 支持在同一会话里用 s-expression 定义命令、绑定命令名、操作环境快照；
- 把「哪些东西属于可快照配置、哪些属于运行时会话、哪些属于 Racket 代码环境」严格分开；
- UI 是一个纯函数式主屏 TUI（输入区 + 可堆叠底部窗口：补全/文档/notices），
  宿主只做屏幕 diff 和终端输出；
- 进程/信号完全绕开 Racket 的 `subprocess`/signal handler，直接走 Linux
  `posix_spawnp` + `signalfd` + 自建 child manager。

一句话模型：

```text
session
  = config-env        （纯数据、可快照/比较/overlay 的 shell 配置）
  + runtime-env       （cwd / 继承 env / $? / args / shell-state / jobs，不快照）
  + racket-context    （Racket namespace / requires / 编译缓存，不参与快照）
  + host + io         （进程/终端/端口能力边界）

UI
  = ui-state          （不可变 UI 状态）
  + ui-context        （session + display-profile + ui-capabilities）
  + ui-render         （纯函数：state, context -> screen）
  + output host/sink  （screen diff -> op IR -> ANSI bytes）
```

---

## 关键架构总览（必读）

magicsh 的实现重点收敛在三条边界上，后续所有模块都围绕它们组织：

1. **信号 / 进程边界（§6）**
   - 主进程只通过 Linux `signalfd` 接收 SIGHUP/SIGINT/SIGQUIT/SIGTERM/SIGCHLD；
     所有主进程线程保持这些信号 blocked。
   - 禁止使用 Racket `subprocess` / signal handler；所有子进程经
     `os/linux/child-manager.rkt` 统一登记，显式 per-pid `waitpid`，
     status 只由唯一 owner 消费。
   - 前台命令通过 `tty/lease.rkt` 的 lease 做 cooked/raw 交接；可能阻塞或
     使用第三方进程/线程的能力（如 docs）放到独立 helper OS 进程。
2. **UI 边界（§8）**
   - 状态是不可变数据（`ui-state` / `input-view` / `editor-state`）；
   - 领域操作是显式函数 API（`ui-handle-key` / `ui-submit` / ...）；
   - 宿主能力通过 `ui-capabilities` 函数 bundle 注入，没有通用 event/effect
     协议或解释器；
   - `ui-render` 是纯函数 `(state, context) -> screen`；TUI 渲染路径的 ANSI
     字节只在 `output/sink.rkt` 产生（`env-print` 等独立诊断文本输出不经过
     TUI 渲染管线）。
3. **repl / shell 分离设计（§4、§5）**
   - shell 表面语法 → AST → `sh-comp` 执行；repl 负责 `define-sh` /
     `bind-shell-command` / `require` / Racket eval / 环境快照 API；
   - `define-sh` 写 `command-defs` 并返回 `sh-def-value` 句柄；
     `bind-shell-command` 只接收该句柄写 `shell-bindings`；
   - `config-env`（可快照配置）、`runtime-env`（会话运行态）、
     `racket-context`（Racket namespace/缓存）、`host+io`（宿主边界）严格分离；
   - 命令参数由 `env/arg-spec.rkt` 做声明式绑定（选项/位置参数 + 类型转换），
     编译结果缓存进 `racket-context`，不进快照。

---

## 2. 核心设计原则（不变量）

1. **只有配置操作才产生新 `config-env`**
   - `ls`、`echo`、`pwd`、外部程序、管道：`config-env` 原值返回（测试断言 `eq?`、digest 不变）。
   - `cd`：只改 `runtime-env`（cwd/previous-cwd）。
   - `export` / `unset` / 独立赋值 / `readonly`：只改 `config-env` 的 var/export/meta。
   - `define-sh` / `bind-shell-command`：只改 `config-env`。
   - `run-source` 从不修改 Racket 进程的 `current-directory` / 进程环境；
     需要时只在 host 适配层临时 `parameterize`。
2. **命令定义与 shell 名字绑定是两步**
   - `config-env-define-sh` 只写 `command-defs`（repl 侧 symbol -> `command-spec`）。
   - `config-env-bind-shell-command` 只写 `shell-bindings`（shell 侧 string -> `command-ref`）。
   - 绑定默认存 `def-ref`（跟随重定义），`capture-ref` 捕获旧 spec。
   - 指向已删除定义的绑定、显式 unbound tombstone 都报 127，不静默回退到外部程序。
3. **`config-env` 中没有可执行闭包**
   - `command-spec` 只存 `kind / payload / env-effect / meta`，payload 是可序列化源码/AST/描述。
   - 编译后的 handler 缓存在 `racket-context` 的 session 侧缓存里，不进快照。
4. **tombstone 语义**
   - `config-env` 的 defs / bindings / vars / exports / meta 都能存 tombstone，
     表达「相对下层显式删除」，overlay 时右值优先且不修改旧值。
5. **Racket 侧独立**
   - `require`、普通 Racket `define`、闭包、namespace 属于 `racket-context`。
   - 快照只保存 shell 级声明与 `sh-def` 源码，不保存 namespace/依赖/闭包。
6. **运行时寄存器集中且不可快照**
   - shell options / alias / trap / hash / getopts / umask / `$0` / `$!` / fd-table
     全部在 `runtime-env.shell-state`（不可变结构化寄存器）。
   - 宿主/会话标志（如 `job-runtime`、`interactive?`）在 `runtime-env.extra`。
   - special builtin 失败：非交互会话按 POSIX 中止；交互会话返回普通状态继续。
7. **进程/信号不变量**
   - 主进程依赖 signalfd 收 SIGHUP/SIGINT/SIGQUIT/SIGTERM/SIGCHLD；
     所有主进程线程必须保持这些信号 blocked。
   - 主进程禁止使用 Racket `subprocess` / signal handler / 任何可能解除 SIGCHLD 阻塞的线程。
   - 所有子进程经 `os/linux/child-manager.rkt` 统一登记，explicit per-pid `waitpid`；
     status 只由唯一 owner 消费（前台 wait / job reaper / helper supervisor）。
   - 可能阻塞或使用第三方进程/线程的能力（docs 等）放独立 helper OS 进程。
8. **UI 无通用 event/effect 协议**
   - 状态是不可变数据，操作是领域函数 API，宿主能力是注入的函数 bundle。
   - `ui-render` 是纯函数；TUI 渲染路径的 ANSI 字节只在 `output/sink.rkt` 产生。

---

## 3. 总体分层与依赖方向

```text
┌──────────────────────────────────────────────────────────────────────┐
│ app/  组合根（唯一认识所有层的地方）                                  │
│   boot → repl-runner → tui-loop                                       │
│   session-capabilities / lease-runtime / docs-runtime / snapshot-ops  │
└───────────────┬───────────────────────────────┬──────────────────────┘
                │                               │
┌───────────────▼───────────────┐   ┌───────────▼──────────────────────┐
│ ui/ 纯状态/领域 API/纯渲染     │   │ session.rkt                      │
│   core/ render/ profile/ apps │   │   session = cfg + rt + rctx+host+io│
└───────────────┬───────────────┘   └───────────┬──────────────────────┘
                │                               │
                │        ┌──────────────────────▼──────────────────────┐
                │        │ exec/  执行边界                              │
                │        │   runner/context/transform/compile/expand/   │
                │        │   pipeline/process-pipeline/builtins/forms   │
                │        └───┬───────────────┬───────────────┬──────────┘
                │            │               │               │
┌───────────────▼──────┐ ┌───▼──────────┐ ┌──▼──────────┐ ┌──▼──────────┐
│ ui/render + output/  │ │ env/ 纯配置  │ │ repl/       │ │ jobs/ + os/ │
│  screen/op/ANSI sink │ │ config/      │ │ evaluator   │ │ 作业/进程/  │
│                      │ │ command-spec │ │ (define-sh, │ │ 信号/FFI    │
│                      │ │ runtime/     │ │  bind,      │ └─────────────┘
│                      │ │ snapshot/    │ │  Racket eval)│
│                      │ │ diff/        │ └──────┬──────┘
│                      │ │ effective    │        │
└──────────────────────┘ └───┬──────────┘        │
                             │                   │
          ┌──────────────────▼───────────────────▼─────────────────────┐
          │ 基础纯数据层                                                │
          │  ast/ (AST + sexpr codec)  syntax/ (lexer/parser/expand)    │
          │  completion/ (functional providers/context)  racket/ (...)  │
          │  posix/ (POSIX state/options/builtins/pattern/...)          │
          │  editor/ (文档模型/编辑/键图/高亮扫描)                       │
          │  racket/ (Racket 源码分析/补全/文档/模块索引)                │
          └─────────────────────────────────────────────────────────────┘
```

依赖方向（无模块级循环）：

- `ast/` 最底层，被 `env/snapshot`、`syntax/*`、`posix/*`、`exec/*`、`ui/controller` 依赖。
- `env/ + syntax/ + posix/{pattern,state,options,alias}` → `exec/`。
- `exec/` → `jobs/` → `os/`（`process-ops` / `signals` / Linux FFI）。
- `repl/evaluator` → `exec/`（反向不成立）。
- `ui/` → `session`/`context`（`session` 不依赖 `ui`）。
- `output/` → `ui/render`（只消费 `screen`/`op`/`styled` 纯数据）。
- `app/` 是唯一组合根；`session` 中不包含 `display-profile`（它在 `ui-context`）。

### 3.1 关键组件与函数式边界

项目按「纯函数核心 / 显式状态线程化 / 受控副作用边界」三层组织：

| 类别 | 关键组件 | 数据/API 约定 |
|---|---|---|
| 纯数据与变换 | `env/{config,runtime,command-spec,effective,diff}`、`env/snapshot` | 不可变 struct + `*-with-*` 返回新值；tombstone/overlay 表达删除；无闭包、无宿主句柄 |
| 纯语法/分析 | `ast/*`、`syntax/*`、`posix/{pattern,options,state,alias,traps,getopts,umask}`、`racket/{source,analysis,pool,lex,local-docs}`、`docs/target` | 输入 → 输出纯函数；内部循环用局部累加器，不修改全局/入参 |
| 纯计算与编译 | `exec/{computation,forms,expand,transform,parse,lookup}`、`exec/compile` | `sh-comp : sh-ctx -> (values sh-ctx' status)`；`command-spec` 编译结果只进 session 缓存 |
| 纯 UI | `ui/core/{state,window,stack,focus,workspace,input-view,input-mode,prompt-sync}`、`ui/render/*`、`ui/profile/*`、`editor/{model,motion,edit,keymap,pair}` | 状态不可变；`ui-*` 领域 API 返回 `(values state' context' exit-code)`；`ui-render` 纯函数 `state+context -> screen`；ANSI 只在 `output/sink` 产生 |
| 显式线程化状态 | `sh-ctx` / `session` / `ui-context` / `jobs/notices` tracker / `app/tui-loop` 循环 | 状态作为参数/返回值显式传递；避免隐藏全局状态或单例 |
| 受控副作用边界 | `exec/io`、`exec/{host,linux-backend,process-pipeline,stage}`、`jobs/table`（共享 `job-runtime`）、`os/linux/{child-manager,signal,process,fd,termios}`、`tty/{terminal,lease}`、`racket/context`（namespace/编译缓存）、`docs/{async,service,helper-main}`、`app/{docs-runtime,input-pump,session-capabilities}` | 只在边界内使用可变表/box/信号量/FFI；可变资源必须显式持有并集中生命周期，不污染纯核心 |

函数式约定：

1. **默认不可变**：struct 默认 `#:transparent` 且不标 `#:mutable`；状态变更返回新值。
2. **命名区分纯度**：纯转换用 `foo-with-bar` / `foo-set-bar`（返回新值）；有副作用才用 `!`（`hash-set!`、`*-add-require!`、`*-post!`）。
3. **显式线程化**：执行上下文 `sh-ctx`、UI 上下文 `ui-context`、TUI 循环（ui-state/ctx/tracker/rows/cols/last-screen）都作为显式参数传递；回归测试可完全 headless 注入 fake。
4. **能力注入**：宿主能力用数据 bundle 传入（`ui-capabilities`、`io`、`host`、`process-ops`、`ui-context`），不在核心模块读取 ambient 全局状态。
5. **动态参数只用于会话局部钩子**：`current-session-hook` / `current-env-hook` / `current-input-mode` / `current-op-newline` 等由 `parameterize` 限定作用域，不承担跨会话持久状态。
6. **共享缓存放边界**：Racket namespace/编译缓存、job-runtime、child registry、docs mailbox/helper 进程属于宿主资源，必须显式创建、传递并在退出时清理。
7. **追踪器/模型纯化**：如 `jobs/notices` 的 tracker 已是不可变值（`sync` 返回新 tracker，`poll` 返回 `(values tracker' notices)`）；`tui-loop` 不再用 `active-session`/`mask-warned?` box，异常由每轮迭代的当前 `ctx` 处理；`repl/evaluator` 用单个不可变 `eval-state`（config/runtime/effects）作为唯一会话单元；`lease-runtime` 直接以多值返回异常信息，不使用 exception box；`boot` 用 `dynamic-wind` 保证终端恢复；`docs/target` 与 `racket/{source,analysis,pool}` 的内部去重/扫描改为纯 fold。

---

## 4. 核心数据模型

### 4.1 `config-env`（`env/config.rkt`）

```racket
(struct config-env
  (command-defs    ; symbol -> command-spec | tombstone   ; repl 侧定义
   shell-bindings  ; string -> command-ref | tombstone    ; shell 侧名字绑定
   var-table       ; string -> config-value | tombstone
   export-table    ; string -> #t | tombstone
   metadata)       ; hash: provenance / readonly-vars 等
  #:transparent)
```

- 所有操作纯函数：`config-env-set-var` / `unset` / `set-exported` / `define-sh` /
  `bind-shell-command` / `unbind` / `set-readonly-var` / `overlay`。
- 默认配置不是全局特权表：`empty-config-env` + 内建/外部 `command-spec` = `default-config-env`
  （`env/default.rkt`），用户/项目 config 可 overlay 或 tombstone 任意项。
- 序列化/digest/快照在 `env/snapshot.rkt`（sexpr codec + sha1 digest + `config-snapshot` 信封）；
  纯 diff 代数在 `env/diff.rkt`（defs/bindings/vars/exports/meta 分别报告）。

### 4.2 `runtime-env`（`env/runtime.rkt` + `env/shell-state.rkt` + `env/fd.rkt`）

```racket
(struct runtime-env
  (cwd            ; 当前 shell 工作目录（只有 cd 改）
   inherited-env  ; 启动/宿主同步时继承的进程环境
   status         ; $?
   args           ; 位置参数
   previous-cwd   ; OLDPWD，cd - 用
   shell-state    ; 不可变 shell 运行态寄存器（见下）
   extra)         ; 宿主/作业运行态（如 job-runtime、interactive?）
  #:transparent)

(struct shell-state
  (options aliases traps hash-table getopts umask shell-name last-bg-pid fd-table))
```

- `previous-cwd`、`exit` 寄存器、fd 表都在 runtime，**从不进快照**。
- `effective-process-env config-env runtime-env`（`env/effective.rkt`）：
  `inherited-env` → 叠加 config 的 vars/exports（含 tombstone 删除）→
  runtime 派生的 `PWD` / `OLDPWD`。这是纯函数，不读写 Racket 进程全局。
- `env/process-env.rkt` 只负责启动/宿主边界处与真实进程环境互转。

### 4.3 `racket-context`（`racket/context.rkt`）

```racket
(struct racket-context
  (namespace      ; 持久 Racket namespace
   requires       ; 记录过的 require 依赖（含 only-in/prefix-in 等包装）
   ...            ; generation、编译缓存、补全/文档缓存等 session 侧数据
  ))
```

- 普通 Racket `define` / `require` 只改这里。
- `sh-def` / `composition` / `shell-function` 的编译结果缓存也挂在这里（按 spec +
  generation 派生），不写回 `config-env`。

### 4.4 `command-spec` 与 `command-ref`（`env/command-spec.rkt`）

```racket
(struct command-spec (name kind payload env-effect meta) #:transparent)
;; kind: builtin | external | sh-def | shell-function | alias | composition
;; payload:
;;   builtin        -> builtin-id symbol
;;   external       -> program string
;;   sh-def         -> sh-def-source(name, params, body)   ; repl 源码
;;   shell-function -> shell-function-source(parsed AST)   ; 可序列化 AST
;;   alias          -> target symbol/command-ref
;;   composition    -> 可序列化 computation 描述或 shell 源码字符串
;; env-effect: none | runtime | config-var | config-def | config-binding | both
;; meta: provenance / doc / POSIX special? 等
;;       用户文档是 meta['doc] 里的字符串（换行渲染为多行），随 config-env 快照/overlay 变化；
;;       set-command-doc! / remove-command-doc! 写当前会话，env-set-command-doc / env-remove-command-doc 在指定 env 闭包上纯更新

(struct command-ref (kind target) #:transparent)
;; kind 'def  : target 是 command-defs 的 symbol（跟随重定义）
;; kind 'spec : target 是捕获的 command-spec（稳定旧版本）
```

### 4.5 `session`（`session.rkt`）与 `sh-ctx`（`exec/context.rkt`）

```racket
(struct session (config-env runtime-env racket-context host io))

(struct sh-ctx
  (config         ; config-env
   runtime        ; runtime-env
   racket-context ; racket-context
   io             ; 读/写/错误输出能力对象
   host           ; spawn-external + 可选 process-ops 后端
   invoker        ; (ctx argv -> ctx' status) 动态命令分发钩子
   source-runner  ; (ctx source -> ctx' status) shell source/eval 钩子
   effects)       ; 累积 effect 描述符
  )
```

- 执行层只认识 `sh-ctx`；`session` 是面向外部的薄包装。
- 隔离（管道 stage/subshell）由 `sh-ctx-restore-isolated` 统一恢复：
  只保留 status/effects 与共享 job-runtime，不回写 config/cwd/args/shell-state/fd 表。

---

## 5. 执行引擎

### 5.1 Shell 输入路径

```text
source string
  │  syntax/lexer.rkt     词法：words / quoting / vars / operators / redirs
  ▼
tokens
  │  syntax/parser.rkt    函数式递归下降 → AST（ast/model.rkt）
  ▼
AST (program / pipeline / command / redirect / control-flow / function)
  │  syntax/word-expand.rkt + syntax/arithmetic.rkt
  │  exec/transform.rkt   AST → 一等计算值 sh-comp
  ▼
sh-comp : sh-ctx -> (values sh-ctx' status)
  │  exec/computation.rkt 组合子：sh-seq/sh-and/sh-or/sh-not/sh-bind/
  │                       sh-subshell/sh-group/sh-pipe
  │  exec/pipeline.rkt   单 stage 顺序执行；多 stage 每 stage 独立隔离 ctx，
  │                      有 process-ops 走 exec/process-pipeline.rkt 真实并发
  │                      否则回退为内存字节物化管道
  ▼
exec/runner.rkt: run-source/run-command
  -> (values config-env' runtime-env' status effects)
```

要点：

- **解析是无状态的**：parser 每步接收不可变 token 列表并返回 `(values result rest)`。
- **展开带 ctx**：`exec/expand.rkt` 负责运行期 word/redir 展开（cmdsub/glob/tilde/
  参数算子/IFS 切分），`${var:=}`/`$((x=...))` 的赋值会回写 config-env；
  多 stage pipeline 中不回写父 shell。
- **单阶段命令可回写环境**：builtin 通过 `(values ctx' status)` 线程化 config/runtime；
  观察类命令原值返回 config。
- **builtin 协议**：`exec/builtins.rkt` 注册 `(handler argv ctx) -> (values ctx' status)`；
  POSIX 工具内建拆在 `posix/builtins/*` 并在 `posix/builtins.rkt` 注册入口。
  `exec/builtin-test.rkt` 独立实现 `test`/`[`；`exec/builtin-jobs.rkt` 桥接作业操作。
- **外部命令解析**（`exec/lookup.rkt` + `exec/resolve.rkt`）：
  shell 名字先查 `shell-bindings`；未知名字才走 PATH 外部程序解析；
  tombstone/缺失定义报 127，绝不静默 fallback。
- **`source`/`eval`/命令替换**通过 `sh-ctx` 的 `source-runner` 回到 `run-source` 边界。

### 5.2 S-expression 输入路径

```text
source string
  │  repl/evaluator.rkt: repl-source->forms
  ▼
forms
  ├─ (define-sh (name params) body ...)  / (define-sh name body ...)
  ├─ (define-sh-lambda (name params) body ...) ; pure Racket result lifting
  │    → 写 command-defs（仅配置，不出现在 shell-bindings），
  │      返回可调用的 sh-def-value 句柄并绑定 repl 名字（宏+api.rkt）
  ├─ (bind-shell-command "x" target) / (unbind-shell-command "x")
  │    → target 可为 sh-def-value / 定义 symbol / command-ref / command-spec；写 shell-bindings
  ├─ compiled sh-def argv binding（env/arg-spec.rkt）
  │    → 类型化参数声明：选项/位置参数 + 类型转换 + 成对解析（- 前缀可选）
  ├─ (require ...) → 记录依赖到 racket-context.requires + Racket eval
  └─ 其它 form → 在 racket-context.namespace 里 Racket eval
        其中 (sh-run comp/string) 通过 exec/session-hook.rkt 的
        session-local parameter hook 走显式 run-source 边界，
        并把更新后的 config/runtime 回写进求值循环
  ▼
eval-repl-source -> (values config-env' runtime-env' status values effects)
```

repl 侧可用 API（由 `exec/user-api.rkt` 聚合导出；`exec/api.rkt` 保留为内部/宿主聚合）：

- 计算构造器：`sh-cmd` / `sh-seq` / `sh-and` / `sh-or` / `sh-not` / `sh-subshell` /
  `sh-group` / `sh-pipe`；
- 解析桥：`(sh-parse "...")` 把 shell 源码解析成 lazy `sh-comp`（支持 `~a` 参数替换）；
- 参数引用：`(sh-quote STRING)` 把任意字符串转成单个安全 shell word（`||`/空格/引号/`$` 等保持字面量），与 `sh-parse` 配合；
- 执行捕获：`sh-run` / `sh-run/string` / `sh-run/capture(status stdout stderr)`；
- 快照/差异与运行态只读数据：`config-env-snapshot` / `config-env-from-snapshot` / `config-env-diff` / `config-env-digest` / `config-env=?`、`runtime-env` 纯类型/选择器、`sh-def-value?` 均随 `exec/user-api.rkt` + `repl/api.rkt` 暴露给 repl 表达式；
- 环境对象：`(current-env)` / `env-empty` / `env-default` / `env-add` (右优先 overlay) /
  `load-env` / `save-env` / `env-use` / `env-ref*` / `env-set-*`；
- 检查打印：`env-print` / `print-env` / `print-save-env` / `env->lines`
  （`exec/inspect.rkt`）；`print-save-env` 从保存文件加载并按规范格式打印、返回
  void；REPL 顶层输出过滤内部运行时对象（`env` / `config-env` /
  `config-snapshot`、`sh-comp`、`sh-def-value`），避免 save-env/load-env/
  sh-cmd/define-sh 等 API 的返回值泄露到终端；`env-print`/`help`/`type`/`jobs`
  等显式帮助/显示输出保持正常。

### 5.3 repl 形式边界：必要原生形式 vs sh-parse 桥接

repl 侧不再追求“所有 POSIX 语法都有原生 repl 构造器”，而是分成三类：

**A. 必要的原生 repl 形式（保留）**

| 类别 | API | 为什么必须有 |
|---|---|---|
| 计算/组合原语 | `sh-cmd` / `sh-cmd*` / `sh-seq` / `sh-and` / `sh-or` / `sh-not` / `sh-subshell` / `sh-group` / `sh-pipe` / `sh-bind` | 它们是统一运行时形式 `sh-comp` 的构造器；需要一等值、Racket 互操作、status/ctx 线程化和可组合的 `composition` payload |
| Racket 控制流与值层 | `if` / `cond` / `case` / `let` / `lambda` / `apply` / `match` / 普通 Racket 函数 | repl 的核心价值；shell 控制流语义通过 `sh-bind`/`sh-run` 组合，不再造 `sh-if`/`sh-for` |
| 环境/配置/命令模型 | `define-sh` / `bind-shell-command` / `unbind-shell-command`、`env-*`（`current-env` / `env-empty` / `env-add` / `env-sub` / `env-ref*` / `env-set-*`）、`load-env` / `save-env` / `env-use`、`config-env-*`、`command-spec` 构造器、`env-print`/`print-env` | 快照/overlay/diff/查询/序列化；定义与 shell 绑定分离；没有 shell 语法等价物，且必须保持纯配置语义 |
| 执行/语法边界 | `sh-run` / `sh-run/string`、`sh-parse` / `sh-parse-ast` | 显式执行边界；把完整 shell surface syntax 桥接成 `sh-comp`/AST |
| Racket 侧环境 | `require` / 普通 `define` / namespace API | 属于 `racket-context`，不参与 shell 快照；shell 命令可运行时引用 |

**B. 交给 shell surface / `sh-parse`，不新增 repl 构造器**

- 重定向：`>` `>>` `<` `<>` `>&` `<&` `&>` `&>>` `>|`、任意 fd 重定向、动态 fd 目标；
- heredoc / here-string：`<<` `<<-` `<<<`；
- 后台 `&`（复合命令/函数/AND-OR 列表由独立 shell worker 进程执行）；
- 赋值（独立赋值、`FOO=bar cmd` 前缀赋值）、算术命令 `((...))` / `for ((...))`；
- shell 控制流语法：`if/elif/else/fi`、`for`、`while/until`、`case/esac`、shell 函数定义语法；
- shell word 语法：`${...}` 参数展开、`$()`/反引号、glob、tilde、IFS 字段切分、quote removal；
- shell builtin 调用（`export`/`unset`/`set`/`trap`/`alias`/`read`/`printf`/`cd`…）：用 `sh-cmd` 或 `sh-parse`；配置状态修改优先用 `env-*`/builtin 语义；
- 非目标扩展：`[[...]]`、数组、brace expansion、进程替换、coproc、zsh 扩展。

这些能力需要时写 `(sh-parse "...")`，或使用内部 AST / canonical sexpr IR（`sh-parse-ast` + `ast->sexpr`）供序列化、快照和显示使用；不把它们提升为公开的 `sh-redir`/`sh-if`/`sh-case`/`sh-heredoc` 等 DSL，避免维护第二套解释器和语义漂移。

**解析边界与语法子集**

- `sh-parse` / `sh-parse-ast` 是**纯语法边界**：不读取 `config-env` / `runtime-env` / aliases / cwd / shell options，也不做变量或命令解析；它不应该变成 `sh-parse-env`。
- 没有运行期 dialect/profile 切换，也不在 parser 里维护“允许/拒绝列表”：parser 只识别当前已经实现的语法子集，未实现的语法自然解析失败；已支持范围与架构偏差见 §11。
- 命令绑定、函数、alias、变量/IFS/glob/cwd/`set -u`/`set -f` 等都属于**执行期**语义，由 `sh-ctx` 的 invoker/source-runner/expand 在执行 `sh-comp` 时读取当前环境；解析期冻结它们会破坏动态重定义、快照可移植性和 compilation cache（cache key 不应包含 env）。
- 若需要“带环境的解析/校验/展开”，应作为独立的诊断或展开 API（基于 `sh-ctx`），不要混进 parser；`sh-parse` 只负责 source -> AST -> `sh-comp`。

**C. 判断规则**

只有在满足以下之一时才新增原生 repl 形式：

1. 没有 shell surface 等价语法（环境快照/overlay/diff、`define-sh`/绑定分离、查询/检查 API）；
2. 必须参与 Racket 的值/控制流/上下文线程化（`sh-bind`、动态参数、可组合计算值）；
3. 必须作为可序列化、无需字符串转义的结构化 payload（`composition`、`command-spec`）；
4. 需要显式区分定义/绑定/配置/执行边界。

否则优先：**shell 语法用 `sh-parse`（参数值先 `sh-quote`），已确定的 argv 用 `sh-cmd`，控制流用 Racket，配置用 `env-*`。**

> 注：`sh-parse` 是语法桥，不是“第二套执行器”；`ast->sexpr` 是序列化 IR，不是用户手写 DSL。

### 5.4 编译与分发


- `exec/runner.rkt: invoke-argv` 查 binding → `command-spec` →
  `exec/compile.rkt: compile-command-spec`（按 `racket-context` 缓存）→ handler。
- `sh-def` body 在 `racket-context` 中求值并注入 `exec/user-api.rkt`；
  `shell-function` body 是已解析 AST；`composition` 是可序列化描述，懒编译缓存。
- `exec/effects` 记录语义事件（`command/invoke`、`command/missing`、`shell/exit` 等），
  供测试、显示与后续工具使用。

---

## 6. 进程 / 信号 / 作业控制

```text
exec/host.rkt
  spawn-external  (简单桥接/fake host)
  process-ops     (可选完整后端，结构在 os/process-ops.rkt)

exec/linux-backend.rkt = 默认 Linux 实现
  ├─ posix_spawnp + file actions + pgroup      (os/linux/process.rkt)
  ├─ signalfd 事件循环                          (os/linux/signal.rkt)
  ├─ fd/pipe/dup/termios FFI                    (os/linux/{fd,termios,ffi}.rkt)
  └─ child-manager 统一登记/等待/回收            (os/linux/child-manager.rkt)

exec/foreground.rkt  前台 pgrp/tty 交接 + 信号转发等待（wait-pids-foreground!）
exec/process-pipeline.rkt  真实 OS pipe/spawn/pgroup/job 执行引擎
exec/stage.rkt             两后端共享的 stage plan/展开/赋值/status/IO 语义
jobs/{table,reap,select,operations,notices}.rkt  作业语义
os/linux/helper-process.rkt 独立 OS 进程 supervisor（pipe sexpr 协议、独立 pgroup）
```

- **job-runtime** 存在 `runtime-env.extra`（宿主可变态），不进快照；
  `jobs/table.rkt` 定义 job 记录，`jobs/reap.rkt` 做 `waitpid(WNOHANG|WUNTRACED)`，
  `jobs/notices.rkt` 跟踪异步 Done/Stopped 通知。
- 前台命令通过 `tty/lease.rkt` 的 lease：flush/恢复 cooked termios → 运行 →
  恢复 raw termios；异常安全。
- `app/tui-loop.rkt` 正常路径纯事件驱动（input pump / signalfd / docs mailbox），
  仅保留 5 分钟 watchdog 健康检查（通过 job reaper per-job 重扫，不做会抢 status 的 poll-all）。
- 启动 helper 后检查 `/proc/self/task/*/status` 的 `SigBlk` 不变量。

---

## 7. 可快照环境与 diff/overlay 流程

```text
default-config-env ──overlay──▶ project config ──overlay──▶ session config
        │                              │                         │
        └───────────── config-env-diff ◀──────────────────────────┘
                              │
              config-env-snapshot = (version + sexpr data + sha1 digest)
                              │
              app/snapshot-ops.rkt 文件 IO
                              │
              加载快照 = 只替换 session.config-env
                        （cwd / 进程 env / Racket context / jobs 全部保持当前值）
```

- diff 分开报告 defs / bindings / vars / exports / meta，不比较 cwd、
  继承 env、`$?`、args、jobs、Racket namespace。
- snapshot 只含可序列化数据：`command-spec` 源码/AST、vars/exports/meta；
  旧版本 IR 兼容由 `ast/io.rkt` 的 `(ir (version N) ...)` 包装处理。
- 语法没有运行期 profile：parser 只接受已实现的语法子集，未实现语法在解析阶段失败；能力清单与已知架构偏差见 §11。

---

## 8. UI 架构（函数式核心 + 注入能力 + 纯渲染）

### 8.1 UI 状态

```text
ui-state
  input : input-view            live 输入区（editor + prompt + mode + workspace + layout）
  running? : boolean
  theme : role -> face
  stack : bottom-stack          所有底部窗口：layer 上下堆叠，同层左右拆分
  key-prefix : #f | 'c-x | 'c-w 两键命令前缀
  history / settings
```

- 应用业务状态（completion/docs/notices）只存在对应窗口的 `window.meta` 中，
  由各 app 模块投影到统一 `window.editor` / `meta['line-faces]`；核心 state
  不保存副本来避免双真相源。

- `bottom-stack = layers (top→bottom) + focus('input | window-id)`。
- 每个 `window` 统一为：`view + 无限 edit 世界`（`editor-state` + `top-line`/`left-column`
  视口偏移 + `visible?`/`focusable?`/`show-cursor?`/边框/`meta`）。
- 布局纯计算：层高取固定值或 `preferred-height`；auto 层可带 `height-ratio`
  （按可用终端行数等比缩放、不超过 `preferred-height`）及 `min-height`/`max-height`
  钳制，内置 completion/docs/notices 使用 40% 比例、最小 3 行；同层按正 weight
  归一化分宽；空间不足时先保留各层显式最小高度，再从底部向上分配，input 至少 1 行；
  底部 stack 高度作为 input 的 bottom-dock 预留。

### 8.2 上下文与能力

```racket
(struct ui-capabilities
  (run-source run-repl print-values! query-cursor commit-line! scroll-up!
   save-snapshot! load-snapshot! docs-submit docs-drain docs-ready docs-stop))

(struct ui-context (session profile capabilities))
```

- 领域 API 全部形如 `(state, context, ...) -> (values state' context' exit-code-or-#f)`：
  `ui-handle-key` / `ui-handle-paste` / `ui-submit` / `ui-cancel` / `ui-toggle-mode` /
  `ui-notice` / `ui-resize` / `ui-clear-notices` / `ui-set-theme` / `ui-focus-window` /
  `ui-focus-cycle` / `ui-close-window`。
- 没有通用 event/effect ADT 或 interpreter；需要副作用时直接调用注入的函数。
- `run-source`/`run-repl` 可在既有返回值后追加 notices 列表，controller 用 `ui-notice`
  投影到 notices 窗口；真实实现由 `app/lease-runtime.rkt` 只把未捕获内部异常转为
  notices，shell/repl stderr（command not found、语法/内建错误等）直接走终端回显。

### 8.3 渲染管线

```text
ui-state + ui-context
  │ ui/render/default-view.rkt : ui-render  （纯函数）
  ▼
screen (geometry.rkt: rect / run / cursor / screen)
  │   内含 styled-line + face（styled.rkt，无 ANSI）
  │   viewport 投影、底部 stack 平铺、focus-aware cursor
  ▼
output/host.rkt : present-screen!  （display-host = write-ops!/flush!/query-cursor!）
  │ ui/render/frame.rkt : screen diff -> 脏行 -> 语义 op IR (op.rkt)
  ▼
output/sink.rkt : ops->bytes / write-ops!  （唯一 op IR -> ANSI 字节点）
  ▼
终端
```

- 输入区语义角色由 `editor/shell-scan.rkt` / `editor/repl-scan.rkt` 产出
  （bracket depth / syntax / word-color 等纯 role），`ui/render/*-theme.rkt` +
  `syntax-theme.rkt` 把 role 合成 face。
- `output/host.rkt` 负责屏幕 diff 与滚动历史处理；resize 时对旧/新 UI 行并集做
  清空/重绘（两侧都空的行保留终端输出历史），退出时按底部窗口矩形清理临时窗口
  并复位光标；宽字符按显示列写并标记 tail。

### 8.4 可定制显示配置 `display-profile`

```racket
(struct display-profile (theme prompt keymap input-modes commands meta))
```

- 纯数据、可 `display-profile-overlay`，独立于 `config-env`（但同属 session 级配置）。
- `ui/profile/profile-view.rkt` 解析：profile keymap = 默认 layered keymap + profile layers；
  theme role/token → face；prompt generator（`prompt-context -> prompt-output`）→ styled-line；
  `commands` 支持按 symbol 覆盖按键/UI 命令。
- 默认 `shell` / `repl` 输入模式、keymap、主题（default/bright/mono/solarized）
  都是默认 profile 的一部分，而不是硬编码分支。
- Prompt 不是模板/转义语法：`magicsh/prompt.rkt` 定义不可变 `prompt-context`
  （mode/cwd/previous-cwd/status/shell-name/user/host/now/config-env/runtime-env/
  session/run-string）、generator registry（racket-context runtime cache，不进快照）
  及 `prompt-cwd`/`prompt-status`/`prompt-var` 等状态读取函数和 `prompt-text`/
  `prompt-concat`/`prompt-join`/`prompt-if`/`prompt-when`/`prompt-map`/
  `prompt-wrap`/`prompt-format` 组合子，以及 `prompt-rgb`/`prompt-segment`/
  `prompt-color`/`prompt-style` 分段 RGB 着色 API（`prompt-output` = 字符串、
  带自定义 RGB fg/bg 的 segment，或它们的列表）。`repl/prompt-api.rkt` 注入
  `set-shell-prompt!`/`set-repl-prompt!`/`set-prompt!` 与 `prompt-run/string`；
  `ui/core/prompt-sync.rkt` 在显示前构造上下文并求值，异常时回退内置默认。
  `ui/render/prompt.rkt` 把生成输出（字符串/ANSI/分段）归一化为 styled-line。

### 8.5 集中设置（`settings.rkt`）

用户可配置面保持很小：`magicsh/settings.rkt` 用纯数据集中管理补全/文档设置，
随 `ui-state` 线程传递（`ui-state-settings` / `ui-set-settings`），不进
`config-env`/快照。外部 `~/.config/magic/config` 文件加载暂缓；未来 config 文件
只暴露布尔开关，尺寸/delay 等保留程序内默认值。

| 组 | 开关/字段 |
|---|---|
| completion | `enabled?`、`shell-enabled?`、`repl-auto?`、`delay-ms`（600）、`max-rows`（6） |
| docs | `enabled?`、`follow-completion?`、`preferred-height`（10）、`history-limit`（20） |

`make-default-ui-state` 接受 `#:settings`；`ui-set-settings` 更新设置并立即关闭被禁用的
补全/文档窗口。`env/config-env` 仍是 shell 配置快照，`ui/profile` 仍是显示 profile。

### 8.6 应用窗口模式（`ui/apps/`）

三个内置应用都遵循同一模式：业务状态放 `window.meta[key]`，投影成统一
`window.editor` 文档 + `meta['line-faces]` 行 face；核心 state/stack/render 不认识具体应用。

| 应用 | meta key | 默认可见性 | 特殊点 |
|---|---|---|---|
| completion | `'completion` | 输入补全时 | `completion/core` 的 provider 代数生成候选（shell：bindings/alias/keyword/PATH/变量/文件；repl：namespace/requires/当前输入/模块路径）；shell 仅 Tab 触发，repl 600ms debounce 自动触发（输入时旧 timer token 失效）；首项为当前 prefix 本身（接受即保留输入）、候选投影到 editor、`show-cursor?=#f`；窗口聚焦时抢 `Up/Down/Tab/Enter/Esc/C-g`，`C-o` 聚焦 |
| docs | `'docs` | 显式打开 | `C-d` 唤出/关闭，`C-x d` 查询光标处词/前缀；项目文档（`project-docs/`：builtin/sh-def/项目 repl API/主题页，全英文统一文本）与 Racket 文档（`racket/docs-source.rkt`）分开查找，外部 man 与 Racket 库文档由独立 helper 进程异步查；`C-Up/C-Down` 聚焦，历史/锁定键 |
| notices | `'notices` | 有 notice/error 行才显示 | 高度上限 6 行保留最新行，error/warning 用 error face；清空即隐藏；`C-g`/`Esc` 关闭 |

通用关窗 `C-w d`；焦点切换 `C-Up`/`C-Down` 按 input → 底部 stack 顺序循环。

### 8.7 宿主循环（`app/`）

```text
repl.rkt → app/boot.rkt → app/repl-runner.rkt → app/tui-loop.rkt
boot            : 先装 signal policy，再打开/关闭 main-screen terminal，统一清理
repl-runner     : 组装 lease + default session，加载启动配置，再组装 profile +
                  初始 ui-state
startup-config  : ~/.config/magic/boot（shell，先）+
                  ~/.config/magic/boot-r（repl，后；完整求值器/require/
                  define-sh/env 快照 API，可 (env-use (load-env PATH)) 自动配置）；
                  ~/.config/magic/config 为配置文件名保留（功能暂留空占位）
tui-loop (唯一 host loop):
  sync (input-pump / signalfd / docs-ready / 5min watchdog)
    ├─ key/paste/resize/notice → ui-* 领域 API
    ├─ SIGCHLD → job-notice-tracker-poll! → ui-notice
    ├─ TERM/HUP → finish（停 docs helper、HUP jobs）
    └─ docs 结果 → ui-docs-receive
  screen = ui-render state context
  present-screen! display-host ...   （diff → op → sink）
```

真实 `ui-capabilities` 由 `app/session-capabilities.rkt` 提供：
`lease-runtime` 执行命令、`tty/terminal`+`tty/lease` 管终端、`snapshot-ops` 管快照、
`docs-runtime` 懒启动 docs helper 进程并通过 mailbox/ready evt 回传结果。

---

## 9. 模块目录速查

| 目录 | 职责 |
|---|---|
| `magicsh/ast/` | shell AST 纯数据 + AST↔sexpr 编解码（版本化 IR） |
| `magicsh/syntax/` | shell 词法/解析/word-expand/算术/显示 + 共享 shell 词汇表（`shell-lexicon.rkt`） |
| `magicsh/posix/` | POSIX 兼容实现：options/alias/traps/getopts/umask/pattern/printf/builtins |
| `magicsh/env/` | config-env / command-spec / arg-spec / runtime-env / shell-state / fd / effective / diff / snapshot / default |
| `magicsh/exec/` | 执行边界：context/computation/transform/compile/expand/pipeline/process-pipeline/runner/builtins/api/inspect |
| `magicsh/repl/` | repl 求值器（define-sh/bind/require 记录/Racket eval）+ prompt-api |
| `magicsh/racket/` | Racket 侧环境与工具：context/source 分析/完成/文档（docs-source）/模块索引 |
| `magicsh/jobs/` | job 表/回收/选择/操作/异步 notices |
| `magicsh/os/` | process-ops 能力 bundle、signals、Linux FFI（process/signal/fd/termios/child-manager/helper-process） |
| `magicsh/tty/` | main-screen 终端生命周期、foreground lease、DSR cursor query |
| `magicsh/editor/` | 不可变文档/选区/编辑/键图/配对/indent/语法高亮扫描 |
| `magicsh/ui/core/` | ui-state/context/controller/window/stack/focus/input-view/input-mode/workspace/prompt-sync |
| `magicsh/ui/render/` | 纯渲染：default-view/geometry/styled/viewport/frame/op/prompt/theme/syntax-theme |
| `magicsh/ui/profile/` | display-profile 与解析 |
| `magicsh/completion/` | 函数式补全核心/provider：request/candidate/result + 组合代数、上下文、shell/repl providers |
| `magicsh/ui/apps/` | completion / docs / notices 应用 |
| `magicsh/docs/` | 文档领域：target/model/text/man/racket-docs/doc-html/service/protocol/async/helper-main（command-docs 仅兼容 re-export） |
| `magicsh/project-docs/` | 项目文档（与 Racket 语法/文档查找分离）：catalog（内置 builtin/repl API/项目主题，Racket 风格 Signature/Contract + Documentation + Examples/See Also，全英文）+ source（command-spec/项目主题查找） |
| `magicsh/output/` | display-host + 唯一 ANSI sink |
| `magicsh/app/` | boot/repl-runner/startup-check/startup-config/tui-loop/session-capabilities/lease-runtime/docs-runtime/snapshot-ops/input-pump/signal-support |

---

## 10. 扩展点

1. **新增 builtin**
   - 在 `exec/builtins.rkt`（或 `posix/builtins/*` + `posix/builtins.rkt`）实现
     `(handler argv ctx) -> (values ctx' status)`；
   - 用 `make-builtin-spec` 加入 `env/default.rkt`（或由 config overlay 注入）；
   - 若改 runtime 状态，通过 `shell-state`/`runtime-env` 纯更新函数，不改全局。
2. **新增 shell/repl 命令**
   - repl：`(define def (define-sh ...))` 写 `command-defs` 并返回句柄，再 `(bind-shell-command "name" def)`；
   - 组合：`make-composition-spec`；shell 函数：`make-shell-function-spec`；
   - 快照往返由 `env/snapshot.rkt` + `ast/io.rkt` 覆盖（新的 payload 需可序列化）。
3. **新增环境项**
   - 配置级 → 加进 `config-env` 表 + snapshot codec + diff + overlay；
   - 运行级 → 加进 `runtime-env.shell-state` 并提供纯更新函数；
   - 只有真正需要快照/比较/复用的才进 `config-env`。
4. **新增 UI 窗口应用**
   - 业务状态放 `window.meta[key]`，投影到 `window.editor` + `meta['line-faces]`；
   - 通过 `ui-state-add-bottom-window/layer` 挂到 stack；
   - 需要的副作用在 `ui-capabilities` 加函数，不用 event 协议。
5. **新增显示定制**
   - 用 `display-profile-overlay` 提供 theme/prompt/keymap/input-modes/commands；
   - 新语义 role 由 scanner 产出、由 theme 映射到 face，渲染器保持通用。
6. **新增异步/阻塞能力**
   - 不要在主进程起 Racket `subprocess`/未知线程；
   - 用 `os/linux/helper-process.rkt` 起独立 helper OS 进程，
     经 plain-data sexpr 协议通信，结果通过 mailbox/ready evt 进 tui-loop；
   - 生命周期交给 `child-manager`。

---

## 11. shell 语法子集与 POSIX 能力边界

> 当前没有运行期 posix/magicsh profile 切换：parser 只接受已实现的语法子集，
> 未实现语法自然解析失败。完整、可维护的能力清单见 §11.1 / §11.2。

### 11.1 当前已实现子集

当前实现已覆盖日常交互与相当一部分 POSIX 脚本所需：

- 词法/语法：引号/转义/续行、管道 `|`、列表 `;`/`&`/`&&`/`||`、重定向
  `< > >> <> >| << <<-`、任意 fd 重定向、`{ }`/`( )`、`if`、`for`、
  `while`/`until`、`case`、函数定义、`!`、后台 `&` 与 shell worker；
- 展开：参数展开（`:- := :? :+ - = ? + # ## % %%`、`${#var}`、`${var:off:len}`）、
  `$(...)`/反引号、`$((...))` 算术、IFS 字段切分、`"$@"`/`"$*"`、glob、tilde；
- 内建：`:` `.` `break` `continue` `eval` `exec` `exit` `export` `readonly`
  `return` `set` `shift` `times` `trap` `unset` `cd` `pwd` `echo` `printf`
  `test`/`[` `read` `getopts` `umask` `command` `type` `hash` `alias`/`unalias`
  `jobs`/`fg`/`bg`/`wait`/`kill` `true`/`false`；
- 选项子集：`set -a/-e/-u/-n/-f/-C/-x` 与 `set -o pipefail`；`set -a` 赋值自动导出，`set -n` 只解析不执行后续命令，`set -x` 按 `PS4` 输出展开后的命令/赋值 trace；
- 特殊参数：`$?` `$#` `$@` `$*` `$0` `$$` `$!` `$-`、位置参数；
- 展开副作用与子 shell/pipeline 隔离、`PWD`/`OLDPWD`、只读变量、EXIT trap，以及 `HUP/INT/QUIT/TERM/USR1/USR2` 的 signalfd 安全点 trap 派发与 `trap ''` 子进程继承。

判定：**以 POSIX shell 作为主目标已经足够**。剩余少量低成本兼容项（如 `times`
子进程 CPU 统计、部分 `read`/`getopts`/`printf` 边角）按需补，不影响架构。

### 11.2 明确放弃的非目标（受当前架构约束）

以下能力与现有边界冲突或收益过低，**不再列入路线图**：

| 放弃项 | 原因（架构层面） |
|---|---|
| 数组/关联数组、`declare -a/-A`、`mapfile`/`readarray`、nameref | `config-env` 是扁平 string 变量表 + 纯可序列化快照；数组需要变量属性、下标语法、`"${a[@]}"` 多字段切分与新版 IR，侵入整个 parser/expand/snapshot 链 |
| `${var/pat/repl}`、`${!var}`、`${var@Q}` 等 bash/ksh 扩展 | 非 POSIX；replace 可在现有 pattern matcher 上做但不值得增加展开分支（当前给出明确错误） |
| `[[ ... ]]`、`=~` 正则条件 | 需要独立语法、自己的展开规则（不切分/不 glob）和条件求值器；`test`/`[` + `case` 已覆盖 POSIX 用法 |
| 进程替换 `<(...)` / `>(...)`、`coproc` | 需要双向管道与异步子进程生命周期，与同步纯函数 `sh-comp : ctx -> ctx' status` 模型冲突，也难以保证 fd/作业回收不变量 |
| 完整词法 alias 展开（运算符/重定向/多词/尾空格） | alias 是 runtime 状态，而 parser/展开要预先知道 alias 才能定义 token 语法；保持「简单 simple-command 首词 alias」即可 |
| 不可序列化的进程内 Racket closure 后台化（如带 procedure handler 的 direct-command） | 后台 shell 行通过独立 worker 进程执行可序列化 AST/config/runtime；闭包不能安全跨进程复制 |
| `local` / 函数作用域变量、动态作用域 | POSIX 不要求；当前变量是扁平 config-env，需引入调用帧与作用域栈 |
| 白名单之外的信号 trap（`SIGCHLD`/`SIGWINCH`/`SIGPIPE`/定时器/致命信号） | Racket runtime 处理 `SIGPIPE`/致命信号，racket-tui 独占 `SIGWINCH` signalfd，`SIGCHLD` 属于 job reaper；已支持 `HUP/INT/QUIT/TERM/USR1/USR2` 的 signalfd 安全点派发，其余信号显式拒绝 |
| `select`、`time` 保留字、`case ;;&`/`;&`、`shopt`、完整 `set -o`、brace expansion | 非 POSIX 低价值扩展；保持语法面/选项面稳定（brace expansion 实现不难，但不作为目标） |
| zsh 扩展（glob qualifiers、`**`、multios、`=(...)` 等） | 明确不支持 |
| `times` 子进程 CPU 精确统计、`ulimit` 等宿主资源接口 | 需要 rusage/rlimit 额外 FFI 与跨后端统一，价值低；保留占位/不强求 |

### 11.3 后续方向

- repl 侧：`define-sh` 嵌套/宏形式、输出显示、动态 def capture 语法增强。
- 显示面：display-profile 独立序列化/快照、更多主题/输入模式自定义。
- 终端：真实 TTY 交互回归测试与终端能力扩展。
- 视需要补低成本 POSIX 兼容项：更多 `read`/`printf`/`getopts` 边角与 job control 语义。

## 12. 构建与测试

```bash
racket build.rkt compile         # raco make 各入口与测试
racket build.rkt test            # compile + raco test tests
racket build.rkt run             # 用户自定义命令流程演示
racket build.rkt run-repl        # 交互 TUI
racket build.rkt run-tui-demo    # 脚本输入驱动 TUI 演示
racket build.rkt clean           # 清理 compiled/
```

测试覆盖：环境/快照/session 边界（`test-env.rkt`、`test-runner.rkt`）、
shell 语法与执行（`test-shell-syntax.rkt`）、repl（`test-repl-eval.rkt`、`test-arg-spec.rkt`）、
作业控制（`test-job-control.rkt`）、函数式补全（`test-completion.rkt`）、UI 输入/渲染/profile/窗口焦点/文档/notices
（`test-input-view.rkt`、`test-display-surface.rkt`、`test-display-tools.rkt`、
`test-window-focus.rkt`、`test-notices.rkt`、`test-error-routing.rkt`、`test-docs.rkt`、
`test-racket-completion.rkt`、`test-tui-host.rkt`）。
