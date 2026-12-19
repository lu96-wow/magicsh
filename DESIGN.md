# magicsh 设计想法：双环境快照 + 可定制显示面

> 讨论稿。目标是把「真正的 magic shell」拆成可以实现、可以逐步迁移的设计。
> 核心不是把一切都塞进 env，而是让用户**用起来顺手**：
> 自定义命令、绑定命令名、组合命令、保存/对比/复用配置，同时不破坏 shell
> 的进程语义。

---

## 0. 设计原则（先定边界）

1. **分开两种环境**
   - `config-env`：可快照、可比较、可组合的用户/shell 配置环境。
   - `runtime-env`：当前进程/会话的运行时上下文，跟随进程，不参与快照。
2. **只有真正改变环境状态的操作才产生新环境**
   - `ls` / `whoami` / `echo` / 管道 / 外部程序这类观察/执行命令：
     **不改变 config-env，也不改变 runtime-env 的持久部分**。
   - `cd` 改变 runtime-env 的 cwd，不改变 config-env。
   - `define-sh` / `bind-shell-command` / `export` / `unset`：改变 config-env。
3. **命令定义与 shell 名字绑定是两步**
   - `define-sh` 只在 s-exp 里加入/定义命令值，**不会自动暴露给 shell**；
   - 要能从 shell 按名字调用，必须再显式绑定一个字符串名字，例如：
     ```racket
     (define-sh (greet who) ...)             ; 1. s-exp 命令定义
     (bind-shell-command "greet-who" greet)  ; 2. 绑定 shell 名字
     ```
   - 名字是字符串，定义是 s-exp 值/definition；两者分属 config-env 的两张表。
4. **工作目录是进程启动时的特殊变量**
   - cwd 属于 runtime-env；
   - 加载/应用一个 config snapshot **绝不能**改变当前进程的工作目录；
   - 否则共享/切换快照会把当前 shell 的工作位置弄乱。
5. **Racket 侧引用不进 shell 快照**
   - `require`、`racket/base` 绑定、动态 `require`、模块图、Racket namespace 中
     的普通定义/闭包，属于 Racket 侧执行环境；
   - 它们不是 shell 环境的一部分，不参与 config-env 的序列化/比较/快照；
   - shell 命令可以引用 Racket 侧能力，但那是“运行时引用”，不是快照内容。
6. **快照只为“配置复用”服务**
   - 不要把 `$?`、位置参数、job 表、终端光标、输入草稿、history、
     Racket 模块缓存等会话瞬时态塞进 config-env。
7. **显示区同样是可组合配置**
   - 当前输入区/prompt/着色/keymap/panel 是默认显示配置；
   - 显示面抽象成可 overlay 的 profile/surface，允许自定义。

一句话：

```text
magicsh session
  = config-env (可快照)
  + display-profile (可快照/可组合)
  + runtime-env (进程/会话上下文，不快照)
  + racket-context (Racket namespace/requires，不参与 shell 快照)
  + effects/IO/host
```

---

## 1. 现状盘点：哪些能保留，哪些阻碍快照

### 1.1 已经很好的基础

- `magicsh/shell/exec/computation.rkt`
  - `sh-comp = ctx -> (values ctx' status)`，命令本身是纯计算值。
  - `sh-bind` / `sh-seq` / `sh-pipe` / `sh-and` / `sh-or` 已经是组合子。
- `magicsh/shell/context.rkt`
  - `sh-ctx` 显式携带 `state / io / runtime / commands`，核心执行不靠隐式全局。
- `magicsh/shell/sexp/forms.rkt` / `run.rkt`
  - 命令可以是 lazy 值，`sh-run` 是显式执行边界。
- `magicsh/ui/*` 与 `magicsh/render/sink.rkt`
  - 已经是 `styled-line / screen / panel / op IR -> ANSI bytes` 的分层，
    显示数据与终端写入基本分离。
- `magicsh/editor/keymap.rkt`
  - 已有 flat + layered keymap、模式层和可绑定 DSL。

### 1.2 目前的问题

| 位置 | 现状 | 问题 |
|---|---|---|
| `global-state.rkt` | `state-box` 保存全局 `shell-state` | 把 config/runtime/进程 cwd 混在一个全局单例里 |
| `shell/env.rkt` | `sync-shell-state!` 读写 Racket 进程 cwd/env | 环境变更和宿主进程全局状态强耦合 |
| `shell/registry.rkt` | `command-registry` entries 用 `#:mutable` | 命令表靠 `set!` 修改，无法无痛快照 |
| `shell/state.rkt` | `shell-state` 含 `env/cwd/status/args/functions` | 配置（commands/functions/env）和运行时（cwd/status/args）混在一起 |
| `shell/sexp/evaluator.rkt` | Racket namespace `eval/define/set!` 直接改绑定 | Racket 侧定义与 shell 环境边界不清 |
| `shell/context.rkt` | `sh-ctx` 已有 `commands`，但 functions 还在 state | 命令/函数/变量分散在三处 |
| 现有 s-exp 命令 | `command` 值可直接放进 registry | 没有区分“s-exp 命令定义”与“shell 字符串名字绑定” |

结论：**计算层已经接近纯函数，但“环境”没有分层。**
下一步先把环境拆成 config-env / runtime-env，再把 s-exp 命令定义和
shell 绑定拆成两个显式配置动作。

---

## 2. 两种环境

### 2.1 config-env（配置环境，可快照）

config-env 是用户/shell 的**配置声明集合**，应该尽量小、稳定、可序列化、
可比较、可 overlay。它里面最核心的是两张分开的命令表：

```racket
(struct config-env
  (command-defs    ; hash symbol -> command-spec   ; s-exp 侧命令定义/函数值
   shell-bindings  ; hash string -> command-ref    ; shell 字符串名字 -> 命令定义
   vars            ; hash name -> config-value     ; 用户声明的 shell/s-exp 变量
   exports         ; set name                      ; 明确对子进程导出的变量
   options         ; hash                          ; shell 选项（未来）
   meta)           ; provenance / 版本 / 父快照 / 来源文件
  #:transparent)
```

#### 两张命令表的关系

- **`command-defs`（s-exp 侧）**
  - `define-sh` 写入这里；
  - 键是 s-exp 标识符（symbol），例如 `greet`；
  - s-exp 里可以直接调用 `(greet "world")`；
  - 可以重定义、组合、包装，不影响其他名字。

- **`shell-bindings`（shell 侧）**
  - 键是 shell 命令名字符串，例如 `"greet-who"`；
  - 值是对 command-def（或内建/外部命令）的引用；
  - 只有存在于这里，shell 输入 `greet-who world` 才能找到命令；
  - 一个定义可以绑定多个 shell 名；也可以解绑/replace，不影响 s-exp 定义。

```racket
;; 只有定义：shell 里还找不到 greet-who
(define-sh (greet who)
  (sh-cmd "echo" (format "hello ~a" who)))

;; 显式绑定到 shell 字符串名字
(bind-shell-command "greet-who" greet)

;; shell 可用；s-exp 侧仍可用 greet
```

典型内容：

- **默认命令**：不是特殊全局表，而是从空配置环境叠加出来的
  `command-defs` + `shell-bindings`：
  ```text
  empty-config-env
    + core-builtins (echo/pwd/cd/export/unset/...)
    + default-external wrappers (ls/...)
    + config/builtins.rkt
    + 用户 define-sh / bind-shell-command
  ```
- **命令定义**：
  - `define-sh` 产生的 command-spec；
  - 包装/组合已有命令后的新 spec；
  - shell 函数定义可作为“内部定义 + shell 绑定”的组合写入配置。
- **exported 变量**：
  - `export FOO=bar`、配置的 `PATH` 覆盖等；
  - 只是“用户显式配置的导出”，不是运行中的整个进程环境。
- **不包含**：
  - `cwd`（属于 runtime-env，见 2.2）
  - 继承自操作系统的完整 process env（属于 runtime-env）
  - `$?`、位置参数、jobs、I/O、端口、线程
  - 终端尺寸、光标、输入草稿、history、显示面板状态
  - Racket namespace 中的 `require` / 普通 Racket 定义 / 闭包
  - 任何不可序列化的宿主句柄

### 2.2 runtime-env（运行时环境，不参与快照）

runtime-env 是当前 shell 会话/进程实例的运行上下文。它可以从进程启动状态
初始化，也可以被 `cd` 等操作修改，但**不进入 config snapshot**。

```racket
(struct runtime-env
  (cwd            ; string          ; 进程启动时的 cwd 或之后 cd 的结果
   inherited-env  ; hash string->string ; 启动时继承的进程环境
   status         ; exact-integer?  ; $?（可放在 runtime 或命令返回寄存器）
   args           ; listof string   ; 位置参数/调用帧（也可单独 call-frame）
   jobs/runtime)  ; 宿主 job table、foreground pgrp 等
  #:transparent)
```

说明：

- **cwd 是特殊进程变量**：
  - 启动时由 `current-directory` 初始化；
  - `cd` 只更新 runtime-env.cwd；
  - 加载 config snapshot 时**不改 cwd**；
  - 需要与外部 Racket API 交互时，由宿主适配层按当前 runtime-env.cwd
    临时同步，而不是让 config-env 拥有 cwd。
- **进程环境**：
  - 启动时继承的 env 属于 runtime-env；
  - config-env.exports 覆盖在上面，得到子进程实际使用的 env：
    ```racket
    (effective-process-env config-env runtime-env)
      = (hash-union (runtime-env-inherited-env rt)
                    (filter-and-stringify (config-env-exports cfg)
                                          (config-env-vars cfg)))
    ```
  - `export FOO=bar` 写入 config-env.vars + config-env.exports（可快照）；
  - `FOO=bar cmd` 的临时前缀赋值只影响那一次执行，不改变 config-env；
  - `unset` 若需要覆盖继承 env，config-env 记录显式删除 tombstone。
- **`$?` / args / jobs / io**：
  - 是运行时寄存器/宿主状态；
  - 不参与 config-env diff，也不影响快照 id。

### 2.3 Racket 侧环境（不叫 shell env）

`s-exp` 里 `(require racket/base)`、`(require ...)`、动态 `require`、
普通 Racket `define` / `set!` / 闭包、模块图：

- 属于 **Racket 侧引用/代码环境**，由 Racket namespace/session 管理；
- 不属于 shell 的 config-env，也不属于 runtime-env 的快照内容；
- 理由：
  - `require` 是代码依赖/模块系统，不是 shell 配置；
  - 动态 `require` 可能依赖当前文件系统/安装包，快照无法保证可移植；
  - Racket 闭包/process/port 本身不可序列化。
- 允许 `define-sh` 命令体在运行时引用 Racket 侧函数/模块，但快照只保存
  shell 级命令声明与引用描述；加载快照后在当前 Racket 会话里解析引用。
- 因此需要明确区分执行上下文：
  ```text
  execution context =
    (config-env, runtime-env, racket-context, io, host-runtime)
  ```
  其中只有 `config-env`（以及可选的显示 profile）是 shell 快照内容。

---

## 3. 哪些操作改变哪个环境

这是保证“用起来顺手”的关键：普通命令不应该让快照不断变化，
快照 diff 必须干净、可理解。

| 操作 | config-env.command-defs | config-env.shell-bindings | runtime-env | Racket 侧 |
|---|---|---|---|---|
| `ls` / `whoami` / `echo` / 管道 | 不变 | 不变 | 不变 | 不变 |
| 外部程序 / job 启动 | 不变 | 不变 | 不变（jobs/status 宿主侧） | 不变 |
| `cd` | 不变 | 不变 | cwd 改变 | 不变 |
| `export FOO=bar` / `unset FOO` | 不变 | 不变 | 有效进程 env 派生改变 | 不变 |
| 独立赋值 `FOO=bar` | 不变 | 不变 | 不变（vars 改变见下） | 不变 |
| `define-sh` | **改变** | 不变 | 不变 | 不变 |
| `bind-shell-command "x" cmd` | 不变 | **改变** | 不变 | 不变 |
| `unbind-shell-command "x"` | 不变 | 改变 | 不变 | 不变 |
| shell 函数 `name() { ...; }` | 可生成内部 def | 写入 shell 绑定 | 不变 | 不变 |
| 前缀赋值 `FOO=bar cmd` | 不变 | 不变 | 临时 overlay，仅该 stage | 不变 |
| `source` shell 脚本 | 按脚本内定义变化 | 按脚本内绑定变化 | 脚本内 `cd` 可改变 runtime-env | 不变 |
| Racket `require` / `(define x ...)` | 不变 | 不变 | 不变 | 改变 Racket 会话 |

补充：

- shell 变量赋值 / export 若改变的是 `config-env.vars/exports`，应与命令表
  分开记录 diff；
- `cd` 只改 runtime-env；
- s-exp 里 `define-sh` 后再调用该命令定义，不要求先有 shell 绑定；
- shell 里调用 `"greet-who"` 必须先在 `shell-bindings` 里有绑定。

设计含义：

- 命令可以声明自己的环境效果（可选但推荐）：
  ```racket
  (command-spec
   #:env-effect 'none          ; none | config-def | config-binding | runtime | both
   ...)
  ```
  - 大多数内置/外部命令默认 `none`；
  - `cd` 标记 `runtime`；
  - `define-sh` 是 s-exp 定义动作（改 command-defs）；
  - `bind-shell-command` 是 shell 绑定动作（改 shell-bindings）；
  - `export` / `unset` 改 vars/exports。
- 执行结果统一但允许“无变化”：
  ```racket
  (run-source config-env runtime-env source #:racket rctx #:io io)
  -> (values config-env' runtime-env' status effects)
  ```
  对于 `ls` / `whoami`，返回同一个 `config-env` 值（同一个 snapshot/id）。

---

## 4. 命令定义、绑定、组合与快照

### 4.1 command-spec：可快照的命令描述

config-env 不保存不可序列化的闭包，而保存 command-spec；执行时编译为
`sh-comp` / handler，编译结果作为派生缓存放在会话侧。

```racket
(struct command-spec
  (name          ; 内部/显示名（s-exp 定义可用 symbol 关联）
   kind          ; 'builtin | 'external | 'sh-def | 'alias | 'composition
   payload       ; builtin-id / program-string / s-exp shell body / ...
   env-effect    ; 'none | 'runtime | 'config-def | 'config-binding | 'both
   meta)         ; doc / provenance / source-file
  #:transparent)
```

- shell 命令调用时按当前 `shell-bindings` 取 `command-ref`，再找到 spec；
- s-exp 调用时直接按 `command-defs` 的 symbol 取 spec 或命令值；
- 编译可缓存（key = spec digest + racket-context dependency），但缓存不进快照；
- config snapshot 保存的是“如何重建命令”，不是“编译后的闭包”。

### 4.2 `define-sh`：只在 s-exp 侧定义命令

```racket
;; 推荐主形式：参数 + computation body（多表达式按 sh-seq 连接）
(define-sh (greet who)
  (sh-cmd "echo" (format "hello ~a" who))
  (sh-cmd "pwd"))

;; 也支持直接绑定一个 computation/procedure 值（s-exp 风格）
(define-sh greet2
  (λ (args)
    (sh-cmd "echo" (string-join args " "))))
```

语义：

1. 把定义写成 `command-spec(kind='sh-def)`；
2. 以 s-exp 标识符 `greet` 写入新的 `config-env.command-defs`；
3. **不**写入 `config-env.shell-bindings`，因此 shell 里暂时按名字找不到；
4. 返回新 config-env，不修改旧 config-env；
5. s-exp 里可以直接调用 `(greet "world")`，或者把命令值传给组合子；
6. 命令体里的表达式默认是 **lazy computation**，不要隐式 eager `sh-run`；
   - 组合用 `sh-seq` / `sh-bind` / `sh-pipe` / `sh-and` / `sh-or`；
   - `sh-run` 仅在明确“立即执行并拿结果”时使用。

### 4.3 `bind-shell-command`：显式绑定字符串名字

```racket
;; 把 s-exp 命令定义绑定到 shell 命令名
(bind-shell-command "greet-who" greet)
;; 或者把内建/外部命令绑定/别名到新名字
(bind-shell-command "my-ls" ls)
```

- 键是 shell 命名字符串；
- 值是 `command-ref`：
  - 引用 `command-defs` 中的 symbol（推荐，便于快照和重定义跟踪）；
  - 或内建/外部命令 spec；
  - 后续重定义 `greet` 时，已有 `"greet-who"` 绑定默认跟随同一 def key；
    （若希望稳定捕获旧版本，可提供显式 `(bind-shell-command "x" (capture-def greet))`）
- 解绑：
  ```racket
  (unbind-shell-command "greet-who")
  ```
- 替换：
  ```racket
  (bind-shell-command "greet-who" other-greet) ; 覆盖绑定
  ```
- 一个定义可绑定多个 shell 名；删除 s-exp 定义不等于解绑，绑定失效策略
  需要统一（建议报错或标记 missing，不允许静默落到外部程序）。

### 4.4 组合 / 包装

```racket
;; 覆盖命令定义：产生新 config-env，旧快照保持原样
(config-env-set-def cfg 'greet new-spec)

;; 包装旧命令：显式取旧 def 再生成新 def
(define (config-env-wrap-def cfg name wrapper)
  (define old (config-env-def cfg name))
  (config-env-set-def
   cfg name
   (make-sh-def name
     #:body (λ (argv rctx)
              (wrapper old argv rctx)))))
```

命令引用语义：

- s-exp 命令体里引用另一个命令，默认在运行时按当前 config-env 查
  `command-defs` / `shell-bindings`（更像 shell 动态环境）；
- 需要稳定旧实现时显式捕获旧 spec；
- 默认动态、显式 capture，两者边界在文档/API 中说清。

### 4.5 快照 / diff / overlay

```racket
(config-env->sexpr cfg)
(sexpr->config-env data)
(config-env-digest cfg)
(config-env=? a b)
(config-env-diff base target)
(config-env-overlay base overlay)      ; overlay 优先
(config-env-snapshot cfg)              ; 可保存值
(config-env-from-snapshot snap)        ; -> config-env
```

`config-env-diff` 分别报告定义与绑定：

```racket
(struct config-diff
  (added-defs removed-defs changed-defs
   added-bindings removed-bindings changed-bindings
   added-vars removed-vars changed-vars
   exports-changed options-changed meta-changed))
```

不比较、不显示：

- cwd
- process env 的继承部分
- `$?`、args、jobs
- Racket namespace 的 `require`/普通定义

典型体验：

```racket
;; 查看当前会话相对默认配置改了什么
(config-env-diff default-config-env session-config-env)
;; => added-defs: ("greet")
;;    added-bindings: (("greet-who" . greet))
;;    exports-changed: ("FOO")

;; 保存/恢复配置
(define snap (config-env-snapshot session-config-env))
(define new-session-cfg (config-env-from-snapshot snap))

;; 组合：默认 + 项目配置 + 当前会话
(define cfg (config-env-overlay
             (config-env-overlay default-config-env project-cfg)
             session-cfg))
```

overlay 需要显式删除语义（tombstone）才能表达“删除默认命令/绑定/变量”。

---

## 5. Racket 侧引用与执行边界

### 5.1 划分

```text
config-env       纯配置值，可快照/比较/overlay
runtime-env      当前进程/会话上下文（cwd/继承 env/$?/args/jobs...），不快照
racket-context   Racket namespace / required modules / 普通 Racket bindings
io/host          ports、终端、信号、进程 spawn、线程等副作用
```

执行一次输入时：

```racket
(run-source config-env runtime-env racket-context io source)
-> (values config-env' runtime-env' status effects)
```

- `ls` / `whoami`：
  - config-env' = config-env（同值/同 id）
  - runtime-env' 基本不变（除 status 等瞬时寄存器）
- `cd /tmp`：
  - config-env' = config-env
  - runtime-env' cwd = /tmp
- `export FOO=bar`：
  - config-env' = config-env + vars/exports
  - runtime-env' 不变
- `(require racket/base)` / `(define x 1)`（普通 Racket）：
  - 只改变 racket-context；
  - config-env/runtime-env 不变；
  - 不进任何 shell 快照/diff。
- `define-sh`：
  - 只改变 config-env.command-defs；
  - 不改变 shell-bindings；
  - 命令体引用 Racket 函数时，快照只保存引用描述，执行时在当前
    racket-context 解析。
- `bind-shell-command`：
  - 只改变 config-env.shell-bindings；
  - 不改变 command-defs 的正文。

### 5.2 namespace 过渡方案

当前 `sexp/evaluator.rkt` 依赖持久 Racket namespace。建议分阶段：

- **阶段 1**：
  - `define-sh` / `bind-shell-command` / shell 命令 / export 配置全部走 config-env；
  - 普通 Racket `define` / `require` 留在 racket-context，明确不参与快照；
  - `work-path` 参数不再通过 namespace 全局变量硬同步，而是从 runtime-env
    注入或用 parameter 隔离。
- **阶段 2**：
  - shell 定义可完全从 config-env 重建；
  - 命令编译缓存按 `(config-env digest, racket-context id)` 派生；
  - 支持从 config snapshot + 当前 racket-context 重建可执行会话。
- **无需强求**：
  - 不要求把任意 Racket 闭包序列化进 config snapshot；
  - 不要求快照恢复 Racket `require`/模块图。

---

## 6. 显示区 / 操作能力抽象

目标：把当前输入区能力抽象成可组合的显示配置/表面，当前实现作为默认配置。

### 6.1 概念模型

```racket
;; 显示配置：纯数据，可快照/overlay（可与 config-env 分开快照）
(struct display-profile
  (theme        ; role -> face 调色板
   prompt       ; shell/sexp prompt specs
   keymap       ; layered keymap（global/editor/shell/sexp/...）
   input-modes  ; shell/sexp/自定义模式（scanner/theme/submit 行为）
   panels       ; 面板/浮层声明（notice/errors/help/自定义）
   commands     ; 显示相关命令
   handlers)    ; 事件扩展点/插件描述
  #:transparent)
```

```racket
;; surface：纯状态 + 纯 plan 函数，只产出语义 op
(struct surface
  (state        ; 输入区/面板/focus/scroll 等
   update       ; (state, event, ctx) -> (values state' effects)
   render       ; state -> ops/screen（纯）
   layout))     ; state, size -> geometry
```

- 宿主 runtime 解释 `write-ops-effect` / `flush-effect` /
  `query-cursor-effect` 等；surface 不直接写终端。
- 当前 `buoy + repl/repl-state + prompt + theme + keymap` = 默认 surface/profile。
- 现有 `magicsh/ui/{styled,geometry,viewport,panel,frame}.rkt`、
  `render/sink.rkt`、`editor/keymap.rkt` 都复用，不重写渲染器。

### 6.2 可定制的显示能力

1. **主题 / 角色**
   - `theme` 是 `role -> face`；插件可声明新 role，主题决定样式。
2. **输入模式**
   - `input-mode` 描述 scanner / theme / submit / enter 行为；
   - 默认 shell / sexp 是配置项，不再是硬编码分支。
3. **面板 / 浮层**
   - 声明式 panel-spec（renderer/placement/keymap/event handler）；
   - notice/error/help/命令列表面板共用接口。
4. **操作/命令**
   - display-profile 贡献 keymap/commands；
   - 操作可读 config-env/runtime-env（例如显示 env diff），返回新的
     surface state + effects，不做隐式 `set!`。

### 6.3 与两种环境的关系

```text
session
  = config-env + runtime-env + racket-context + display-profile + host
```

- config-env 管命令/变量配置（可快照）；
- display-profile 管显示/交互配置（也可独立快照/overlay）；
- runtime-env/racket-context 是会话运行时，不随配置快照恢复；
- 会话快照可以同时保存 `(config-env, display-profile)`，但两者也可独立加载。

---

## 7. 推荐实现路线

### Phase 0：拆分双环境
- 新增 `magicsh/env/config.rkt`：config-env struct + command-defs /
  shell-bindings / vars / exports 纯操作。
- 新增/明确 runtime-env：cwd、继承进程 env、`$?`、args/jobs 视图。
- 把 `shell-state` 中的 `env/functions` 移入 config-env，`cwd/status/args`
  移入 runtime-env。
- `cd` 只改 runtime-env；`export`/`define-sh`/`bind-shell-command` 只改
  config-env；`ls`/`whoami` 不产生新 config-env（同值返回）。

### Phase 1：快照与命令定义
- config-env 序列化 / digest / diff / overlay / snapshot。
- `command-spec` + 编译缓存；默认内建/外部命令从空 config-env 叠加。
- `define-sh`（只写 command-defs）+ `bind-shell-command`（只写
  shell-bindings）；`source` 返回 config-env'。
- 移除 `global-state` 在核心执行里的依赖，cwd 不再由全局 box 提供。

### Phase 2：执行边界纯化
- `run-source` 显式返回 `(config-env', runtime-env', status, effects)`。
- Racket namespace 明确归 racket-context，不参与 shell 快照。
- 兼容层：旧 `current-shell-commands` / `work-path` 仅在宿主适配层保留。

### Phase 3：显示面抽象
- 抽出 surface/display-profile；当前 buoy/repl 变成默认 profile；
- keymap、theme、prompt、input-mode、panel/notice 都可配置；
- 提供 env diff / env 面板示例。

### Phase 4：高级体验
- 快照文件导入/导出；
- `:env` / diff 面板；
- 环境加载/组合的交互命令；
- 可选：更纯的 s-exp 子集求值器（不强迫兼容所有 Racket）。

---

## 8. 还需要讨论的问题

1. **`define-sh` 语法**
   - 主形式是 `(define-sh (name a b) body ...)`，是否同时支持
     `(define-sh name expr)`？
   - body 多表达式默认 `sh-seq` 还是必须显式 `sh-seq`？
   - 定义失败/部分执行时如何回滚 config-env？

2. **shell 绑定 API 细节**
   - `bind-shell-command "name" cmd` 的值是否只接受 s-exp 定义/命令值？
   - 绑定是引用 def key（重定义跟随），还是捕获当前 spec（稳定）？
     建议默认跟随并提供 capture。
   - 一个 def 多绑定、解绑后是否保留 def；绑定指向已删 def 时报错语义。
   - 命令名与 shell 变量/函数名冲突规则。

3. **config-env 的 vars/exports 范围**
   - 是否所有 `export`/独立赋值都进 config-env？
   - `FOO=bar cmd` 临时前缀明确不改 config-env；独立赋值 `FOO=bar` 是否持久进快照？
   - 继承的 OS env 永远在 runtime-env，只把用户覆盖/导出存 config-env，是否符合直觉？

4. **`cd` 与 runtime-env**
   - cwd 确定只属于 runtime-env；那 `PWD` / `OLDPWD` 是 runtime 派生还是
     也允许被 config 覆盖？
   - 加载 config snapshot 时是否需要提示“cwd 保持当前目录不变”？

5. **命令环境效果声明**
   - command-spec 是否强制声明 `env-effect`，还是大多数默认 `none`、
     特例标记 runtime/config？如何检测“命令是否改变 config-env”？

6. **Racket 侧引用边界**
   - `define-sh` 命令体中引用 Racket 函数时，快照只存引用描述还是把定义源码
     也存进 config-env？（`require` 不存，但命令体 s-exp 源码可以存）
   - 加载快照时如果当前 Racket 上下文缺少对应绑定，报错还是延迟到调用时？

7. **显示 profile 与 config-env 的关系**
   - 两者独立快照还是 session snapshot 打包？是否允许一个 snapshot 同时
     包含 env + display-profile？
   - 自定义显示以“overlay panel/theme/input-mode”为主，还是也允许整体
     surface 替换？

8. **文件边界**
   - 是否接受：
     ```text
     magicsh/env/
       config.rkt        ; config-env 纯操作（defs/bindings/vars/exports）
       runtime.rkt       ; runtime-env
       snapshot.rkt      ; sexpr/digest/diff/overlay
       command-spec.rkt
     magicsh/ui/surface/ ; 显示 profile/surface 抽象
     ```
   - 还是先放在现有 `shell/` 下，等接口稳定再拆目录？

---

## 9. 最小目标体验

```racket
;; 默认配置（从空 config-env 叠出来）
(define cfg0 default-config-env)
(define rt0 (initial-runtime-env))       ; cwd = 进程当前目录
(define rctx (make-racket-context))

;; 不影响环境的命令：cfg/rt 不变
(define-values (cfg1 rt1 status1 fx1)
  (run-source cfg0 rt0 rctx (sh-cmd "ls")))
;; cfg1 与 cfg0 相同；快照不脏

;; cd 只改 runtime-env，不改 config-env
(define-values (cfg2 rt2 status2 fx2)
  (run-source cfg1 rt1 rctx (source->computation "cd /tmp")))
;; cfg2 = cfg1；rt2.cwd = "/tmp"

;; 第一步：只在 s-exp 定义命令，shell 此时还没有 "greet-who"
(define cfg3
  (config-env-define-sh cfg2
    '(greet who)
    (sh-seq
     (sh-cmd "echo" (format "hello ~a" who))
     (sh-cmd "pwd"))))

;; 第二步：显式绑定 shell 字符串名字
(define cfg4
  (config-env-bind-shell-command cfg3 "greet-who" 'greet))

;; 对比默认配置：定义和绑定分别可见
(config-env-diff default-config-env cfg4)
;; => added-defs: ("greet")
;;    added-bindings: (("greet-who" . greet))

;; 快照只保存配置，不保存 cwd/进程 env/Racket require
(define snap (config-env-snapshot cfg4))

;; 新会话应用快照：不改变当前工作目录
(define cfg-new (config-env-from-snapshot snap))
```

显示侧同理：

```racket
(define profile0 default-display-profile)
(define profile1
  (display-profile-overlay
   profile0
   (display-profile
    #:theme my-theme
    #:panels (list (config-env-diff-panel))
    #:keymap ...)))
```

最终：

```racket
(magicsh-session
  #:config-env cfg4
  #:runtime-env rt2
  #:racket-context rctx
  #:display-profile profile1)
```

---

## 10. 总结

- **两种环境**：
  - `config-env`：可快照、可对比、可组合的 shell 配置
    （`command-defs` / `shell-bindings` / `vars` / `exports` / `options`）。
  - `runtime-env`：cwd、继承进程 env、`$?`、args、jobs 等运行时上下文，
    不参与快照。
- **命令定义与 shell 绑定分开**：
  - `define-sh` 只在 s-exp 侧写 `command-defs`；
  - `bind-shell-command` 才用字符串名字写入 `shell-bindings`；
  - 绑定/解绑/重定义都可独立 diff，旧快照不受影响。
- **只有配置状态改变才产生新 config-env**：
  - `ls` / `whoami` / 外部命令不改变 config-env；
  - `cd` 只改 runtime-env；
  - `export` / `unset` / 定义/绑定命令改 config-env。
- **cwd 是特殊进程变量**：
  - 属于 runtime-env，加载快照不会覆盖当前工作目录。
- **Racket 侧引用不进快照**：
  - `require` / racket/base / 动态 require / 普通 Racket definitions 属
    racket-context，不是 shell env；快照只保存 shell 配置与引用描述。
- **显示面**：
  - 当前 buoy/REPL 是默认 display-profile；主题、输入模式、面板、keymap、
    操作都可以纯数据 + 纯协议扩展。
- **目标**：让用户顺手地定义/绑定/组合/替换 shell 命令，快照/对比/复用配置，
  同时不破坏 shell 对进程、cwd 和 Racket 代码环境的直觉。
