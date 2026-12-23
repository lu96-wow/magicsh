# magicsh shell 语法子集

> 本文记录当前 parser / 执行器真正实现的 shell 能力子集。
> 没有运行期 `posix` / `magicsh` profile 切换：只有一套语法，parser 只识别这里
> 已经实现的内容；未实现的语法在解析阶段自然失败（如果它本身只是一个普通命令
> 名，则按普通命令查找失败处理）。

开发约定：

1. **parser 不接受“半实现”语法**：任何被识别成特殊 AST 的构造都必须在执行器里
   完整实现；不实现的语法不要进入 lexer/parser 的语法分支。
2. **新增能力一次性打通**：lexer/parser/AST → transform/expand → 测试 → 本文档。
3. **能力边界按实现定义**，不靠运行期拒绝列表或 dialect 开关定义。
4. 架构上暂时无法支持的 POSIX 语义记录在“已知架构偏差”中，不假装支持。

---

## 1. 词法与语法

### 已实现

- 引号/转义：`'...'`、`"..."`、`\` 转义、行续接、`#` 注释
- 命令替换：`` `...` ``、`$(...)`（嵌套解析为子 program IR）
- ANSI-C 引号：`$'...'`（扩展）
- 算术：`$((...))`、`$[...]`（扩展）、命令位置 `((...))`（扩展）、
  `for ((...))`（扩展）
- 单词与赋值：`NAME=value`、命令前缀赋值、独立赋值、`!` 取反、位置参数
- 列表/管道：`;`、`&&`、`||`、`|`、`|&`（扩展）
- 后台：单条 pipeline 的 `&`（`cmd &`）；`a && b &` / `a || b &` 这类
  AND-OR 列表后台不在当前子集内，解析阶段报错
- 分组：`{ ...; }`、`( ... )` 子 shell
- 重定向：`<`、`>`、`>>`、`<>`、`>|`、`>&`、`<&`、任意数字 fd 前缀、
  `<<`、`<<-`、`<<<`（扩展）、`&>`/`&>>`（扩展）
- 控制流：`if/elif/else/fi`、`for ... in ...; do ...; done`、
  `while/until ...; do ...; done`、`case ... in ... ;; ... esac`
- 函数：`name() { ...; }`，以及扩展形式 `function name { ...; }`
- heredoc 体按物理行挂接到对应命令

### 明确不在 parser 中（自然解析失败）

- `${var/pat/repl}`、`${var//pat/repl}`（pattern replacement）
- `${!var}`、`${var@Q}` 等 bash/ksh 参数扩展
- `${...}` 的其他未实现算子
- 属性/数组语法、`[[ ... ]]` 专用语法（`[[` 目前只是普通命令名，执行时按
  命令查找失败，而不是特殊语法）
- 进程替换 `<(...)` / `>(...)`、`coproc`
- `case` 的 `;&` / `;;&`
- brace expansion（`{a,b}` 只按普通字面词处理，不做展开）
- AND-OR 列表后台：`a && b &`、`a || b &`

---

## 2. 展开与算术

### 已实现

- 参数展开：
  - `${var:-word}`、`${var:=word}`、`${var:?word}`、`${var:+word}`
  - `${var-word}`、`${var=word}`、`${var?word}`、`${var+word}`
  - `${var#pat}`、`${var##pat}`、`${var%pat}`、`${var%%pat}`
  - `${#var}`
  - `${var:offset[:length]}`（扩展；非 POSIX 核心）
- 特殊/位置参数：`$?`、`$#`、`$@`、`$*`、`$0`、`$$`、`$!`、`$-`、`$1...`
- 命令替换、字段切分（IFS）、quote removal、`"$@"`/`"$*"`
- glob：`*` `?` `[...]`，POSIX 字符类、范围、`!`/`^` 取反、转义
- tilde 展开（`~` / `~/...`）
- 算术：C 风格整数运算，含赋值、`++/--`、`&&`/`||`、比较、位运算、
  三元、逗号、`**`、进制字面量（`0x...`、前导 0、`base#digits`）；
  `$((x=...))` 等赋值会回写 `config-env`（子 shell/pipeline 中隔离）

### 明确不支持

- `${var/pat/repl}`、`${!var}`、`${var@Q}`、数组/关联数组、`${a[@]}`
- `local` / 函数作用域变量（当前变量是扁平 `config-env`）
- 进程替换、coprocess、zsh 扩展

---

## 3. 内建与运行期能力

### 已实现内建

`:` `.` `break` `continue` `eval` `exec` `exit` `export` `readonly` `return`
`set` `shift` `times` `trap` `unset` `source`（`source` 为扩展，`.` 为标准形式）
`cd` `pwd` `echo` `printf` `test` `[` `read` `getopts` `umask` `command` `hash`
`alias` `unalias` `type` `jobs` `fg` `bg` `wait` `kill` `true` `false` `help`

### 选项子集

`set -a`（allexport，赋值自动导出）、`set -e`（errexit）、`set -u`
（nounset）、`set -n`（noexec，只解析不执行后续命令）、`set -f`（noglob）、`set -C`（noclobber）、
`set -x`/`set -o xtrace`（展开后命令/赋值按 `PS4` 输出到 stderr）、
`set -o pipefail`；支持 `+e` 等关闭、`set -o`/`+o`、`set --`。

特殊内建错误语义：非交互会话按 POSIX 中止并返回错误状态；交互会话
（REPL，`runtime-env` `interactive?`）返回普通状态并继续。

### 已知架构偏差（不是 profile）

- **信号 trap 派发**：有 trap 表、`-l`/`-p` 和 EXIT trap；没有 INT/TERM 等
  信号的 signalfd 实际派发。
- **后台模型**：只支持单条 pipeline 后台；AND-OR 列表后台在解析阶段失败。
- **alias**：只做 simple-command 首词展开，不是完整词法 alias 替换。
- **shell options**：只实现了上面列出的子集，POSIX 的其他选项（如 `-v` 等）未实现。
- **glob**：基于 Racket `file/glob`，与 POSIX pathname expansion 的细节
  （dotfile、排序、无匹配等）可能不同。
- **内建边界**：部分 `read`/`printf`/`getopts`/job control 语义尚未补齐。
- **函数/变量作用域**：变量模型是扁平 `config-env`，没有独立调用帧；
  `local` 等非 POSIX 扩展未实现。
- **`times`**：只保留占位，未提供精确子进程 CPU 统计。

---

## 4. 能力演进方式

- 新增语法/语义时，先确认它属于“当前可完整实现”的子集，再同时补：
  lexer/parser → AST（含 `ast/io.rkt` 序列化）→ exec 执行 → 测试 → 本文档。
- 不想支持的语法不要加进 parser 特殊分支；让它自然解析失败即可。
- 架构阻塞项（信号派发、复合后台、完整 alias 等）在本文档单独记录；需要突破时
  按架构改造推进，而不是用运行期 profile 绕过。
