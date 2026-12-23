#lang racket

;;; rebuild/magicsh/docs/command-docs.rkt - local docs for shell/repl commands
;;;
;;; Builtins, sh-def definitions, shell functions, aliases and compositions
;;; already live in the session as command-spec values; their docs can be
;;; produced synchronously without any helper process or external process.

(require racket/list
         racket/pretty
         racket/string
         "../env/command-spec.rkt"
         "../env/arg-spec.rkt"
         "../syntax/display.rkt")

(provide
 builtin-doc-lines
 sh-def-doc-lines
 shell-function-doc-lines
 alias-doc-lines
 composition-doc-lines
 command-spec-local-lines
 repl-builtin-doc-lines)

;; ── builtins ──────────────────────────────────────────────────────────

(define builtin-docs
  (hash
   'echo
   '("echo"
     "── 用法 ──"
     "echo [-n] [参数...]"
     "── 说明 ──"
     "把参数用空格连接后写到标准输出；-n 不输出结尾换行。")
   'pwd
   '("pwd"
     "── 用法 ──"
     "pwd"
     "── 说明 ──"
     "输出当前 runtime-env 的工作目录。")
   'cd
   '("cd"
     "── 用法 ──"
     "cd [目录|-]"
     "── 说明 ──"
     "切换 shell 工作目录，只修改 runtime-env.cwd，不修改 config-env。"
     "无参数时使用 HOME；cd - 使用 OLDPWD。")
   'export
   '("export"
     "── 用法 ──"
     "export NAME[=VALUE] ..."
     "── 说明 ──"
     "把变量写入 config-env 并标记为导出给子进程；参与配置快照。")
   'unset
   '("unset"
     "── 用法 ──"
     "unset NAME ..."
     "── 说明 ──"
     "在 config-env 中写入删除 tombstone，覆盖继承或先前导出的变量。")
   'true
   '("true" "── 说明 ──" "总是返回状态 0。")
   'false
   '("false" "── 说明 ──" "总是返回状态 1。")
   (string->symbol ":")
   '(":"
     "── 用法 ──"
     ": [参数...]"
     "── 说明 ──"
     "不执行任何操作，返回状态 0（shell 的 no-op）。")
   'test
   '("test"
     "── 用法 ──"
     "test 表达式"
     "── 说明 ──"
     "求值文件/字符串/数值比较等 test 谓词表达式。")
   (string->symbol "[")
   '("["
     "── 用法 ──"
     "[ 表达式 ]"
     "── 说明 ──"
     "test 的括号形式；最后一个参数必须是 ]。")
   'source
   '("source"
     "── 用法 ──"
     "source FILE"
     "── 说明 ──"
     "在当前 shell 会话中执行 FILE，文件里的配置变更写回当前 config-env。")
   (string->symbol ".")
   '("."
     "── 用法 ──"
     ". FILE"
     "── 说明 ──"
     "source 的短形式：在当前 shell 会话中执行 FILE。")
   'eval
   '("eval"
     "── 用法 ──"
     "eval ARGS..."
     "── 说明 ──"
     "把参数连接成 shell source，再在当前会话中执行。")
   'set
   '("set"
     "── 用法 ──"
     "set [参数...]"
     "── 说明 ──"
     "设置或查看位置参数。")
   'shift
   '("shift"
     "── 用法 ──"
     "shift [n]"
     "── 说明 ──"
     "丢弃前 n 个位置参数（默认 1）。")
   'break
   '("break"
     "── 用法 ──"
     "break [n]"
     "── 说明 ──"
     "跳出 n 层循环。")
   'continue
   '("continue"
     "── 用法 ──"
     "continue [n]"
     "── 说明 ──"
     "继续 n 层循环的下一轮。")
   'return
   '("return"
     "── 用法 ──"
     "return [状态码]"
     "── 说明 ──"
     "从 shell 函数返回，默认使用当前状态。")
   'exit
   '("exit"
     "── 用法 ──"
     "exit [状态码]"
     "── 说明 ──"
     "退出 magicsh 会话；状态码默认当前 $?。")
   'exec
   '("exec"
     "── 用法 ──"
     "exec [CMD [ARG...]]"
     "── 说明 ──"
     "无命令时持久化当前 fd 重定向；有命令时用 CMD 替换当前 shell 进程镜像。")
   'command
   '("command"
     "── 用法 ──"
     "command [-p] [-v|-V] [CMD [ARG...]]"
     "── 说明 ──"
     "绕过 shell function 执行命令，或报告命令解析位置/类型。")
   'read
   '("read"
     "── 用法 ──"
     "read [-r] [VAR...]"
     "── 说明 ──"
     "从标准输入读取一行，按 IFS 切分并赋值给变量；-r 禁止反斜杠转义。")
   'getopts
   '("getopts"
     "── 用法 ──"
     "getopts OPTSTRING VAR [ARG...]"
     "── 说明 ──"
     "解析位置参数或显式 ARG 中的短选项，更新 VAR、OPTARG、OPTIND。")
   'umask
   '("umask"
     "── 用法 ──"
     "umask [-S] [MODE]"
     "── 说明 ──"
     "查看或设置文件创建掩码（八进制或符号模式），影响重定向/外部进程文件权限。")
   'readonly
   '("readonly"
     "── 用法 ──"
     "readonly [NAME[=VALUE]...]"
     "── 说明 ──"
     "查看或标记只读变量；只读变量存入 config metadata 并随快照保存。")
   'times
   '("times"
     "── 用法 ──"
     "times"
     "── 说明 ──"
     "输出 shell/子进程耗时格式的两行统计。")
   'hash
   '("hash"
     "── 用法 ──"
     "hash [-r] [NAME...]"
     "── 说明 ──"
     "记录或查看命令 PATH 查找结果；-r 清空缓存。")
   'printf
   '("printf"
     "── 用法 ──"
     "printf FORMAT [ARG...]"
     "── 说明 ──"
     "按 printf 格式输出文本，支持常用数值/字符串/转义/宽精度与格式复用。")
   'trap
   '("trap"
     "── 用法 ──"
     "trap [ACTION] COND... | trap -l | trap -p"
     "── 说明 ──"
     "查看或设置信号/EXIT trap；脚本自然结束、errexit 或显式 exit 时执行 EXIT trap。")
   'alias
   '("alias"
     "── 用法 ──"
     "alias [NAME[=VALUE]...]"
     "── 说明 ──"
     "查看或定义 shell alias；普通 simple-command alias 在命令执行前展开。")
   'unalias
   '("unalias"
     "── 用法 ──"
     "unalias [-a] NAME..."
     "── 说明 ──"
     "删除 alias；-a 清空全部 alias。")
   'help
   '("help"
     "── 用法 ──"
     "help"
     "── 说明 ──"
     "打印内建命令概览。")
   'jobs
   '("jobs"
     "── 用法 ──"
     "jobs"
     "── 说明 ──"
     "列出当前会话的后台作业。")
   'fg
   '("fg"
     "── 用法 ──"
     "fg [%作业]"
     "── 说明 ──"
     "把后台作业放到前台继续运行。")
   'bg
   '("bg"
     "── 用法 ──"
     "bg [%作业]"
     "── 说明 ──"
     "让已停止的后台作业继续运行。")
   'wait
   '("wait"
     "── 用法 ──"
     "wait [作业或 PID...]"
     "── 说明 ──"
     "等待后台作业结束并返回其状态。")
   'kill
   '("kill"
     "── 用法 ──"
     "kill [-信号] PID|%作业 ..."
     "── 说明 ──"
     "向进程或作业发送信号。")))

(define (builtin-doc-lines id)
  (hash-ref builtin-docs id
            (list (symbol->string id)
                  "── 类型 ──"
                  "builtin"
                  "── 说明 ──"
                  "（没有这个内建命令的详细文档）")))

;; ── local definitions ─────────────────────────────────────────────────

(define (pretty-lines form)
  (string-split (string-trim (pretty-format form)) "\n" #:trim? #f))

(define (sh-def-doc-lines src)
  (define name (sh-def-source-name src))
  (define params (sh-def-source-params src))
  (define body (sh-def-source-body src))
  (define sig
    (format "(define-sh (~a~a)"
            name
            (apply string-append
                   (for/list ([p (in-list params)])
                     (format " ~a" (param-decl-display p))))))
  (append
   (list (symbol->string name)
         "── 类型 ──"
         "sh-def（repl 命令定义）"
         "── 签名 ──"
         (string-append sig ")"))
   (if (null? body)
       '()
       (cons "── 定义 ──"
             (append* (for/list ([f (in-list body)])
                        (pretty-lines f)))))))

(define (shell-function-doc-lines spec)
  (define body (shell-function-source-body (command-spec-payload spec)))
  (append
   (list (format "~a" (command-spec-name spec))
         "── 类型 ──"
         "shell-function（shell 语法函数）"
         "── 定义 ──")
   (string-split (stage-command->display body) "\n" #:trim? #f)))

(define (alias-doc-lines spec)
  (define target (command-spec-payload spec))
  (list (format "~a" (command-spec-name spec))
        "── 类型 ──"
        "alias"
        "── 目标 ──"
        (format "~s" target)))

(define (composition-doc-lines spec)
  (list (format "~a" (command-spec-name spec))
        "── 类型 ──"
        "composition"
        "── 组合描述 ──"
        (format "~s" (command-spec-payload spec))))

(define (command-spec-local-lines spec)
  (case (command-spec-kind spec)
    [(builtin) (builtin-doc-lines (command-spec-payload spec))]
    [(sh-def) (sh-def-doc-lines (command-spec-payload spec))]
    [(shell-function) (shell-function-doc-lines spec)]
    [(alias) (alias-doc-lines spec)]
    [(composition) (composition-doc-lines spec)]
    [else #f]))

;; ── small static docs for built-in s-expression API ───────────────────

(define repl-builtin-docs
  (hash
   "sh-cmd"
   '("sh-cmd"
     "── 签名 ──"
     "(sh-cmd program arg ...)"
     "── 说明 ──"
     "构造一个执行命令的 sh-comp 值；本身不立即运行。")
   "sh-seq"
   '("sh-seq"
     "── 签名 ──"
     "(sh-seq comp ...)"
     "── 说明 ──"
     "按顺序组合多个 sh-comp，前一个完成后执行下一个。")
   "sh-pipe"
   '("sh-pipe"
     "── 签名 ──"
     "(sh-pipe comp ...)"
     "── 说明 ──"
     "把多个 sh-comp 用管道连接。")
   "sh-run"
   '("sh-run"
     "── 签名 ──"
     "(sh-run comp)"
     "── 说明 ──"
     "显式执行一个 sh-comp，并通过 session hook 回写 config/runtime。")
   "shell-parse"
   '("shell-parse"
     "── 签名 ──"
     "(shell-parse source arg ...)"
     "── 说明 ──"
     "把 shell 源码解析成 lazy sh-comp；额外的 arg 按 ~a 占位顺序替换。"
     "不读取 config-env/runtime-env；未实现的语法在解析阶段失败。")
   "shell-parse-ast"
   '("shell-parse-ast"
     "── 签名 ──"
     "(shell-parse-ast source)"
     "── 说明 ──"
     "把 shell 源码解析成 AST；不读取环境。")
   "define-sh"
   '("define-sh"
     "── 签名 ──"
     "(define-sh (name param ...) body ...)"
     "── 说明 ──"
     "定义 repl 侧命令（写入 config-env.command-defs），返回可调用的定义值（sh-def-value）并绑定 repl 名字。"
     "把返回值直接传给 bind-shell-command 即可暴露为 shell 名字，不需要手写符号。"
     "参数可声明为 (name type #:aliases (...) #:default ...)：默认是可位置无关的选项参数，"
     "按 (选项 . 参数) 成对解析，- 前缀可省略；也支持 flag/enum/list 类型和 #:positional? 位置参数。")
   "bind-shell-command"
   '("bind-shell-command"
     "── 签名 ──"
     "(bind-shell-command \"shell-name\" def-value)"
     "── 说明 ──"
     "把 shell 字符串名字绑定到 define-sh 返回的定义值。")))

(define (repl-builtin-doc-lines name)
  (hash-ref repl-builtin-docs name #f))
