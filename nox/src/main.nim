##
##  No: A language for the workers of the world.
##
##  We intend to create a memory safe systems programming language that is
##  simple to learn, pleasant to use, and reliable beyond all measure.
##
##  The language is called No, because it is a rejection of the status quo
##  of programming languge design, that exists in our broken world today.
##  It seems infeasible to update older languages to be more ergonomic,
##  thus developing a new languge seems like the only solution.
##
##  Primarily, we're irritated by,
##  1. Slow compile times that make it impossible for developers to iterate on
##     their design -- Even with optimizations disabled, industrial compiler
##     backends spend an eternity compiling code. That would obviously not be
##     an issue if we were building an optimized relase binary, but it is an
##     annoying hurdle to the developer, if the development builds are also
##     slow.
##
##     While compilation to machine code is a known slow bottleneck, a less
##     discussed issue is with the linking step. Most developers never speak
##     of the immense time required to link an executable binary.
##
##     Thus both compilation and linking steps harm developer productivity.
##
##     Proposed solution (for development builds):
##     - It should be possible to run our code in a fast interpreted mode.
##       Similar to how Python, Javascript, etc. run.
##     - It should be possible to do dynamic dispatch instead of static.
##       Similar to how Swift, Go, pass vtables.
##     Pros:
##     - Instantaneous edit-build-test cycle (expected latency < 0.300 secs)
##     - Improved debugging capabilities as the code runs in an interpreter.
##     - Improved static and dynamic analysis of the code.
##     Cons:
##     - The code would run slow during development (still faster than Python).
##     - We'd need to use libffi to call C libraries (slightly complex).
##
##     Proposed solution (for release builds):
##     - Use LLVM (or QBE) to build an optimized release binary.
##     - Use MUSL libc to build portable static binaries.
##     - Monomorphise dynamic dispatches to static.
##
##  2. Incremental compilation becomes impossible if everything is mutually
##     recursive by default -- In most languages one function can call any
##     other function in existence. This introduces insanely complex cyclic
##     dependencies. Making it nigh impossible to determine easily, what
##     must be recompiled, if something changes in any file.
##
##     This is worsened far more by the introduction of generics, and compile
##     time metaprogramming, that can execute code in out of order fashion.
##
##     Many would oppose, saying that it's possible to determine cycles in such
##     cyclic dependency cases, but doing so requires maintaining a complex
##     graph datastructure in memory. Even then, it is slow. So, for the sake
##     of our own sanity, we consider it impossible, and choose a simpler path.
##
##     We don't have time for complexity. We want lightning fast recompilations.
##
##     And that is only possible when we enforce Direct Acyclic Graph (DAG)
##     based dependencies, and don't waste time chasing cyclic depedency
##     graphs to determine what must be recompiled, after any modification.
##
##     Proposed solution:
##     - Modules, files, functions, everything must be acyclic, by default.
##     - When recursive dependency is necessary, we mark it, explicitly.
##     Pros:
##     - We can parse, typecheck, compile code in a single pass.
##     - Incremental recompilation becomes instantaneous.
##     - We can compile faster than Go and C. (seriously)
##     - Understanding the code becomes easy.
##     Cons:
##     - Users have to write code in a top-to-bottom fashion.
##     - Refactoring may require some extra effort.
##
##  3. Bloated tools (LSPs) that consume Gigabytes of RAM -- Need we say more?
##

import std/[memfiles, cmdline, os, tables]

import nox/[base, parse, data]

proc usage() =
    proc command(command: string, message: string): string =
        "    " & ansiColor(fgGreen) & command & ansiColor(fgDefault) & message

    writeLine(stderr, "Usage: no command options* source arguments*")
    writeLine(stderr, "")
    writeLine(stderr, "No: A language for the workers of the world.")
    writeLine(stderr, "")
    writeLine(stderr, "command:")
    writeLine(stderr, command("compile  c  ", "Compile code to an executable."))
    writeLine(stderr, command("run      r  ", "Execute code in interpreter."))
    writeLine(stderr, command("tool     t  ", "Execute compiler tool."))
    writeLine(stderr, command("help     h  ", "Display help."))
    writeLine(stderr, "")
    writeLine(stderr, command("Hint: ", "Run $ no help <command>."))
    writeLine(stderr, "")

    writeLine(stderr, goodbye())

type
    Command = enum
        Compile = "compile"
        Run = "run"
        Tool = "tool"
        Help = "help"

    Args = object
        case command*: Command
        of Compile, Run:
            path*: string
        of Tool, Help:
            name*: string

proc parseArgs(): Args =
    let params = commandLineParams()

    if params.len() == 0:
        usage()
        quit(0)
    else:
        let command = params[0]
        case command
        of "compile", "c":
            if params.len() > 1:
                let a = Args(command: Compile, path: params[1])
                return a
            else:
                quit(0)
        of "run", "r":
            if params.len() > 1:
                let a = Args(command: Run, path: params[1])
                return a
            else:
                quit(0)
        else:
            usage()
            quit(0)

proc compileModule(path: string) =
    # mmap will crash if file is empty, so we avoid that
    if getFileSize(path) == 0:
        return
    # mmap the root file, so we don't waste time copying it to memory
    var file = memfiles.open(path, mode = fmRead)
    defer: file.close()
    # Get the code by casting the raw bytes to a char array
    let code = Span[char](
        data: cast[ptr UncheckedArray[char]](file.mem),
        len: file.size-1
    )

    # Parse all files in module and intern their strings
    let (nst, sym) = block:
        var nst = parseFile(code)
        var sym = initTable[Name, u32]()
        storeNames(sym, nst, code)
        (nst, sym)

    discard nst

proc main() =
    # Parse command line args and execute command
    let a = parseArgs()

    case a.command
    of Compile:
        compileModule(a.path)
    else:
        quit(0)

when isMainModule:
    main()
