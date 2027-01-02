import std/terminal
import std/cmdline

import nox/base

proc usage() =
    proc ansiColor(code: ForegroundColor): string =
        ansiForegroundColorCode(code)
    proc command(command: string, message: string): string =
        "    " & ansiColor(fgGreen) & command & ansiColor(fgDefault) & message

    writeLine(stderr, "Usage: no command options* path/to/source arguments*")
    writeLine(stderr, "")
    writeLine(stderr, "No: A language for the workers of the world.")
    writeLine(stderr, "")
    writeLine(stderr, "command:")
    writeLine(stderr, command("compile  c  ", "Compile code to an executable."))
    writeLine(stderr, command("tool     t  ", "Execute compiler tool."))
    writeLine(stderr, command("help     h  ", "Display help."))
    writeLine(stderr, "")
    writeLine(stderr, command("Hint: ", "$ no help <command>."))
    writeLine(stderr, "")

    writeLine(stderr, bye())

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

proc compileModule(path: string) = discard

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
