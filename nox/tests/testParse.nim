import std/unittest

import nox/[base, parse]

suite "parse code to red/green ast":
    test "simple lisp expr to return 0":
        let (cst, ast) = parseFile("(* 0 1)".toSpan())
        check(cst.len() == 5+2) # 5 atoms + 2 spaces
        check(ast.len() == 6)
