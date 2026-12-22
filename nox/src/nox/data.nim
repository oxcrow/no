import std/tables

import base
import ast

proc storeNames*(sym: var Table[Name, u32], nst: var Nst, code: Span[char]) =
    var charIdx = 0
    var tokIdx = 0
    for n in nst.ast[1..^1]:
        if n.kind == tkName:
            echo(charIdx, " ", charIdx+nst.cst[n.tokIdx].width.int)
            charIdx += nst.cst[n.tokIdx].width.int
        else:
            for i in tokIdx..<(n.tokIdx.int):
                charIdx += nst.cst[i].width.int
        inc tokIdx
