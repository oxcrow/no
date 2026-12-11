import std/[strutils]
import nox/[base, ast]

type Parser = object
    code*: Span[char]
    currToken*: Token
    lineIdx*: int
    charIdx*: int
    tokIdx*: int
    #
    cst*: seq[Token]
    ast*: seq[Node]

proc isdel*(c: char): bool =
    not isAlphaNumeric(c)

proc lexWord*(code: Span[char], charIdx: int, lineIdx: int):
    (TokenKind, array[2, int], int) =
    let a = code.getOrDefault(charIdx+0, ' ')
    let b = code.getOrDefault(charIdx+1, ' ')
    let c = code.getOrDefault(charIdx+2, ' ')
    let d = code.getOrDefault(charIdx+3, ' ')
    let e = code.getOrDefault(charIdx+4, ' ')

    let s1 = [charIdx, charIdx+1]
    let s2 = [charIdx, charIdx+2]
    let s3 = [charIdx, charIdx+3]

    var k = TokenKind.tkInvalid
    var s = s1
    var l = lineIdx

    case a:
    of ' ', '\t':
        k = tkWhitespace
    of '\n':
        k = tkNewline
    # Carraige returns suck. We won't allow them.
    of '\r':
        k = tkInvalid
    of 'f':
        if a == 'f' and b == 'n' and isdel(c):
            k = tkFunction
            s = s2
    of 'o':
        if a == 'o' and b == 'm' and c == 'i' and d == 't' and isdel(e):
            var endIdx = code.len()
            for i, x in code[charIdx..<code.len()]:
                if x == '}':
                    if code[charIdx + i-1] == '*':
                        endIdx = charIdx+i+1
                        break
                elif x == '\n':
                    inc l
            k = tkOmit
            s[1] = endIdx
    of 'p':
        if a == 'p' and b == 'u' and c == 'b' and isdel(d):
            k = tkPublic
            s = s3

    of ';':
        k = tkSemicolon
    of '+':
        k = tkPlus
    of '-':
        k = tkMinus
    of '*':
        k = tkStar
    of '/':
        if a == '/' and b == '/':
            var endIdx = code.len()
            for i, x in code[charIdx..<code.len()]:
                if x == '\n':
                    endIdx = charIdx+i
                    break
            k = tkComment
            s[1] = endIdx
        else:
            k = tkSlash
    of '=':
        if a == '=' and b == '=':
            k = tkEqEq
            s = s2
        else:
            k = tkEq
    of '(':
        k = tkLParen
    of ')':
        k = tkRParen
    of '{':
        k = tkLBrace
    of '}':
        k = tkRBrace
    of '[':
        k = tkLBrack
    of ']':
        k = tkRBrack
    of '_':
        k = tkName

    else:
        discard

    if k == tkInvalid:
        if isAlphaAscii(a) or a == '_':
            var endIdx = code.len()
            for i, x in code[charIdx..<code.len()]:
                if not (isAlphaNumeric(x) or x == '_'):
                    endIdx = charIdx+i
                    break
            k = tkName
            s[1] = endIdx
        elif isDigit(a):
            var endIdx = code.len()
            for i, x in code[charIdx..<code.len()]:
                if not (isDigit(x) or x == '_'):
                    endIdx = charIdx+i
                    break
            k = tkInt
            s[1] = endIdx

    (k, s, l)


proc isEof*(p: Parser): bool =
    p.charIdx >= p.code.len()

proc currKind*(p: Parser): TokenKind =
    p.currToken.kind

proc peekKind*(p: Parser): TokenKind =
    p.currToken.kind

proc lexWord*(p: var Parser) =
    if p.isEof():
        p.currToken = Token(kind: tkEOF)
        return
    if p.code[p.charIdx] == '\n': p.lineIdx += 1

    let (k, s, l) = lexWord(p.code, p.charIdx, p.lineIdx)

    p.currToken = Token(
        kind: k, width: u32(s[1]-s[0])
    )
    p.cst.add(p.currToken)
    p.charIdx = s[1]
    p.lineIdx = l
    inc p.tokIdx

proc skipWord*(p: var Parser, k: TokenKind) =
    if p.currKind() == k:
        p.lexWord()

proc maybe*(p: var Parser, k: TokenKind): (Token, bool) =
    let oldToken = p.currToken
    var found = false
    if p.currKind() == k:
        p.lexWord()
        found = true
    # Skip the useless tokens
    while (
        case p.currKind():
        of tkWhitespace, tkNewline:
            if not p.isEof():
                true
            else:
                false
        else:
            false
    ):
        p.lexWord()
    (oldToken, found)

proc consume*(p: var Parser, k: TokenKind): (Token, bool) =
    let (oldToken, found) = p.maybe(k)
    if not found:
        (Token(kind: tkInvalid, width: oldToken.width), false)
    else:
        (oldToken, found)

proc parseList*(p: var Parser, k: TokenKind, lineIdx: int): int =
    let headIdx = p.ast.len()
    p.ast.add(Node(
        selfIdx: p.ast.len().u32,
        tokIdx: p.tokIdx.u32,
        kind: k
    ))
    p.lexWord()

    var prevIdx = 0
    var level = 1

    while isNothing(p.currKind()) or
        (case p.currKind():
            of tkFunction, tkName, tkInt: true
            of tkPlus, tkMinus, tkStar, tkSlash: true
            else: false) or
        isList(p.currKind()):
        case p.currKind():
        of tkWhitespace, tkNewline, tkComment, tkOmit:
            p.lexWord()
        of tkLParen, tkLBrack, tkLBrace:
            let nextIdx = p.parseList(p.currKind(), p.lineIdx)
            p.ast[prevIdx].nextIdx = nextIdx.u32
            prevIdx = nextIdx
        of tkRParen, tkRBrack, tkRBrace:
            quit("parse-list-wut")
        else:
            p.ast[prevIdx].nextIdx = p.ast.len().u32
            prevIdx = p.ast.len()
            p.ast.add(Node(
                selfIdx: p.ast.len().u32,
                tokIdx: p.tokIdx.u32,
                kind: p.currKind(),
            ))
            p.lexWord()

    if p.currKind() == closedByGroup(k):
        p.ast.add(Node(
            selfIdx: p.ast.len().u32,
            tokIdx: p.tokIdx.u32,
            kind: p.currKind()
        ))
        p.lexWord()
    else:
        quit("parse-list-mismatch-group")

    headIdx


proc parseFile*(code: Span[char]): (seq[Token], seq[Node]) =
    # Initialize the parser state before we start
    var p = Parser(
        code: code, lineIdx: 0, charIdx: 0, cst: @[], ast: @[],
    )
    p.ast.add(Node())
    p.lexWord()

    proc dumpTokens() =
        while not p.isEof():
            let tokenCharIdx = p.charIdx-p.currToken.width.int
            echo fmt"Line: {p.lineIdx+1:>5}, Kind: {p.currKind():>12}, Text: {code[tokenCharIdx]:>1}"
            p.lexWord()
    proc dumpCst() =
        var lineIdx = 1
        var charIdx = 0
        for t in p.cst:
            echo fmt"Line: {lineIdx:>5}, Kind: {t.kind:>12}, Width: {t.width:>5}, Text: {code[charIdx]:>1}"
            if t.kind == tkNewline:
                inc lineIdx
            elif t.kind == tkOmit:
                for c in p.code[charIdx..<(charIdx+t.width.int)]:
                    if c == '\n':
                        inc lineIdx
            charIdx += t.width.int
    proc dumpAst() =
        for n in p.ast:
            echo fmt"Line: {0:>5}, Kind: {n.kind:>12}, TokIdx: {n.tokIdx:>5}, SelfIdx: {n.selfIdx:>5}, NextIdx: {n.nextIdx:>5}"

    var prevIdx = 0 # The previous entity linked in this scope

    while isNothing(p.currKind()) or isEntity(p.currKind()):
        case p.currKind():
        of tkWhitespace, tkNewline, tkOmit:
            p.lexWord()
        of tkLParen:
            let nextIdx = p.parseList(tkLParen, p.lineIdx)
            p.ast[prevIdx].nextIdx = nextIdx.u32
            prevIdx = nextIdx
        else:
            break

    p.ast[0] = Node() # Reset the head

    dumpAst()
    for n in p.ast.iterFuncsInFile(p.cst):
        echo "+"
        for s in n.iterStmts(p.ast, p.cst):
            echo s

    (p.cst, p.ast)
