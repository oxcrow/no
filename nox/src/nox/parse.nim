import std/[strutils]
import nox/[base, ast]

type Parser = object
    code: Span[char]
    currToken: Token
    lineIdx: int
    charIdx: int

proc isdel(c: char): bool =
    not isAlphaNumeric(c)

proc lexWord(code: Span[char], charIdx: int, lineIdx: int): (TokenKind, array[2, int]) =
    let a = code.getOrDefault(charIdx+0, ' ')
    let b = code.getOrDefault(charIdx+1, ' ')
    let c = code.getOrDefault(charIdx+2, ' ')
    let d = code.getOrDefault(charIdx+3, ' ')

    let s1 = [charIdx, charIdx+1]
    let s2 = [charIdx, charIdx+2]
    let s3 = [charIdx, charIdx+3]

    var k = TokenKind.tkInvalid
    var s = s1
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
    of 'p':
        if a == 'p' and b == 'u' and c == 'b' and isdel(d):
            k = tkPublic
            s = s3

    of ';':
        k = tkSemicolon
    of '(':
        k = tkLParen
    of ')':
        k = tkRParen
    of '{':
        k = tkLBrace
    of '}':
        k = tkRBrace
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

    (k, s)


proc isEof(p: Parser): bool =
    p.charIdx >= p.code.len()

proc currKind(p: Parser): TokenKind =
    p.currToken.kind

proc peekKind(p: Parser): TokenKind =
    p.currToken.kind

proc lexWord(p: var Parser) =
    if p.isEof(): return
    if p.code[p.charIdx] == '\n': p.lineIdx += 1

    let (k, s) = lexWord(p.code, p.charIdx, p.lineIdx)

    if k != tkInvalid:
        p.currToken = Token(
            kind: k, width: u32(s[1]-s[0])
        )
        p.charIdx = s[1]

proc skipWord(p: var Parser, k: TokenKind) =
    if p.currKind() == k:
        p.lexWord()

proc maybe(p: var Parser, k: TokenKind): (Token, bool) =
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

proc consume(p: var Parser, k: TokenKind): (Token, bool) =
    let (oldToken, found) = p.maybe(k)
    if not found:
        (Token(kind: tkInvalid, width: oldToken.width), false)
    else:
        (oldToken, found)

proc isEnty(k: TokenKind): bool =
    case k:
        of tkPublic, tkFunction: true
        else: false

proc parseFile*(node: Span[char]): int =
    # Initialize the parser state before we start
    var p = Parser(code: node, lineIdx: 0, charIdx: 0)
    p.lexWord()

    while isEnty(p.currKind()):
        let pubToken = p.maybe(tkPublic)
        case p.currKind():
        of tkFunction:
            let funcToken = p.consume(tkFunction)
            let nameToken = p.consume(tkName)
            let lparenToken = p.consume(tkLParen)
            let rparenToken = p.consume(tkRParen)
            let typeToken = p.consume(tkName)
            let lbraceToken = p.consume(tkLBrace)
            let exprToken = p.consume(tkInt)
            let rbraceToken = p.consume(tkRBrace)

            echo(funcToken[0].width)
            echo(nameToken[0].width)
            echo(typeToken[0].width)
            echo(exprToken[0].width)

        else:
            echo(p.currToken, " <<< Unknown")
        p.lexWord()

    discard
    0
