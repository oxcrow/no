import nox/base

type
    TokenKind* = enum
        tkInvalid = 0
        tkWhitespace
        tkNewline
        tkComment

        tkFunction
        tkOmit
        tkPublic

        tkSemicolon
        tkPlus
        tkMinus
        tkStar
        tkSlash
        tkEqEq
        tkEq

        tkLParen
        tkRParen
        tkLBrace
        tkRBrace
        tkLBrack
        tkRBrack

        tkName
        tkInt

        tkEOF

type
    Token* = object
        width*: u32
        kind*: TokenKind

type
    Node* = object
        # What is the index of this node in the AST?
        selfIdx*: u32
        # What is the index of a sibling to this node in the AST?
        nextIdx*: u32
        # What is the index of the token in the CST? (Not AST)
        tokIdx*: u32
        # What data is stored in the AST node?
        lhsIdx*: u32
        # What kind of node is this?
        kind*: TokenKind

type
    Nst* = object
        cst*: seq[Token]
        ast*: seq[Node]

proc isNothing*(k: TokenKind): bool =
    case k:
        of tkWhitespace, tkNewline, tkOmit: true
        else: false

proc isEntity*(k: TokenKind): bool =
    case k:
        of tkFunction, tkLParen: true
        else: false

proc isStmt*(k: TokenKind): bool =
    case k:
        of tkFunction, tkName, tkInt: true
        else: false

proc isList*(k: TokenKind): bool =
    case k:
        of tkLParen, tkLBrack, tkLBrace: true
        else: false

proc isListEnd*(k: TokenKind): bool =
    case k:
        of tkRParen, tkRBrack, tkRBrace: true
        else: false

proc closedByGroup*(k: TokenKind): TokenKind =
    case k:
    of tkLParen: tkRParen
    of tkLBrack: tkRBrack
    of tkLBrace: tkRBrace
    else: quit(1)

iterator iterList*(n: Node, ast: seq[Node], cst: seq[Token]): Node =
    if n.kind.isList():
        var nextIdx = n.selfIdx+1
        while nextIdx != 0 and not ast[nextIdx].kind.isListEnd():
            let headIdx = nextIdx
            nextIdx = ast[nextIdx].nextIdx
            yield ast[headIdx]

proc atIdx*(n: Node, ast: seq[Node], cst: seq[Token], i: int): Node =
    var countIdx = 0
    for x in n.iterList(ast, cst):
        if countIdx == i:
            result = x
            break
        inc countIdx

iterator iterFuncsInFile*(ast: seq[Node], cst: seq[Token]): Node =
    var nextIdx = 1
    while nextIdx < ast.len() and nextIdx != 0:
        if ast[nextIdx].kind == tkFunction:
            let headIdx = nextIdx-1
            nextIdx = ast[nextIdx-1].nextIdx.int
            yield ast[headIdx]
        else:
            inc nextIdx

iterator iterStmts*(n: Node, ast: seq[Node], cst: seq[Token]): Node =
    let brace = n.atIdx(ast, cst, 4)
    if brace.kind.isList():
        for s in brace.iterList(ast, cst):
            yield s
