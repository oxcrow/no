import nox/base

type
    TokenKind* = enum
        tkInvalid = 0
        tkComment
        tkNewline
        tkSpace
        tkTab

        tkDef
        tkLet

        tkSemicolon
        tkColon
        tkComma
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

