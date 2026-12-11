import nox/base

type
    TokenKind* = enum
        tkInvalid = 0
        tkWhitespace
        tkNewline

        tkFunction
        tkPublic

        tkSemicolon

        tkLParen
        tkRParen
        tkLBrace
        tkRBrace

        tkName
        tkInt

type
    Token* = object
        width*: u32
        kind*: TokenKind
