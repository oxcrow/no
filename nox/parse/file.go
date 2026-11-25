package parse

import (
	. "no/core"
	. "no/data"
)

const echo = false

// Ambiguities we should be aware of?
// Nothing. We do not depend on whitespace (newlines). They suck.
// We shall thus design the grammar to work without semicolons, using lookahead tokens.
// But there are somethings we can do to avoid looking ahead indefinitely forever.
//
// Case: Expr that span multiple lines.
//
//	x = x + 1
//	-1
//
// We assume that anything we can parse as expr, will be parsed as expr.
// It doesn't matter that -1 is on a separate line. It should be parsed as, `x = x + 1 - 1`
//
// Case: Expr that terminates based on grammar
//
//	x = x + 1
//	y = -1
//
// We assume that `x + 1 y` can not be a valid expr, thus `y = -1` is a seperate stmt.
//
// Case: Struct init across lines
//
//	x = Node
//	{
//	}
//
// We don't know for sure if the {} is intended to be a block of scope, or struct.
// While it is not ambiguous, we have to lookahead many tokens to parse it.
// It might be safer/faster if we add a dot '.' at the end of Node.
//
//	x = Node.{}
//
// Now we can parse it immediately as a struct initialization.
// Same rule applies to tuples, also.

func ParseFile(filePath string) (Ast, string) {
	code := ReadFile(filePath)

	guessNumNodes := guessNumNodes(len(code))
	p := Parser{
		State: ParserState{
			CharIdx: 0,
			LineIdx: 0,
		},
		Code: code,
		Ast: Ast{
			Nodes: make([]Node, 0, guessNumNodes),
			Extra: Arena{
				Buffer: make([]byte, guessNumNodes*5),
				Offset: 0,
			},
			File: filePath,
		},
	}
	// It is difficult to say whether we allocated something in arena,
	// if thet first index returned is zero. It'd be better if we
	// inserted data in non-zero indices, such as 8, 16, etc.
	// So, we add a dummy alloc at zero index.
	p.Ast.Extra.Alloc(0)

	// Initialize the parser state by running it twice.
	p.LexWord()
	p.LexWord()

	hasMod, modNode := func() (bool, Node) {
		if p.CurrKind() == TOKEN_MOD {
			modToken := p.Consume(TOKEN_MOD, 0)
			whatNode := func() Node {
				n := Node{}
				switch p.CurrKind() {
				case TOKEN_XNAME:
					n = ParseName(&p)
				case TOKEN_DOT:
					Die(Todo("parse-mod-path"))
				default:
					Die(Todo("parse-mod"))
				}
				return n
			}()
			p.Maybe(TOKEN_SEMICOLON)
			modNode := Node{
				CharIdx: uint16(modToken.Span[0]),
				Kind:    NODE_MOD,
			}
			Ignore(whatNode)
			return true, modNode
		}
		return false, Node{}
	}()

	ParseEntityList(&p, IsEntity)

	if echo {
		for _, n := range p.Ast.Nodes {
			Dbg(p.NodeToString(n))
		}
	}

	Ignore(hasMod, modNode)
	return p.Ast, code
}

func ParseEntityList(p *Parser, e func(TokenKind) bool) Node {
	listEntyNode := Node{}
	n := Node{}
	for e(p.CurrKind()) {
		hasPub := p.Exists(TOKEN_PUB)
		switch p.CurrKind() {
		case TOKEN_FUNCTION:
			funcNode := p.Ast.NewNode(NODE_FUNCTION)
			p.Consume(TOKEN_FUNCTION, 0)
			nameNode := ParseName(p)
			p.Consume(TOKEN_LPAREN, 0)
			listVarNode := Node{}
			for p.CurrKind() != TOKEN_RPAREN {
				varNode := p.Ast.NewNode(NODE_VARIABLE)
				// Parse variable name and type
				varNameNode := ParseName(p)
				varTypeNode := ParseType(p)
				// Store variable node in extra
				varBody := VarBody{
					NameIdx: varNameNode.SelfIdx,
					TypeIdx: varTypeNode.SelfIdx,
				}
				varNode.LhsIdx = uint32(p.Ast.Extra.Alloc(varBody))
				varNode.CharIdx = varNameNode.CharIdx
				varNode = p.Ast.UpdateNode(varNode)
				// Link one variable to the next
				listVarNode = p.LinkNode(listVarNode, varNode)
				if p.CurrKind() != TOKEN_RPAREN {
					p.Consume(TOKEN_COMMA, 0)
				}
			}
			p.Consume(TOKEN_RPAREN, 0)
			retTypeNode := ParseRetType(p)
			blockNode := ParseBlock(p)
			// Create the function node
			funcBody := FunBody{
				NameIdx:  nameNode.SelfIdx,
				TypeIdx:  retTypeNode.SelfIdx,
				HasPub:   hasPub,
				BlockIdx: blockNode.SelfIdx,
			}
			funcNode.LhsIdx = uint32(p.Ast.Extra.Alloc(funcBody))
			funcNode.CharIdx = nameNode.CharIdx
			funcNode.SetFlag(NODE_HAS_EXTRA)
			funcNode = p.Ast.UpdateNode(funcNode)
			// Link one entity to the next
			listEntyNode = p.LinkNode(listEntyNode, funcNode)
		case TOKEN_STRUCT:
			p.Consume(TOKEN_STRUCT, 0)
			nameNode := ParseName(p)
			p.Consume(TOKEN_LBRACE, 0)
			// Parse member variables inside structs
			for p.CurrKind() != TOKEN_FUNCTION && p.CurrKind() != TOKEN_RBRACE {
				hasPub := p.Exists(TOKEN_PUB)
				varNameNode := ParseName(p)
				varTypeNode := ParseType(p)
				if p.CurrKind() != TOKEN_FUNCTION && p.CurrKind() != TOKEN_RBRACE {
					p.Consume(TOKEN_COMMA, 0)
				}
				Ignore(hasPub, varNameNode, varTypeNode)
			}
			// Parse functions and structs inside structs
			for p.CurrKind() != TOKEN_RBRACE {
				hasPub := p.Exists(TOKEN_PUB)
				ParseEntityList(p, IsEntityStruct)
				if !IsEntityStruct(p.CurrKind()) && p.CurrKind() != TOKEN_RBRACE {
					Die(p.Hecc(EStructInStruct))
				}
				Ignore(hasPub)
			}
			p.Consume(TOKEN_RBRACE, 0)
			Ignore(nameNode)
		default:
			Die(Todo("parse-entity"))
		}
		Ignore(hasPub)
		if !n.Kind.IsValid() {
			n = listEntyNode
		}
	}
	return n
}

func ParseRetType(p *Parser) Node {
	n := Node{}
	switch p.CurrKind() {
	case TOKEN_LBRACE:
		n.CharIdx = uint16(p.CurrToken().Span[0])
		n.Kind = NODE_UNIT
		n = p.Ast.AddNode(n)
	default:
		n = ParseType(p)
	}
	return n
}

func ParseType(p *Parser) Node {
	n := Node{}
	switch p.CurrKind() {
	case TOKEN_XNAME:
		n = ParseName(p)
	default:
		Die(Todo("parse-type"))
	}
	return n
}

func ParseBlock(p *Parser) Node {
	n := Node{}

	lbraceToken := p.Consume(TOKEN_LBRACE, 0)
	s := ParseStmtList(p, InStmt)
	p.Consume(TOKEN_RBRACE, 0)

	blockBody := BlockBody{
		StmtList: s.SelfIdx,
	}
	n.LhsIdx = uint32(p.Ast.Extra.Alloc(blockBody))
	n.CharIdx = uint16(lbraceToken.Span[0])
	n.SetFlag(NODE_HAS_EXTRA)
	n.Kind = NODE_BLOCK
	n = p.Ast.AddNode(n)

	return n
}

func ParseStmtList(p *Parser, b BlockKind) Node {
	listStmtNode := Node{}
	n := Node{}
	for IsStmtOkay(p.CurrKind(), b) {
		switch p.CurrKind() {
		case TOKEN_XNAME, TOKEN_AMPERSAND:
			switch p.PeekKind(1) {
			// Single variable declaration
			// a := expr
			// Multi variable declaration
			// a, &b, c&, d := expr
			// Variable assignment
			// a += expr
			// a -= expr
			// a *= expr
			// a /= expr
			// a++
			// a--
			// Loop iter range
			// a in expr
			// BUG: Won't work for
			// a[i] <op> expr
			// a.b  <op> expr
			case TOKEN_AMPERSAND, TOKEN_COLONEQ, TOKEN_EQ, TOKEN_COMMA:
				isEndOp := func(k TokenKind) bool {
					switch k {
					case TOKEN_COLONEQ, TOKEN_EQ:
						return true
					default:
						return false
					}
				}
				letStmtBody := LetBody{}
				listVarNode := Node{}
				stmtNode := Node{}

				// Iterate until we don't find the end operator
				for !isEndOp(p.CurrKind()) {
					hasVar := p.Exists(TOKEN_AMPERSAND)
					varNode := ParseLvalExpr(p)
					if !listVarNode.Kind.IsValid() {
						letStmtBody.VarList = varNode.SelfIdx
						stmtNode.CharIdx = varNode.CharIdx
					}
					listVarNode = p.LinkNode(listVarNode, varNode)
					if !isEndOp(p.CurrKind()) {
						p.Consume(TOKEN_COMMA, 0)
					}
					Ignore(hasVar, varNode)
				}
				opToken := p.CurrToken()
				p.Consume(opToken.Kind, 0)
				exprNode := ParseExpr(p, b)
				p.Maybe(TOKEN_SEMICOLON)

				letStmtBody.ExprIdx = exprNode.SelfIdx
				stmtNode.LhsIdx = uint32(p.Ast.Extra.Alloc(letStmtBody))
				stmtNode.SetFlag(NODE_HAS_EXTRA)
				stmtNode.Kind = NODE_LET
				stmtNode = p.Ast.AddNode(stmtNode)

				listStmtNode = p.LinkNode(listStmtNode, stmtNode)
			// Common function call
			// a()
			case TOKEN_LPAREN:
				Die(p.Hecc(0))
			default:
				Die(p.Hecc(0))
			}
		case TOKEN_FOR:
			p.Consume(TOKEN_FOR, 0)
			ParseStmtList(p, InFor)
			p.Consume(TOKEN_LBRACE, 0)
			ParseStmtList(p, InStmt)
			p.Consume(TOKEN_RBRACE, 0)
			hasThen := p.Exists(TOKEN_THEN)
			if hasThen {
				p.Consume(TOKEN_LBRACE, 0)
				ParseStmtList(p, InStmt)
				p.Consume(TOKEN_RBRACE, 0)
			}
		case TOKEN_MATCH:
			Die(Todo("parse-match"))
		case TOKEN_IF:
			Die(Todo("parse-if"))
		case TOKEN_BREAK:
			Die(Todo("parse-break"))
		case TOKEN_CONTINUE:
			Die(Todo("parse-continue"))
		case TOKEN_COLON:
			colonToken := p.Consume(TOKEN_COLON, 0)
			exprNode := ParseExpr(p, InStmt)

			yieldBody := YieldBody{
				ExprIdx: exprNode.SelfIdx,
			}
			yieldNode := Node{}
			yieldNode.LhsIdx = uint32(p.Ast.Extra.Alloc(yieldBody))
			yieldNode.CharIdx = uint16(colonToken.Span[0])
			yieldNode.Kind = NODE_YIELD
			yieldNode.SetFlag(NODE_HAS_EXTRA)
			yieldNode = p.Ast.AddNode(yieldNode)

			listStmtNode = p.LinkNode(listStmtNode, yieldNode)
		/*
			case TOKEN_XNAME:
				lvalExprNode := ParseExpr(p, b)
				switch p.CurrKind() {
				case TOKEN_PLUSEQ, TOKEN_MINUSEQ, TOKEN_STAREQ, TOKEN_SLASHEQ, TOKEN_EQ, TOKEN_IN:
					isEndOp := func(k TokenKind) bool {
						switch k {
						case TOKEN_PLUSEQ, TOKEN_MINUSEQ, TOKEN_STAREQ, TOKEN_SLASHEQ, TOKEN_EQ:
							return true
						default:
							return false
						}
					}
					Ignore(isEndOp)
				default:
					if p.CurrKind() == TOKEN_PLUS && p.PeekKind(1) == TOKEN_PLUS {
						p.Consume(TOKEN_PLUS, 0)
						p.Consume(TOKEN_PLUS, 0)
						p.Maybe(TOKEN_SEMICOLON)
						p.Ast.NewNode(NODE_INCREMENT)
					} else if p.CurrKind() == TOKEN_MINUS && p.PeekKind(1) == TOKEN_MINUS {
						p.Consume(TOKEN_MINUS, 0)
						p.Consume(TOKEN_MINUS, 0)
						p.Maybe(TOKEN_SEMICOLON)
						p.Ast.NewNode(NODE_DECREMENT)
					}
				}
				Ignore(lvalExprNode)
		*/
		case TOKEN_WHILE:
			Die(p.Hecc(0))
		default:
			Die(p.Hecc(0))
		}
		if !n.Kind.IsValid() {
			n = listStmtNode
		}
	}
	Ignore(listStmtNode)
	return n
}

func ParseList(p *Parser, k TokenKind, sep TokenKind, end TokenKind) Node {
	n := Node{}
	for p.CurrKind() != end {
		p.Consume(k, 0)
		if p.CurrKind() != end {
			p.Consume(sep, 0)
		}
	}
	return n
}

func ParseLvalExpr(p *Parser) Node {
	n := p.Ast.NewNode(NODE_NONE)
	switch p.CurrKind() {
	case TOKEN_XNAME:
		switch p.PeekKind(1) {
		case TOKEN_AMPERSAND:
			nameNode := ParseName(p)
			ampToken := p.Consume(TOKEN_AMPERSAND, 0)
			n.LhsIdx = nameNode.SelfIdx
			n.CharIdx = nameNode.CharIdx
			n.Kind = NODE_ASSIGN
			n = p.Ast.UpdateNode(n)
			Ignore(nameNode, ampToken)
		case TOKEN_LBRACK:
			Die(Todo("parse-lval-expr-array"))
		case TOKEN_LPAREN:
			Die(Todo("parse-lval-expr-call"))
		case TOKEN_DOT:
			Die(Todo("parse-lval-expr-field"))
		default:
			nameNode := ParseName(p)
			n.LhsIdx = nameNode.SelfIdx
			n.CharIdx = nameNode.CharIdx
			n.Kind = NODE_VARIABLE
			n = p.Ast.UpdateNode(n)
			Ignore(nameNode)
		}
	default:
		Die(Todo("parse-lval-expr"))
	}
	return n
}

func ParseExpr(p *Parser, b BlockKind) Node {
	return ParseBindExpr(p, b, 0)
}

func ParseBindExpr(p *Parser, b BlockKind, minbp int) Node {
	n := func() Node {
		switch p.CurrKind() {
		case TOKEN_FOR, TOKEN_IF, TOKEN_MATCH,
			TOKEN_LBRACK, TOKEN_LPAREN,
			TOKEN_XNAME, TOKEN_XINT,
			TOKEN_XTRUE, TOKEN_XFALSE,
			TOKEN_DOT:
			return ParseCompExpr(p, b, 0)
		}
		Die(p.Hecc(0))
		return Node{}
	}()
out:
	for {
		// In case of expr++ and expr--, we break out, as they're stmts.
		switch {
		case p.CurrKind() == TOKEN_PLUS && p.PeekKind(1) == TOKEN_PLUS:
			break out
		case p.CurrKind() == TOKEN_MINUS && p.PeekKind(1) == TOKEN_MINUS:
			break out
		}
		switch p.CurrKind() {
		case TOKEN_PLUS, TOKEN_MINUS, TOKEN_STAR, TOKEN_SLASH:
			lbp, rbp := InfixBind(p.CurrKind())
			if lbp < minbp {
				break out
			}
			p.Consume(p.CurrKind(), 0)
			rhs := ParseBindExpr(p, b, rbp)
			Ignore(rhs)
		default:
			break out
		}
	}
	return n
}

func ParseCompExpr(p *Parser, b BlockKind, minbp int) Node {
	n := Node{}
	switch p.CurrKind() {
	case TOKEN_FOR:
		p.Consume(TOKEN_FOR, 0)
		ParseStmtList(p, InFor)
		p.Consume(TOKEN_LBRACE, 0)
		ParseStmtList(p, InStmt)
		p.Consume(TOKEN_RBRACE, 0)
		hasThen := p.Exists(TOKEN_THEN)
		if hasThen {
			p.Consume(TOKEN_LBRACE, 0)
			ParseStmtList(p, InStmt)
			p.Consume(TOKEN_RBRACE, 0)
		}
		n = p.Ast.NewNode(NODE_FOR)
	// Parse arrays: [3]int.{0, 1, 2}
	case TOKEN_LBRACK:
		switch p.PeekKind(1) {
		case TOKEN_RBRACK:
			Die(Todo("slice-exprs"))
		case TOKEN_XINT:
			switch p.PeekKind(2) {
			case TOKEN_RBRACK:
				n.SetCharIdx(p.CurrToken().Span[0])
				p.Consume(TOKEN_LBRACK, 0)
				p.Consume(TOKEN_XINT, 0)
				p.Consume(TOKEN_RBRACK, 0)
				typeNode := ParseType(p)
				p.Consume(TOKEN_DOT, 0)
				p.Consume(TOKEN_LBRACE, 0)
				listExprNode := Node{}
				for i := 0; p.CurrKind() != TOKEN_RBRACE; i++ {
					exprNode := ParseExpr(p, b)
					listExprNode = p.LinkNode(listExprNode, exprNode)
					if p.CurrKind() != TOKEN_RBRACE {
						p.Consume(TOKEN_COMMA, EParseArrayBodyExpectComma)
					}
					Ignore(exprNode)
				}
				p.Consume(TOKEN_RBRACE, 0)
				n.Kind = NODE_ARRAY
				n = p.Ast.AddNode(n)
				Ignore(typeNode)
			default:
				Die(Todo("wut?"))
			}
		default:
		}
	// Parse tuples: (T,U,V).{0, 1, 2}
	case TOKEN_LPAREN:
		switch p.PeekKind(2) {
		case TOKEN_COMMA:
			n.SetCharIdx(p.CurrToken().Span[0])
			p.Consume(TOKEN_LPAREN, 0)
			for p.CurrKind() != TOKEN_RPAREN {
				ParseType(p)
				if p.CurrKind() != TOKEN_RPAREN {
					p.Consume(TOKEN_COMMA, 0)
				}
			}
			p.Consume(TOKEN_RPAREN, 0)
			p.Consume(TOKEN_DOT, 0)
			p.Consume(TOKEN_LBRACE, 0)
			listExprNode := Node{}
			for i := 0; p.CurrKind() != TOKEN_RBRACE; i++ {
				exprNode := ParseExpr(p, b)
				listExprNode = p.LinkNode(listExprNode, exprNode)
				if p.CurrKind() != TOKEN_RBRACE {
					p.Consume(TOKEN_COMMA, 0)
				}
				Ignore(exprNode)
			}
			p.Consume(TOKEN_RBRACE, 0)
			n.Kind = NODE_STRUCT
			n = p.Ast.AddNode(n)
		default:
			Die(Todo("wut?"))
		}
	case TOKEN_XNAME:
		switch p.PeekKind(1) {
		// Parse structs: A.{.a=0, .b=2, .c=3}
		case TOKEN_DOT:
			n.SetCharIdx(p.CurrToken().Span[0])
			p.Consume(TOKEN_XNAME, 0)
			p.Consume(TOKEN_DOT, 0)
			p.Consume(TOKEN_LBRACE, 0)
			listExprNode := Node{}
			for p.CurrKind() != TOKEN_RBRACE {
				p.Consume(TOKEN_DOT, EParseStructBodyExpectDot)
				p.Consume(TOKEN_XNAME, 0)
				p.Consume(TOKEN_EQ, 0)
				exprNode := ParseExpr(p, b)
				listExprNode = p.LinkNode(listExprNode, exprNode)
				if p.CurrKind() != TOKEN_RBRACE {
					p.Consume(TOKEN_COMMA, EParseStructBodyExpectComma)
				}
				Ignore(exprNode)
			}
			p.Consume(TOKEN_RBRACE, 0)
			n.Kind = NODE_STRUCT
			n = p.Ast.AddNode(n)
		// Parse calls: A(0, 1, 2)
		case TOKEN_LPAREN:
			n.SetCharIdx(p.CurrToken().Span[0])
			p.Consume(TOKEN_XNAME, 0)
			p.Consume(TOKEN_LPAREN, 0)
			listExprNode := Node{}
			for i := 0; p.CurrKind() != TOKEN_RPAREN; i++ {
				exprNode := ParseExpr(p, b)
				listExprNode = p.LinkNode(listExprNode, exprNode)
				if p.CurrKind() != TOKEN_RPAREN {
					p.Consume(TOKEN_COMMA, 0)
				}
				Ignore(exprNode)
			}
			n.Kind = NODE_CALL
			p.Consume(TOKEN_RPAREN, 0)
			n = p.Ast.AddNode(n)
		default:
			// Are we constucting a struct and forgot to add the dot after name?
			if p.PeekKind(1) == TOKEN_LBRACE && p.PeekKind(2) == TOKEN_DOT {
				Die(p.Hecc(EParseStructInitExpectDot))
			}
			n.SetCharIdx(p.CurrToken().Span[0])
			p.Consume(TOKEN_XNAME, 0)
			n.Kind = NODE_NAME
			n = p.Ast.AddNode(n)
		}
	// Parse init: .{1, true, Loc.{.x=0, .y=0}}
	case TOKEN_DOT:
		switch p.PeekKind(1) {
		case TOKEN_LBRACE:
			dotToken := p.Consume(TOKEN_DOT, 0)
			p.Consume(TOKEN_LBRACE, 0)
			listExprNode := Node{}
			for p.CurrKind() != TOKEN_RBRACE {
				exprNode := ParseExpr(p, b)
				listExprNode = p.LinkNode(listExprNode, exprNode)
				if p.CurrKind() != TOKEN_RBRACE {
					p.Consume(TOKEN_COMMA, 0)
				}
				Ignore(exprNode)
			}
			n.SetCharIdx(dotToken.Span[0])
			n.Kind = NODE_STRUCT
			p.Consume(TOKEN_RBRACE, 0)
			n = p.Ast.AddNode(n)
		default:
			Die(Todo("parse-dot-expr"))
		}
	case TOKEN_XINT:
		n.SetCharIdx(p.CurrToken().Span[0])
		p.Consume(TOKEN_XINT, 0)
		n.Kind = NODE_INT
		n = p.Ast.AddNode(n)
	case TOKEN_XTRUE, TOKEN_XFALSE:
		n.SetCharIdx(p.CurrToken().Span[0])
		p.Consume(p.CurrKind(), 0)
		n.Kind = NODE_BOOL
		n = p.Ast.AddNode(n)
	default:
		Die(Todo("parse-expr"))
	}
	if !n.Kind.IsValid() {
		Die(p.Hecc(0))
	}
	return n
}

func ParseName(p *Parser) Node {
	n := Node{}
	nameToken := p.Consume(TOKEN_XNAME, 0)
	n.SetCharIdx(nameToken.Span[0])
	n.Kind = NODE_NAME
	n = p.Ast.AddNode(n)
	return n
}

func InfixBind(k TokenKind) (int, int) {
	switch k {
	case TOKEN_PLUS, TOKEN_MINUS:
		return 1, 2
	case TOKEN_STAR, TOKEN_SLASH:
		return 3, 4
	case TOKEN_DOT:
		return 6, 5
	default:
		Die(Todo("infix-bind"))
	}
	return 0, 0
}

func IsStmtOkay(k TokenKind, b BlockKind) bool {
	switch b {
	case InStmt:
		return IsStmt(k)
	case InFor:
		return IsStmtFor(k)
	default:
		Die(Todo("is-stmt-okay"))
	}
	return false
}

type BlockKind uint8

const (
	InStmt BlockKind = iota
	InFor
	InIf
)

func IsEntity(k TokenKind) bool {
	switch k {
	case TOKEN_PUB, TOKEN_FUNCTION, TOKEN_STRUCT:
		return true
	default:
		return false
	}
}
func IsEntityStruct(k TokenKind) bool {
	switch k {
	case TOKEN_PUB, TOKEN_FUNCTION:
		return true
	default:
		return false
	}
}

func IsStmt(k TokenKind) bool {
	switch k {
	case TOKEN_LET, TOKEN_FOR, TOKEN_MATCH, TOKEN_IF, TOKEN_BREAK, TOKEN_CONTINUE:
		return true
	case TOKEN_XNAME:
		return true
	case TOKEN_LBRACE:
		return true
	case TOKEN_COLON:
		return true
	default:
		return false
	}
}
func IsStmtFor(k TokenKind) bool {
	switch k {
	case TOKEN_LET, TOKEN_WHILE:
		return true
	case TOKEN_XNAME:
		return true
	default:
		return false
	}
}

func LexWord(code string, charIdx int, lineIdx int) Token {
	s1 := [2]uint32{uint32(charIdx), uint32(charIdx + 1)}
	s2 := [2]uint32{uint32(charIdx), uint32(charIdx + 2)}
	s3 := [2]uint32{uint32(charIdx), uint32(charIdx + 3)}
	s4 := [2]uint32{uint32(charIdx), uint32(charIdx + 4)}
	s5 := [2]uint32{uint32(charIdx), uint32(charIdx + 5)}
	s6 := [2]uint32{uint32(charIdx), uint32(charIdx + 6)}
	s8 := [2]uint32{uint32(charIdx), uint32(charIdx + 8)}

	t := Token{LineIdx: uint32(lineIdx), Span: s1, Kind: TOKEN_NONE}

	a := charAt(code, charIdx+0)
	b := charAt(code, charIdx+1)
	c := charAt(code, charIdx+2)
	d := charAt(code, charIdx+3)
	e := charAt(code, charIdx+4)
	f := charAt(code, charIdx+5)
	g := charAt(code, charIdx+6)
	h := charAt(code, charIdx+7)
	i := charAt(code, charIdx+8)

	switch a {
	case ' ', '\t', '\n':
		t.Kind = TOKEN_WHITESPACE
	case '\r':
		Die([]string{
			Damn("Unable to tokenize Carraige Return (\\r) from code."),
			"",
			Info("Sorry, I don't allow Carraige Returns in my code."),
			Info("They're not portable to Linux/MAC. I don't feel"),
			Info("the need to infect my code with them."),
			"",
			Hint("Instead, use Line Feed (\\n), please."),
			Hint("Configure your IDE to emit \\n."),
		})

	case 'a':
		if a == 'a' && b == 'n' && c == 'd' && isdel(d) {
			t.Kind = TOKEN_AND
			t.Span = s3
		}
	case 'b':
		if a == 'b' && b == 'r' && c == 'e' && d == 'a' && e == 'k' && isdel(f) {
			t.Kind = TOKEN_BREAK
			t.Span = s5
		}
	case 'c':
		if a == 'c' && b == 'o' && c == 'n' && d == 't' && e == 'i' && f == 'n' && g == 'u' && h == 'e' && isdel(i) {
			t.Kind = TOKEN_CONTINUE
			t.Span = s8
		}
	case 'd':
		if a == 'd' && b == 'e' && c == 'f' && isdel(d) {
			t.Kind = TOKEN_DEF
			t.Span = s3
		}
	case 'e':
		if a == 'e' && b == 'l' && c == 's' && d == 'e' && isdel(e) {
			t.Kind = TOKEN_ELSE
			t.Span = s4
		} else if a == 'e' && b == 'n' && c == 'u' && d == 'm' && isdel(e) {
			t.Kind = TOKEN_ENUM
			t.Span = s4
		}
	case 'f':
		if a == 'f' && b == 'a' && c == 'l' && d == 's' && e == 'e' && isdel(f) {
			t.Kind = TOKEN_XFALSE
			t.Span = s5
		} else if a == 'f' && b == 'o' && c == 'r' && isdel(d) {
			t.Kind = TOKEN_FOR
			t.Span = s3
		} else if a == 'f' && b == 'n' && isdel(c) {
			t.Kind = TOKEN_FUNCTION
			t.Span = s2
		}
	case 'i':
		if a == 'i' && b == 'f' && isdel(c) {
			t.Kind = TOKEN_IF
			t.Span = s2
		} else if a == 'i' && b == 'n' && isdel(c) {
			t.Kind = TOKEN_IN
			t.Span = s2
		}
	case 'l':
		if a == 'l' && b == 'e' && c == 't' && isdel(d) {
			t.Kind = TOKEN_LET
			t.Span = s3
		} else if a == 'l' && b == 'i' && c == 'b' && isdel(d) {
			t.Kind = TOKEN_LIB
			t.Span = s3
		}
	case 'm':
		if a == 'm' && b == 'a' && c == 'c' && d == 'r' && e == 'o' && isdel(f) {
			t.Kind = TOKEN_MACRO
			t.Span = s5
		} else if a == 'm' && b == 'a' && c == 't' && d == 'c' && e == 'h' && isdel(f) {
			t.Kind = TOKEN_MATCH
			t.Span = s5
		} else if a == 'm' && b == 'o' && c == 'd' && isdel(d) {
			t.Kind = TOKEN_MOD
			t.Span = s3
		}
	case 'o':
		if a == 'o' && b == 'r' && isdel(c) {
			t.Kind = TOKEN_OR
			t.Span = s2
		}
	case 'p':
		if a == 'p' && b == 'u' && c == 'b' && isdel(d) {
			t.Kind = TOKEN_PUB
			t.Span = s3
		}
	case 'r':
		if a == 'r' && b == 'e' && c == 't' && d == 'u' && e == 'r' && f == 'n' && isdel(g) {
			t.Kind = TOKEN_RETURN
			t.Span = s6
		} else if a == 'r' && b == 'i' && c == 's' && d == 'k' && isdel(e) {
			t.Kind = TOKEN_RISK
			t.Span = s4
		}
	case 's':
		if a == 's' && b == 'a' && c == 'f' && d == 'e' && isdel(e) {
			t.Kind = TOKEN_SAFE
			t.Span = s4
		} else if a == 's' && b == 't' && c == 'r' && d == 'u' && e == 'c' && f == 't' && isdel(g) {
			t.Kind = TOKEN_STRUCT
			t.Span = s6
		}
	case 't':
		if a == 't' && b == 'r' && c == 'u' && d == 'e' && isdel(e) {
			t.Kind = TOKEN_XTRUE
			t.Span = s4
		} else if a == 't' && b == 'h' && c == 'e' && d == 'n' && isdel(e) {
			t.Kind = TOKEN_THEN
			t.Span = s4
		} else if a == 't' && b == 'y' && c == 'p' && d == 'e' && isdel(e) {
			t.Kind = TOKEN_TYPE
			t.Span = s4
		}

	case 'u':
		if a == 'u' && b == 'n' && c == 'i' && d == 'o' && e == 'n' && isdel(f) {
			t.Kind = TOKEN_UNION
			t.Span = s5
		} else if a == 'u' && b == 's' && c == 'e' && isdel(d) {
			t.Kind = TOKEN_USE
			t.Span = s3
		}
	case 'w':
		if a == 'w' && b == 'h' && c == 'i' && d == 'l' && e == 'e' && isdel(f) {
			t.Kind = TOKEN_WHILE
			t.Span = s5
		}

	case '!':
		if a == '!' && b == '=' {
			t.Kind = TOKEN_NOTEQ
			t.Span = s2
		} else {
			t.Kind = TOKEN_EXCLAMATION
		}
	case ';':
		t.Kind = TOKEN_SEMICOLON
	case '&':
		t.Kind = TOKEN_AMPERSAND
	case '?':
		t.Kind = TOKEN_QUESTION
	case ':':
		if a == ':' && b == '=' {
			t.Kind = TOKEN_COLONEQ
			t.Span = s2
		} else {
			t.Kind = TOKEN_COLON
		}
	case ',':
		t.Kind = TOKEN_COMMA
	case '#':
		t.Kind = TOKEN_HASH
	case '+':
		if a == '+' && b == '=' {
			t.Kind = TOKEN_PLUSEQ
			t.Span = s2
		} else {
			t.Kind = TOKEN_PLUS
		}
	case '-':
		if a == '-' && b == '>' {
			t.Kind = TOKEN_RARROW
			t.Span = s2
		} else if a == '-' && b == '=' {
			t.Kind = TOKEN_MINUSEQ
			t.Span = s2
		} else {
			t.Kind = TOKEN_MINUS
		}
		t.Kind = TOKEN_MINUS
	case '*':
		if a == '*' && b == '=' {
			t.Kind = TOKEN_STAREQ
			t.Span = s2
		} else {
			t.Kind = TOKEN_STAR
		}
	case '/':
		if a == '/' && b == '/' {
			endIdx := len(code)
			for i, c := range code[charIdx:] {
				if c == '\n' {
					endIdx = charIdx + i
					break
				}
			}
			t.Kind = TOKEN_COMMENT
			t.Span[1] = uint32(endIdx)
		} else if a == '/' && b == '*' {
			endIdx := len(code)
		outCom:
			for i, c := range code[charIdx+2:] {
				d := charAt(code, (charIdx+2)+(i+1)) // charIdx+2 to skip the /*, then i+1 to skip */
				if c == '*' && d == '/' {
					endIdx = charIdx + i + 2 + 2 // +2 for /*, +2 for */
					break outCom
				} else if c == '/' && d == '*' {
					Die([]string{
						Damn("Unable to tokenize multiple nested multi line comments."),
						"",
						Info("Nested multi line comments make the lexer complex."),
						Info("Specifically, they require a state to tokenize."),
						Info("Thus, I can not compile them."),
						"",
						Hint("Please use multi line comments more judiciously."),
						Hint("If possible, only use them for fixing bugs by"),
						Hint("blocking out sections of code, for some time."),
						"",
						Hint("Prefer to use /// for documentation."),
						Hint("Prefer to use //  for comments."),
					})
				}
			}
			t.Kind = TOKEN_COMMENT
			t.Span[1] = uint32(endIdx)
		} else if a == '/' && b == '=' {
			t.Kind = TOKEN_SLASHEQ
			t.Span = s2
		} else {
			t.Kind = TOKEN_SLASH
		}
	case '=':
		if a == '=' && b == '=' {
			t.Kind = TOKEN_EQEQ
			t.Span = s2
		} else {
			t.Kind = TOKEN_EQ
		}
	case '<':
		if a == '<' && b == '=' {
			t.Kind = TOKEN_LTEQ
			t.Span = s2
		} else {
			t.Kind = TOKEN_LT
		}
	case '>':
		if a == '>' && b == '=' {
			t.Kind = TOKEN_GTEQ
			t.Span = s2
		} else {
			t.Kind = TOKEN_GT
		}
	case '.':
		if a == '.' && b == '.' {
			t.Kind = TOKEN_DOTDOT
			t.Span = s2
		} else {
			t.Kind = TOKEN_DOT
		}
	case '|':
		t.Kind = TOKEN_BAR

	case '(':
		t.Kind = TOKEN_LPAREN
	case ')':
		t.Kind = TOKEN_RPAREN
	case '{':
		t.Kind = TOKEN_LBRACE
	case '}':
		t.Kind = TOKEN_RBRACE
	case '[':
		t.Kind = TOKEN_LBRACK
	case ']':
		t.Kind = TOKEN_RBRACK

	default:
	}

	// If no token is found, maybe it's name or digit?
	if t.Kind == TOKEN_NONE {
		if isAlpha(a) || a == '_' || a == '@' {
			endIdx := len(code)
			for i, c := range code[charIdx:] {
				if a == '@' && i == 0 {
					continue // Skip the @ token
				}
				if !isAlpha(byte(c)) && !isDigit(byte(c)) && c != '_' {
					endIdx = charIdx + i
					break
				}
			}
			t.Kind = TOKEN_XNAME
			t.Span[1] = uint32(endIdx)
		} else if isDigit(a) {
			endIdx := len(code)
			for i, c := range code[charIdx:] {
				if !isDigit(byte(c)) && c != '_' {
					endIdx = charIdx + i
					break
				}
			}
			t.Kind = TOKEN_XINT
			t.Span[1] = uint32(endIdx)
		}
	}

	// Maybe its a string?
	if a == '"' {
		endIdx := len(code)
	out:
		for i, c := range code[charIdx+1:] {
			switch c {
			case '"':
				endIdx = charIdx + i + 2 // +1 for first quote, +1 for second
				break out
			case '\n':
				Die([]string{
					Damn("Unable to tokenize string that span multiple lines."),
					"",
					Info("Strings that span multiple lines, are not allowed."),
					Info("I expect a string to be on one line."),
					"",
					Hint("Fix your code, please."),
				})
			default:
			}
		}
		t.Kind = TOKEN_XSTR
		t.Span[1] = uint32(endIdx)
	}

	return t
}

func TestLexer(p Parser) {
	for !p.IsEof() {
		if p.Code[p.State.CharIdx] == '\n' {
			p.State.LineIdx++
		}
		t := LexWord(p.Code, p.State.CharIdx, p.State.LineIdx)
		if !t.Kind.IsValid() {
			Die(Todo("token-is-not-valid"))
		}
		p.State.CharIdx += int(t.Span[1] - t.Span[0])
		Dbg("Line: ", t.LineIdx, ",\tKind: ", t.Kind, ",\tToken: ", p.Code[t.Span[0]:t.Span[1]])
	}
}

func charAt(code string, charIdx int) byte {
	if charIdx < len(code) {
		return code[charIdx]
	}
	return ' '
}

func isdel(c byte) bool {
	switch {
	case c >= '0' && c <= '9':
		return false
	case c >= 'a' && c <= 'z':
		return false
	case c >= 'A' && c <= 'Z':
		return false
	default:
		return true
	}
}

func isAlpha(c byte) bool {
	switch {
	case c >= 'a' && c <= 'z':
		return true
	case c >= 'A' && c <= 'Z':
		return true
	default:
		return false
	}
}

func isDigit(c byte) bool {
	switch {
	case c >= '0' && c <= '9':
		return true
	default:
		return false
	}
}

func guessNumNodes(codeLen int) int {
	switch {
	// For small files upto 2 KB, we allocate enough nodes for almost all files
	case codeLen < 2048:
		return 256
	// For medium files upto 1 MB, we slightly reduce the number of nodes
	case codeLen < 1_048_576:
		return codeLen / 8
	// For extreme files, we aggressively reduce nodes to save memory
	default:
		return codeLen / 12
	}
}
