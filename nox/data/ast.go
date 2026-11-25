package data

import (
	. "no/core"

	"iter"
)

type Ast struct {
	// All of the nodes that exist in file.
	Nodes []Node
	// Extra data for nodes
	Extra Arena
	// Path to the file
	File string
}

type Node struct {
	// Index of this node in the AST
	SelfIdx uint32
	// Index of the next node
	NextIdx uint32
	// Auxiliary data for different AST nodes, that we store in side arrays.
	// - For complex nodes, like function, struct, etc, we store the index to
	//   an array that packs the data in u8 blocks, in lhs. This allows us to
	//   keep a small memory footprint, while storing the AST in a flat form.
	// - For binary ops, we store index of the left/right exprs in lhs, and rhs.
	// - For unary ops, we store index of the expr in lhs.
	// - For Int, float, etc. have no other data.
	LhsIdx uint32
	RhsIdx uint32
	// Where does the node begin?
	CharIdx uint16
	// What kind of node is this?
	Kind NodeKind
	// Whatever flag we need.
	Flag uint8
}

type Token struct {
	// On which line is this token located?
	LineIdx uint32
	// Where in the file is this token?
	Span [2]uint32
	// What token is this?
	Kind TokenKind
}

type Type struct {
	// What is the unique ID for this type?
	SelfId TypeId
	// What kind of type is this?
	Kind TypeKind
}

type TokenKind uint8
type NodeKind uint8
type TypeKind uint8
type TypeId uint32

const (
	NODE_HAS_EXTRA uint8 = iota
)

const (
	TOKEN_WHITESPACE TokenKind = iota
	TOKEN_COMMENT

	TOKEN_AND
	TOKEN_BREAK
	TOKEN_CONTINUE
	TOKEN_DEF
	TOKEN_ELSE
	TOKEN_ENUM
	TOKEN_FOR
	TOKEN_FUNCTION
	TOKEN_IF
	TOKEN_IN
	TOKEN_LET
	TOKEN_LIB
	TOKEN_MACRO
	TOKEN_MATCH
	TOKEN_MOD
	TOKEN_OR
	TOKEN_PUB
	TOKEN_RETURN
	TOKEN_RISK
	TOKEN_SAFE
	TOKEN_STRUCT
	TOKEN_THEN
	TOKEN_TYPE
	TOKEN_UNION
	TOKEN_WHILE
	TOKEN_USE

	TOKEN_EXCLAMATION
	TOKEN_SEMICOLON
	TOKEN_AMPERSAND
	TOKEN_QUESTION
	TOKEN_COLONEQ
	TOKEN_COLON
	TOKEN_COMMA
	TOKEN_HASH
	TOKEN_PLUSEQ
	TOKEN_MINUSEQ
	TOKEN_STAREQ
	TOKEN_SLASHEQ
	TOKEN_PLUS
	TOKEN_MINUS
	TOKEN_STAR
	TOKEN_SLASH
	TOKEN_NOTEQ
	TOKEN_EQEQ
	TOKEN_EQ
	TOKEN_LTEQ
	TOKEN_GTEQ
	TOKEN_LT
	TOKEN_GT
	TOKEN_DOTDOT
	TOKEN_DOT
	TOKEN_BAR

	TOKEN_LPAREN
	TOKEN_RPAREN
	TOKEN_LBRACE
	TOKEN_RBRACE
	TOKEN_LBRACK
	TOKEN_RBRACK
	TOKEN_RARROW

	TOKEN_XNAME
	TOKEN_XSTR
	TOKEN_XINT
	TOKEN_XTRUE
	TOKEN_XFALSE

	TOKEN_UNIT

	TOKEN_NONE
)

const (
	NODE_NONE NodeKind = iota

	NODE_FUNCTION
	NODE_VARIABLE
	NODE_ASSIGN
	NODE_BLOCK

	NODE_LET
	NODE_RETURN
	NODE_YIELD

	NODE_INCREMENT
	NODE_DECREMENT
	NODE_IF
	NODE_ELSEIF
	NODE_ELSE
	NODE_FOR
	NODE_WHILE

	NODE_STRUCT
	NODE_ARRAY
	NODE_NAME
	NODE_BOOL
	NODE_CALL
	NODE_STR
	NODE_INT

	NODE_UNIT

	NODE_MOD
)

const (
	TYPE_PRIMITIVE TypeKind = iota
	TYPE_STRUCT
	TYPE_ARRAY
)

const (
	TYPE_UNIT TypeId = iota
	TYPE_BOOL
	TYPE_STR
	TYPE_INT
)

type FileBody struct {
	EntyList uint32
}

type FunBody struct {
	NameIdx  uint32
	TypeIdx  uint32
	VarIdx   uint32
	BlockIdx uint32
	HasPub   bool
}

type BlockBody struct {
	StmtList uint32
}

type LetBody struct {
	VarList uint32
	ExprIdx uint32
}

type YieldBody struct {
	ExprIdx uint32
}

type VarBody struct {
	NameIdx uint32
	TypeIdx uint32
}

func (a *Ast) NewNode(k NodeKind) Node {
	n := Node{
		SelfIdx: uint32(len(a.Nodes)),
		Kind:    k,
	}
	a.Nodes = append(a.Nodes, n)
	return n
}

func (a *Ast) AddNode(n Node) Node {
	// So we don't blow up memory by looping infinitely
	if n.Kind.IsValid() {
		n.SelfIdx = uint32(len(a.Nodes))
		a.Nodes = append(a.Nodes, n)
	} else {
		DieIn(Todo("add-node"), 1)
	}
	return n
}

func (a *Ast) UpdateNode(n Node) Node {
	// So we don't blow up memory by looping infinitely
	if n.Kind.IsValid() {
		a.Nodes[n.SelfIdx] = n
	}
	return n
}

func (a Ast) BytesPerNode(code string) float64 {
	return float64(len(code)) / float64(max(len(a.Nodes), 1.0))
}

func (a *Ast) IterNodeList(headIdx int) iter.Seq2[int, Node] {
	return func(yield func(int, Node) bool) {
		for i := headIdx; i != 0; i = int(a.Nodes[i].NextIdx) {
			if !yield(i, a.Nodes[i]) {
				return
			}
		}
	}
}

func (t Token) Len() int {
	return int(t.Span[1] - t.Span[0])
}

func (n *Node) SetCharIdx(s uint32) {
	n.CharIdx = uint16(s)
}

func (n *Node) SetFlag(b uint8) {
	n.Flag |= (1 << b)
}

func (n Node) HasFlag(b uint8) bool {
	return n.Flag&(1<<b) != 0
}

func (k TokenKind) IsValid() bool {
	switch k {
	case TOKEN_NONE:
		return false
	default:
		return true
	}
}

func (k NodeKind) IsValid() bool {
	switch k {
	case NODE_NONE:
		return false
	default:
		return true
	}
}

func (k NodeKind) ToString() string {
	switch k {
	case NODE_FUNCTION:
		return "FUNCTION"
	case NODE_VARIABLE:
		return "VARIABLE"
	case NODE_ASSIGN:
		return "ASSIGN"
	case NODE_BLOCK:
		return "BLOCK"

	case NODE_LET:
		return "LET"
	case NODE_RETURN:
		return "RETURN"
	case NODE_YIELD:
		return "YIELD"

	case NODE_INCREMENT:
		return "INCREMENT"
	case NODE_DECREMENT:
		return "DECREMENT"
	case NODE_IF:
		return "IF"
	case NODE_ELSEIF:
		return "ELSEIF"
	case NODE_ELSE:
		return "ELSE"
	case NODE_FOR:
		return "FOR"

	case NODE_STRUCT:
		return "STRUCT"
	case NODE_ARRAY:
		return "ARRAY"
	case NODE_NAME:
		return "NAME"
	case NODE_BOOL:
		return "BOOL"
	case NODE_CALL:
		return "CALL"
	case NODE_STR:
		return "STR"
	case NODE_INT:
		return "INT"

	case NODE_MOD:
		return "MOD"
	default:
		return "NONE"
	}
}
