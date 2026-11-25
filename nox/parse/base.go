package parse

import (
	. "no/core"
	. "no/data"

	"fmt"
	"runtime"
	"strings"
)

type Parser struct {
	State ParserState
	Code  string
	Ast   Ast
}

type ParserState struct {
	// On which character/line are we parsing?
	CharIdx int
	LineIdx int
	// Current and next token
	Curr Token
	Next Token
}

func (p Parser) CurrToken() Token {
	return p.State.Curr
}

func (p Parser) CurrKind() TokenKind {
	return p.State.Curr.Kind
}

func (p Parser) NextKind() TokenKind {
	return p.State.Next.Kind
}

func (p Parser) CurrText() string {
	return p.Code[p.State.Curr.Span[0]:p.State.Curr.Span[1]]
}

func (p Parser) CurrLineText() string {
	startIdx := p.State.CharIdx
	endIdx := len(p.Code)
	for i := p.State.CharIdx; i >= 0; i-- {
		if p.Code[i] == '\n' {
			startIdx = i + 1
			break
		}
	}
	for i, c := range p.Code[p.State.CharIdx:] {
		if c == '\n' {
			endIdx = p.State.CharIdx + i
			break
		}
	}
	return p.Code[startIdx:endIdx]
}

func (p Parser) PeekLineText(lineIdx int) string {
	startIdx := 0
	endIdx := len(p.Code)
	newLineIdx := 0
	found := false

	s := ""

	if lineIdx >= 0 {
		for i, c := range p.Code {
			if c == '\n' {
				newLineIdx++
			}
			if newLineIdx == lineIdx && startIdx == 0 {
				// We can't break out, so we only run this once
				startIdx = i + 1
			} else if newLineIdx == lineIdx+1 {
				endIdx = i
				found = true
				break
			}
		}
		if found {
			s = p.Code[startIdx:endIdx]
		}
	}

	return s
}

func (p Parser) PeekKind(steps uint32) TokenKind {
	charIdx := int(p.State.Curr.Span[0])
	lineIdx := int(p.State.Curr.LineIdx)
	t := p.State.Curr

	// Peek for a certain amount of times
	for i := 0; i <= int(steps); i++ {
		if p.IsEof() {
			return TOKEN_NONE
		}
		if p.Code[charIdx] == '\n' {
			lineIdx++
		}
		{
			n := LexWord(p.Code, charIdx, lineIdx)
			// If we encounter a whitespace/comment, skip those tokens
			for func() bool {
				switch n.Kind {
				case TOKEN_WHITESPACE, TOKEN_COMMENT:
					return true
				default:
					return false
				}
			}() {
				n = LexWord(p.Code, int(n.Span[1]), int(n.LineIdx)) // Skip this token, for real.
				charIdx += n.Len()                                  // Skip this token, fr, fr, ong.
			}
			// Update the current peeked token
			t = n
		}
		charIdx += t.Len()
	}

	return t.Kind
}

func (p Parser) IsEof() bool {
	return p.State.CharIdx >= len(p.Code)
}

func (p *Parser) LexWord() {
	if p.IsEof() {
		p.State.Curr = p.State.Next
		p.State.Next.Kind = TOKEN_NONE
		p.State.Next.Span[0] = uint32(len(p.Code))
		p.State.Next.Span[1] = uint32(len(p.Code) + 1)
		return
	}
	if p.Code[p.State.CharIdx] == '\n' {
		p.State.LineIdx++
	}

	t := LexWord(p.Code, p.State.CharIdx, p.State.LineIdx)
	if !t.Kind.IsValid() {
		Die([]string{Damn("Parsed token is not valid")})
	}

	switch t.Kind {
	case TOKEN_WHITESPACE, TOKEN_COMMENT:
		p.State.CharIdx += t.Len()
		p.LexWord()
	default:
		p.State.Curr = p.State.Next
		p.State.Next = t
		p.State.CharIdx += t.Len()
	}
}

func (p Parser) LexText(charIdx int) string {
	t := LexWord(p.Code, charIdx, -1)
	return p.Code[t.Span[0]:t.Span[1]]
}

func (p Parser) NodeToString(n Node) string {
	return fmt.Sprintf(
		"Kind: %12s,\tSelfIdx: %d,\tNextIdx: %d,\tLhsIdx: %d,\tRhsIdx: %d,\tFlag: %04b,\tCode: %s",
		n.Kind.ToString(), n.SelfIdx, n.NextIdx, n.LhsIdx, n.RhsIdx, n.Flag, p.LexText(int(n.CharIdx)),
	)
}

func (p Parser) Hecc(e int) []string {
	errorIdx := func() int {
		lineIdx := 0
		endIdx := 0
		for i, c := range p.Code {
			if c == '\n' {
				lineIdx++
			}
			if lineIdx == p.State.LineIdx {
				endIdx = int(p.CurrToken().Span[0]) - (i + 2)
				break
			}
		}
		return endIdx
	}()
	l := []string{
		"",
		Info(ANSI_ITALIC + "Could you kindly look around this section of code?" + ANSI_RESET),
		"",
		Line(p.State.LineIdx+1-2, p.PeekLineText(p.State.LineIdx-2)),
		Line(p.State.LineIdx+1-1, p.PeekLineText(p.State.LineIdx-1)),
		Line(p.State.LineIdx+1+0, p.PeekLineText(p.State.LineIdx+0)),
		Line(p.State.LineIdx+1+0, fmt.Sprintf("%*s%s", errorIdx, " ", "^^^")),
		Line(p.State.LineIdx+1+1, p.PeekLineText(p.State.LineIdx+1)),
		Line(p.State.LineIdx+1+2, p.PeekLineText(p.State.LineIdx+2)),
	}
	s := []string{}
	h := []string{}

	if e == 0 {
		s = []string{Damn("Unable to match expected token while parsing code.")}
		h = []string{
			Hint("Most likely you wrote code with wrong grammar."),
			Hint("I don't know what hints will help fix this."),
			Hint("So, \"Words of encouragement\" ~ Rocky"),
		}
		s = append(s, l...)
		s = append(s, "")
		s = append(s, h...)
	} else {
		e, h := Buck(e)
		s = append(s, e...)
		s = append(s, l...)
		if len(h) > 0 {
			s = append(s, "")
			s = append(s, h...)
		}
	}

	return s
}

func (p *Parser) Consume(k TokenKind, e int) Token {
	t := p.State.Curr
	if p.State.Curr.Kind != k {
		_, file, line, _ := runtime.Caller(1)
		_, file, _ = strings.Cut(file, "nox")
		file = "nox" + file
		DieAt(p.Hecc(e), file, line)
	}
	p.LexWord()
	return t
}

func (p *Parser) Maybe(k TokenKind) Token {
	t := p.State.Curr
	if p.State.Curr.Kind == k {
		p.LexWord()
	}
	return t
}

func (p *Parser) Exists(k TokenKind) bool {
	if p.CurrKind() == k {
		p.Consume(k, 0)
		return true
	}
	return false
}

func (p *Parser) LinkNode(link Node, n Node) Node {
	link.NextIdx = n.SelfIdx
	p.Ast.UpdateNode(link)
	return n
}
