// A port of CSharp/CSharpLexerBase.cs. Keep the two in step: change both, in the same way.
// The comments that explain the scanning are in the C# version.

package parser

import (
	"os"
	"strings"

	"github.com/antlr4-go/antlr/v4"
)

type csPart int

const (
	csPartText csPart = iota
	csPartHole
	csPartFormat
)

type csFrame struct {
	dollars   int
	verbatim  bool
	quotes    int
	multiLine bool
	part      csPart
	depth     int
}

func (f *csFrame) raw() bool { return f.quotes > 0 }

type CSharpLexerBase struct {
	*antlr.BaseLexer

	frames []*csFrame

	// Preprocessor state
	initialized bool
	pending     []antlr.Token
	symbols     map[string]bool
	condition   []bool
	taken       []bool

	exprTokens []antlr.Token
	epos       int
}

// The generated constructor cannot call into the base, so the state is set up on first use.
func (l *CSharpLexerBase) ensureInit() {
	if l.initialized {
		return
	}
	l.initialized = true
	l.symbols = make(map[string]bool)
	// --DSYM or --DSYM;SYM2 among the program's arguments (mirrors csc /define:)
	for _, arg := range os.Args {
		if strings.HasPrefix(arg, "--D") {
			for _, sym := range strings.Split(arg[3:], ";") {
				if sym != "" {
					l.symbols[sym] = true
				}
			}
		}
	}
}

func (l *CSharpLexerBase) input() antlr.CharStream {
	return l.GetInputStream().(antlr.CharStream)
}

// -------------------------------------------------------------------------
// Strings that rules alone cannot express (see the C# version)
// -------------------------------------------------------------------------

func (l *CSharpLexerBase) OnInterpolatedStringStart() {
	frame := &csFrame{}
	for _, c := range l.GetText() {
		switch c {
		case '$':
			frame.dollars++
		case '@':
			frame.verbatim = true
		case '"':
			frame.quotes++
		}
	}
	if frame.quotes < 3 {
		frame.quotes = 0
	}
	if frame.raw() {
		frame.multiLine = l.restOfLineIsBlank()
	}
	l.frames = append(l.frames, frame)
}

func (l *CSharpLexerBase) OnRawStringStart() {
	quotes := len(l.GetText())
	multiLine := l.restOfLineIsBlank()
	in := l.input()
	for {
		c := in.LA(1)
		if c == antlr.TokenEOF {
			l.reportError("Unterminated raw string literal.")
			return
		}
		if !multiLine && csIsNewLine(c) {
			l.reportError("Newline in a single-line raw string literal.")
			return
		}
		if c == '"' {
			n := l.run('"')
			if n >= quotes {
				if n > quotes {
					l.reportError("The raw string literal has more closing quotes than opening quotes.")
				}
				l.consumeChars(n)
				if (in.LA(1) == 'u' || in.LA(1) == 'U') && in.LA(2) == '8' {
					l.consumeChars(2)
				}
				return
			}
			l.consumeChars(n)
			continue
		}
		l.consumeChars(1)
	}
}

func (l *CSharpLexerBase) restOfLineIsBlank() bool {
	in := l.input()
	for i := 1; ; i++ {
		c := in.LA(i)
		if c == antlr.TokenEOF || csIsNewLine(c) {
			return true
		}
		if c != ' ' && c != '\t' && c != 0x0B && c != '\f' {
			return false
		}
	}
}

func csIsNewLine(c int) bool {
	return c == '\r' || c == '\n' || c == 0x85 || c == 0x2028 || c == 0x2029
}

func (l *CSharpLexerBase) run(c int) int {
	in := l.input()
	n := 0
	for in.LA(n+1) == c {
		n++
	}
	return n
}

func (l *CSharpLexerBase) consumeChars(n int) {
	in := l.input()
	for i := 0; i < n; i++ {
		l.Interpreter.Consume(in)
	}
}

func (l *CSharpLexerBase) reportError(message string) {
	l.GetErrorListenerDispatch().SyntaxError(l, nil, l.GetLine(), l.GetCharPositionInLine(), message, nil)
}

func (l *CSharpLexerBase) makeToken(ttype, start, line, column, channel int) antlr.Token {
	return l.GetTokenFactory().Create(l.GetTokenSourceCharStreamPair(), ttype, "", channel,
		start, l.input().Index()-1, line, column)
}

func (l *CSharpLexerBase) makeDefaultToken(ttype, start, line, column int) antlr.Token {
	return l.makeToken(ttype, start, line, column, antlr.TokenDefaultChannel)
}

func (l *CSharpLexerBase) position() (int, int, int) {
	return l.input().Index(), l.GetLine(), l.GetCharPositionInLine()
}

func (l *CSharpLexerBase) popFrame() {
	l.frames = l.frames[:len(l.frames)-1]
}

func (l *CSharpLexerBase) nextInString(frame *csFrame) antlr.Token {
	switch frame.part {
	case csPartText:
		return l.scanText(frame)
	case csPartFormat:
		return l.scanFormat(frame)
	}
	if frame.depth > 0 {
		return nil
	}
	in := l.input()
	c := in.LA(1)
	if c == '}' {
		start, line, column := l.position()
		need := 1
		if frame.raw() {
			need = frame.dollars
		}
		n := l.run('}')
		if n < need {
			l.reportError("The interpolation is closed by too few '}'.")
		}
		if n < need {
			l.consumeChars(n)
		} else {
			l.consumeChars(need)
		}
		frame.part = csPartText
		return l.makeDefaultToken(CSharpLexerINTERPOLATION_CLOSE, start, line, column)
	}
	if c == ':' && in.LA(2) != ':' {
		start, line, column := l.position()
		l.consumeChars(1)
		frame.part = csPartFormat
		return l.makeDefaultToken(CSharpLexerCOLON, start, line, column)
	}
	return nil
}

func (l *CSharpLexerBase) scanText(frame *csFrame) antlr.Token {
	in := l.input()
	start, line, column := l.position()
	for {
		c := in.LA(1)
		empty := in.Index() == start
		if c == antlr.TokenEOF {
			if !empty {
				return l.makeDefaultToken(CSharpLexerINTERPOLATED_TEXT, start, line, column)
			}
			l.reportError("Unterminated interpolated string.")
			l.popFrame()
			return l.makeDefaultToken(CSharpLexerINTERPOLATED_STRING_END, start, line, column)
		}
		if frame.raw() {
			if c == '"' {
				n := l.run('"')
				if n < frame.quotes {
					l.consumeChars(n)
					continue
				}
				if !empty {
					return l.makeDefaultToken(CSharpLexerINTERPOLATED_TEXT, start, line, column)
				}
				if n > frame.quotes {
					l.reportError("The raw string literal has more closing quotes than opening quotes.")
				}
				l.consumeChars(n)
				l.popFrame()
				return l.makeDefaultToken(CSharpLexerINTERPOLATED_STRING_END, start, line, column)
			}
			if c == '{' {
				n := l.run('{')
				if n < frame.dollars {
					l.consumeChars(n)
					continue
				}
				if n-frame.dollars >= frame.dollars {
					l.reportError("Too many '{' for the number of '$' in the raw string literal.")
				}
				if n > frame.dollars {
					l.consumeChars(n - frame.dollars)
					continue
				}
				if !empty {
					return l.makeDefaultToken(CSharpLexerINTERPOLATED_TEXT, start, line, column)
				}
				l.consumeChars(n)
				frame.part = csPartHole
				frame.depth = 0
				return l.makeDefaultToken(CSharpLexerINTERPOLATION_OPEN, start, line, column)
			}
			if c == '}' {
				n := l.run('}')
				if n >= frame.dollars {
					l.reportError("Too many '}' for the number of '$' in the raw string literal.")
				}
				l.consumeChars(n)
				continue
			}
			if !frame.multiLine && csIsNewLine(c) {
				l.reportError("Newline in a single-line raw string literal.")
				return l.endAfterError(start, line, column)
			}
			l.consumeChars(1)
			continue
		}
		if c == '"' {
			if frame.verbatim && in.LA(2) == '"' {
				l.consumeChars(2)
				continue
			}
			if !empty {
				return l.makeDefaultToken(CSharpLexerINTERPOLATED_TEXT, start, line, column)
			}
			l.consumeChars(1)
			l.popFrame()
			return l.makeDefaultToken(CSharpLexerINTERPOLATED_STRING_END, start, line, column)
		}
		if c == '{' {
			if in.LA(2) == '{' {
				l.consumeChars(2)
				continue
			}
			if !empty {
				return l.makeDefaultToken(CSharpLexerINTERPOLATED_TEXT, start, line, column)
			}
			l.consumeChars(1)
			frame.part = csPartHole
			frame.depth = 0
			return l.makeDefaultToken(CSharpLexerINTERPOLATION_OPEN, start, line, column)
		}
		if c == '}' {
			if in.LA(2) != '}' {
				l.reportError("A '}' in an interpolated string must be doubled.")
				l.consumeChars(1)
			} else {
				l.consumeChars(2)
			}
			continue
		}
		if !frame.verbatim && c == '\\' {
			l.consumeEscape()
			continue
		}
		if !frame.verbatim && csIsNewLine(c) {
			l.reportError("Newline in an interpolated string.")
			return l.endAfterError(start, line, column)
		}
		l.consumeChars(1)
	}
}

func (l *CSharpLexerBase) endAfterError(start, line, column int) antlr.Token {
	l.popFrame()
	if l.input().Index() == start {
		return l.makeDefaultToken(CSharpLexerINTERPOLATED_STRING_END, start, line, column)
	}
	return l.makeDefaultToken(CSharpLexerINTERPOLATED_TEXT, start, line, column)
}

func (l *CSharpLexerBase) scanFormat(frame *csFrame) antlr.Token {
	in := l.input()
	start, line, column := l.position()
	for {
		c := in.LA(1)
		if c == antlr.TokenEOF || c == '}' {
			break
		}
		if !frame.raw() && !frame.verbatim && csIsNewLine(c) {
			break
		}
		if !frame.raw() && c == '{' {
			l.reportError("A '{' is not allowed in the format of an interpolation.")
		}
		if !frame.raw() && c == '"' && !(frame.verbatim && in.LA(2) == '"') {
			break
		}
		if c == '"' && frame.verbatim && !frame.raw() {
			l.consumeChars(2)
		} else {
			l.consumeChars(1)
		}
	}
	frame.part = csPartHole
	frame.depth = 0
	if in.Index() == start {
		return l.NextToken()
	}
	return l.makeDefaultToken(CSharpLexerINTERPOLATION_FORMAT, start, line, column)
}

func (l *CSharpLexerBase) consumeEscape() {
	in := l.input()
	c := in.LA(2)
	if c >= 0 && c < 0x80 && strings.ContainsRune("'\"\\0abefnrtv", rune(c)) {
		l.consumeChars(2)
		return
	}
	if c == 'x' {
		l.consumeChars(2)
		n := 0
		for n < 4 && csIsHex(in.LA(1)) {
			l.consumeChars(1)
			n++
		}
		if n == 0 {
			l.reportError("Invalid escape sequence.")
		}
		return
	}
	if c == 'u' || c == 'U' {
		want := 4
		if c == 'U' {
			want = 8
		}
		l.consumeChars(2)
		for i := 0; i < want; i++ {
			if !csIsHex(in.LA(1)) {
				l.reportError("Invalid escape sequence.")
				return
			}
			l.consumeChars(1)
		}
		return
	}
	l.reportError("Invalid escape sequence.")
	if c == antlr.TokenEOF {
		l.consumeChars(1)
	} else {
		l.consumeChars(2)
	}
}

func csIsHex(c int) bool {
	return (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
}

func (l *CSharpLexerBase) trackDepth(token antlr.Token) {
	if len(l.frames) == 0 {
		return
	}
	frame := l.frames[len(l.frames)-1]
	if frame.part != csPartHole {
		return
	}
	switch token.GetTokenType() {
	case CSharpLexerOPEN_PARENS, CSharpLexerOPEN_BRACKET, CSharpLexerOPEN_BRACE:
		frame.depth++
	case CSharpLexerCLOSE_PARENS, CSharpLexerCLOSE_BRACKET, CSharpLexerCLOSE_BRACE:
		if frame.depth > 0 {
			frame.depth--
		}
	}
}

// -------------------------------------------------------------------------
// Preprocessor
// -------------------------------------------------------------------------

func (l *CSharpLexerBase) isActive() bool {
	return len(l.condition) == 0 || l.condition[len(l.condition)-1]
}

// NextToken scans the text of strings and intercepts DIRECTIVE-channel tokens.
func (l *CSharpLexerBase) NextToken() antlr.Token {
	l.ensureInit()
	if len(l.pending) > 0 {
		tok := l.pending[0]
		l.pending = l.pending[1:]
		return tok
	}

	if len(l.frames) > 0 {
		if inString := l.nextInString(l.frames[len(l.frames)-1]); inString != nil {
			return inString
		}
	}

	tok := l.BaseLexer.NextToken()
	l.trackDepth(tok)

	if tok.GetChannel() == CSharpLexerDIRECTIVE {
		var skipped antlr.Token
		switch tok.GetTokenType() {
		case CSharpLexerDEFINE:
			l.handleDefine()
		case CSharpLexerUNDEF:
			l.handleUndef()
		case CSharpLexerIF:
			skipped = l.handleIf()
		case CSharpLexerELIF:
			skipped = l.handleElif()
		case CSharpLexerELSE:
			skipped = l.handleElse()
		case CSharpLexerENDIF:
			l.handleEndif()
		}
		if skipped != nil {
			l.pending = append(l.pending, skipped)
		}
	}

	return tok
}

func (l *CSharpLexerBase) handleDefine() {
	sym := csSymbolFromLine(l.collectLine())
	if l.isActive() && sym != "" {
		l.symbols[sym] = true
	}
}

func (l *CSharpLexerBase) handleUndef() {
	sym := csSymbolFromLine(l.collectLine())
	if l.isActive() && sym != "" {
		delete(l.symbols, sym)
	}
}

func (l *CSharpLexerBase) popBool(stack *[]bool) (bool, bool) {
	if len(*stack) == 0 {
		return false, false
	}
	v := (*stack)[len(*stack)-1]
	*stack = (*stack)[:len(*stack)-1]
	return v, true
}

func (l *CSharpLexerBase) handleIf() antlr.Token {
	line := l.collectLine()
	result := l.isActive() && l.evaluate(line)
	l.condition = append(l.condition, result)
	l.taken = append(l.taken, result)
	if result {
		return nil
	}
	return l.skipFalseBlock()
}

func (l *CSharpLexerBase) handleElif() antlr.Token {
	line := l.collectLine()
	alreadyTaken, _ := l.popBool(&l.taken)
	l.popBool(&l.condition)
	result := !alreadyTaken && l.isActive() && l.evaluate(line)
	l.condition = append(l.condition, result)
	l.taken = append(l.taken, alreadyTaken || result)
	if result {
		return nil
	}
	return l.skipFalseBlock()
}

func (l *CSharpLexerBase) handleElse() antlr.Token {
	l.collectLine()
	alreadyTaken, _ := l.popBool(&l.taken)
	l.popBool(&l.condition)
	result := !alreadyTaken && l.isActive()
	l.condition = append(l.condition, result)
	l.taken = append(l.taken, true)
	if result {
		return nil
	}
	return l.skipFalseBlock()
}

func (l *CSharpLexerBase) handleEndif() {
	l.collectLine()
	l.popBool(&l.condition)
	l.popBool(&l.taken)
}

func (l *CSharpLexerBase) collectLine() []antlr.Token {
	var tokens []antlr.Token
	for {
		t := l.BaseLexer.NextToken()
		if t.GetChannel() != antlr.TokenHiddenChannel && t.GetChannel() != CSharpLexerCOMMENTS_CHANNEL {
			tokens = append(tokens, t)
		}
		if t.GetTokenType() == CSharpLexerDIRECTIVE_NEW_LINE || t.GetTokenType() == antlr.TokenEOF {
			break
		}
	}
	return tokens
}

func csSymbolFromLine(line []antlr.Token) string {
	for _, t := range line {
		if t.GetTokenType() == CSharpLexerCONDITIONAL_SYMBOL {
			return t.GetText()
		}
	}
	return ""
}

func (l *CSharpLexerBase) skipFalseBlock() antlr.Token {
	in := l.input()
	depth := 1
	atLineStart := true
	start, startLine, startColumn := l.position()

	for {
		c := in.LA(1)
		if c == antlr.TokenEOF {
			break
		}
		if csIsNewLine(c) {
			if c == '\r' && in.LA(2) == '\n' {
				l.consumeChars(2)
			} else {
				l.consumeChars(1)
			}
			atLineStart = true
			continue
		}
		if atLineStart && (c == ' ' || c == '\t') {
			l.consumeChars(1)
			continue
		}
		if atLineStart && c == '#' {
			kw := l.peekKeyword()
			if kw == "if" {
				depth++
			} else if kw == "endif" {
				depth--
				if depth == 0 {
					break
				}
			} else if (kw == "else" || kw == "elif") && depth == 1 {
				break
			}
		}
		atLineStart = false
		l.consumeChars(1)
	}

	return l.makeToken(CSharpLexerSKIPPED_SECTION, start, startLine, startColumn, antlr.TokenHiddenChannel)
}

func (l *CSharpLexerBase) peekKeyword() string {
	in := l.input()
	i := 2
	for in.LA(i) == ' ' || in.LA(i) == '\t' {
		i++
	}
	var sb strings.Builder
	for {
		c := in.LA(i)
		if !((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')) {
			break
		}
		sb.WriteRune(rune(c))
		i++
	}
	return sb.String()
}

func (l *CSharpLexerBase) evaluate(tokens []antlr.Token) bool {
	l.exprTokens = tokens
	l.epos = 0
	return l.parseOr()
}

func (l *CSharpLexerBase) peekType() int {
	if l.epos < len(l.exprTokens) {
		t := l.exprTokens[l.epos].GetTokenType()
		if t != CSharpLexerDIRECTIVE_NEW_LINE && t != antlr.TokenEOF {
			return t
		}
	}
	return -1
}

func (l *CSharpLexerBase) eConsume() antlr.Token {
	t := l.exprTokens[l.epos]
	l.epos++
	return t
}

func (l *CSharpLexerBase) parseOr() bool {
	v := l.parseAnd()
	for l.peekType() == CSharpLexerOP_OR {
		l.eConsume()
		r := l.parseAnd()
		v = r || v
	}
	return v
}

func (l *CSharpLexerBase) parseAnd() bool {
	v := l.parseEq()
	for l.peekType() == CSharpLexerOP_AND {
		l.eConsume()
		r := l.parseEq()
		v = r && v
	}
	return v
}

func (l *CSharpLexerBase) parseEq() bool {
	v := l.parseUnary()
	if l.peekType() == CSharpLexerOP_EQ {
		l.eConsume()
		return v == l.parseUnary()
	}
	if l.peekType() == CSharpLexerOP_NE {
		l.eConsume()
		return v != l.parseUnary()
	}
	return v
}

func (l *CSharpLexerBase) parseUnary() bool {
	if l.peekType() == CSharpLexerBANG {
		l.eConsume()
		return !l.parseUnary()
	}
	return l.parsePrimary()
}

func (l *CSharpLexerBase) parsePrimary() bool {
	t := l.peekType()
	if t == CSharpLexerTRUE {
		l.eConsume()
		return true
	}
	if t == CSharpLexerFALSE {
		l.eConsume()
		return false
	}
	if t == CSharpLexerCONDITIONAL_SYMBOL {
		return l.symbols[l.eConsume().GetText()]
	}
	if t == CSharpLexerOPEN_PARENS {
		l.eConsume()
		v := l.parseOr()
		if l.peekType() == CSharpLexerCLOSE_PARENS {
			l.eConsume()
		}
		return v
	}
	return false
}
