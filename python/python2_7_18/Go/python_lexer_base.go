/*
The MIT License (MIT)
Copyright (c) 2021 Robert Einhorn

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:
The above copyright notice and this permission notice shall be included in
all copies or substantial portions of the Software.
THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
THE SOFTWARE.
*/

/*
 *
 * Project      : A helper class for an ANTLR4 Python 2 lexer grammar that assists with indentation handling and print tokenization.
 *
 * Developed by : Robert Einhorn, robert.einhorn.hu@gmail.com
 *
 */

package parser

import (
	"fmt"
	"strings"

	"github.com/antlr4-go/antlr/v4"
)

// The default encoding for Python 2 source files without an encoding declaration (PEP 263)
const DEFAULT_ENCODING = "ASCII"
const TAB_LENGTH = 8
const ERR_TXT = " ERROR: "

type PythonLexerBase struct {
	*antlr.BaseLexer
	sourceEncoding string

	// Indentation handling
	indentationLengthStack lexerStack[int]

	// Queued tokens waiting to be emitted to the token stream
	pendingTokenQueue                      lexerStack[antlr.Token]
	previousPendingTokenType               int
	lastPendingTokenTypeFromDefaultChannel int

	// Parenthesis / bracket / brace counts
	openParenBracketBraceCount int

	// State flags for tracking a "from __future__ import ..." statement.
	is_from                               bool
	is_from_future                        bool
	is_from_future_import                 bool
	has_from_future_import_print_function bool

	// Current / lookahead tokens
	curToken antlr.Token
	laToken  antlr.Token
}

// The generated NewPythonLexer initializes the embedded BaseLexer directly.
// The remaining fields have the required Go zero values.
func (this *PythonLexerBase) Reset() {
	this.BaseLexer.Reset()
	this.init()
}

func (this *PythonLexerBase) init() {
	this.sourceEncoding = ""
	this.indentationLengthStack = nil
	this.pendingTokenQueue = nil
	this.previousPendingTokenType = 0
	this.lastPendingTokenTypeFromDefaultChannel = 0
	this.openParenBracketBraceCount = 0
	this.is_from = false
	this.is_from_future = false
	this.is_from_future_import = false
	this.has_from_future_import_print_function = false
	this.curToken = nil
	this.laToken = nil
}

/**
 * Sets the encoding to emit an ENCODING token at the start of the token stream.
 * Leave empty if not needed (e.g., when parsing from string).
 *
 * @param encoding the encoding (e.g., "utf-8"), or empty string to disable ENCODING token
 */
func (this *PythonLexerBase) SetEncoding(encoding string) {
	this.sourceEncoding = encoding
}

func (this *PythonLexerBase) NextToken() antlr.Token { // Reading the input stream until EOF is reached
	this.processCurrentToken()
	if this.pendingTokenQueue.isEmpty() {
		return nil // No pending tokens remain after EOF
	}
	return this.pendingTokenQueue.removeFirst() // Add the queued token to the token stream
}

func (this *PythonLexerBase) processCurrentToken() {
	if this.previousPendingTokenType == antlr.TokenEOF {
		return
	}

	this.setCurrentAndLookAheadTokens()
	if this.indentationLengthStack.isEmpty() { // We're at the first token
		this.handleStartOfInput()
	}

	switch this.curToken.GetTokenType() {
	case PythonLexerNEWLINE:
		this.handleNEWLINEtoken()
	case PythonLexerLPAR, PythonLexerLSQB, PythonLexerLBRACE:
		this.openParenBracketBraceCount++
		this.addPendingToken(this.curToken)
	case PythonLexerRPAR, PythonLexerRSQB, PythonLexerRBRACE:
		this.openParenBracketBraceCount--
		this.addPendingToken(this.curToken)
	case PythonLexerNAME:
		if this.is_from_future_import && this.curToken.GetText() == "print_function" {
			this.has_from_future_import_print_function = true
		} else if this.is_from && this.curToken.GetText() == "__future__" {
			this.is_from_future = true
		}
		this.addPendingToken(this.curToken)
	case PythonLexerPRINT:
		this.normalizePrintToken()
	case PythonLexerFROM:
		if !this.has_from_future_import_print_function {
			this.is_from = true
		}
		this.addPendingToken(this.curToken)
	case PythonLexerIMPORT:
		if this.is_from_future {
			this.is_from_future_import = true
		}
		this.addPendingToken(this.curToken)
	case PythonLexerSEMI:
		this.processEndOfFromStatement()
		this.addPendingToken(this.curToken)
	case PythonLexerERRORTOKEN:
		this.reportLexerError("token recognition error at: '" + this.curToken.GetText() + "'")
		this.addPendingToken(this.curToken)
	case antlr.TokenEOF:
		this.handleEOFtoken()
	default:
		this.addPendingToken(this.curToken)
	}
}

func (this *PythonLexerBase) setCurrentAndLookAheadTokens() {
	if this.laToken == nil {
		this.curToken = this.BaseLexer.NextToken()
	} else {
		this.curToken = this.laToken
	}

	if this.curToken.GetTokenType() == antlr.TokenEOF {
		this.laToken = this.curToken
	} else {
		this.laToken = this.BaseLexer.NextToken()
	}
}

// ===================== Leading‑Token Preprocessing =====================
// Handles BOM skipping, ENCODING token insertion, suppression of leading
// NEWLINE tokens, and validation of the first INDENT before normal token
// processing begins.

func (this *PythonLexerBase) handleStartOfInput() {
	// - initialize indent stack with a default 0 indentation length
	// - skip BOM token
	// - insert ENCODING token (if any)
	// - hide leading NEWLINE(s)
	// - insert leading INDENT if first statement is indented

	// The initial indentation length is never popped.
	this.indentationLengthStack.push(0)

	if this.curToken.GetTokenType() == PythonLexerBOM {
		this.setCurrentAndLookAheadTokens()
	}
	this.insertENCODINGtoken()

	for this.curToken.GetTokenType() != antlr.TokenEOF {
		if this.curToken.GetChannel() == antlr.TokenDefaultChannel {
			if this.curToken.GetTokenType() == PythonLexerNEWLINE {
				// all the NEWLINE tokens must be ignored before the first statement
				this.hideAndAddPendingToken(this.curToken)
			} else { // We're at the first statement
				this.insertLeadingIndentToken()
				return // continue the processing of the current token with processCurrentToken()
			}
		} else {
			this.addPendingToken(this.curToken) // it can be WS, EXPLICIT_LINE_JOINING or COMMENT token
		}
		this.setCurrentAndLookAheadTokens()
	}
	// continue the processing of the EOF token with processCurrentToken()
}

func (this *PythonLexerBase) insertENCODINGtoken() { // https://peps.python.org/pep-0263/
	if this.sourceEncoding == "" {
		return
	}

	encodingToken := createPythonToken(this.curToken,
		PythonLexerENCODING,      // tokenType
		antlr.TokenHiddenChannel, // channel
		0,                        // start
		0,                        // stop
		0,                        // line
		-1,                       // column
		this.sourceEncoding)      // text

	this.addPendingToken(encodingToken)
}

func (this *PythonLexerBase) insertLeadingIndentToken() {
	if this.previousPendingTokenType == PythonLexerWS {
		prevToken := this.pendingTokenQueue.peekLast()           // WS token
		if this.getIndentationLength(prevToken.GetText()) != 0 { // there is an "indentation" before the first statement
			errMsg := "first statement indented"
			this.reportLexerError(errMsg)
			// insert an INDENT token before the first statement to trigger an 'unexpected indent' error later in the parser
			this.createAndAddPendingToken(this.curToken, PythonLexerINDENT, ERR_TXT+errMsg)
		}
	}
}

func (this *PythonLexerBase) processEndOfFromStatement() {
	if this.is_from {
		this.is_from = false
		this.is_from_future = false
		this.is_from_future_import = false
	}
}

func (this *PythonLexerBase) normalizePrintToken() {
	if this.has_from_future_import_print_function {
		// Replace the PRINT token with a NAME token so "print" can be parsed as a function call
		this.createAndAddPendingToken(this.curToken, PythonLexerNAME, "print")
	} else {
		this.addPendingToken(this.curToken) // the PRINT token is kept as is
	}
}

// ===================== Indentation Handling =====================
// Processes NEWLINE tokens, computes indentation length from leading
// whitespace, manages the INDENT/DEDENT stack, emits the appropriate
// indentation tokens, and reports inconsistent dedentation.

func (this *PythonLexerBase) handleNEWLINEtoken() {
	if this.openParenBracketBraceCount == 0 {
		this.processEndOfFromStatement()
	} else if this.openParenBracketBraceCount > 0 {
		// We're in an implicit line joining, ignore the current NEWLINE token
		this.hideAndAddPendingToken(this.curToken)
		return
	}

	nlToken := copyPythonToken(this.curToken) // save the current NEWLINE token
	isLookingAhead := this.laToken.GetTokenType() == PythonLexerWS
	if isLookingAhead {
		this.setCurrentAndLookAheadTokens() // set the next two tokens
	}

	switch this.laToken.GetTokenType() {
	case PythonLexerNEWLINE, PythonLexerCOMMENT: // We're before a blank line or comment
		this.hideAndAddPendingToken(nlToken)
		if isLookingAhead {
			this.addPendingToken(this.curToken) // WS token
		}
	default:
		this.addPendingToken(nlToken)
		if isLookingAhead { // We're on a whitespace(s) followed by a statement
			this.addPendingToken(this.curToken) // WS token
			indentationLength := this.getIndentationLength(this.curToken.GetText())
			this.insertIndentOrDedentToken(indentationLength) // may insert INDENT token or DEDENT token(s)
		} else { // We're at a newline followed by a statement (there is no whitespace before the statement)
			this.insertIndentOrDedentToken(0) // may insert DEDENT token(s)
		}
	}
}

func (this *PythonLexerBase) insertIndentOrDedentToken(indentLength int) {
	prevIndentLength := this.indentationLengthStack.peek()
	if indentLength > prevIndentLength {
		this.createAndAddPendingToken(this.laToken, PythonLexerINDENT, "<INDENT>")
		this.indentationLengthStack.push(indentLength)
		return
	}

	for indentLength < prevIndentLength { // more than 1 DEDENT token may be inserted to the token stream
		this.indentationLengthStack.pop()
		prevIndentLength = this.indentationLengthStack.peek()
		if indentLength <= prevIndentLength {
			this.createAndAddPendingToken(this.laToken, PythonLexerDEDENT, "<DEDENT>")
		} else {
			this.reportError("inconsistent dedent")
		}
	}
}

func (this *PythonLexerBase) getIndentationLength(indentText string) int { // the indentText may contain spaces, tabs or form feeds
	length := 0
	if this.laToken.GetTokenType() != antlr.TokenEOF {
		for _, ch := range indentText {
			switch ch {
			case ' ': // space
				length++
			case '\t': // tab
				length += TAB_LENGTH - (length % TAB_LENGTH)
			case '\f': // form feed
				length = 0
			}
		}
	}
	return length
}

// ===================== Trailing‑Token Finalization =====================
// Handles end-of-input cleanup, including emission of remaining DEDENT tokens,
// final NEWLINE normalization, and generation of the EOF token to properly
// terminate the logical token stream.

func (this *PythonLexerBase) insertTrailingTokens() {
	switch this.lastPendingTokenTypeFromDefaultChannel {
	case PythonLexerNEWLINE, PythonLexerDEDENT:
	default: // insert an extra trailing NEWLINE token that serves as the end of the last statement
		this.createAndAddPendingToken(this.laToken, PythonLexerNEWLINE, "<NEWLINE>") // laToken is EOF
	}
	this.insertIndentOrDedentToken(0) // Now insert as much trailing DEDENT tokens as needed
}

func (this *PythonLexerBase) handleEOFtoken() {
	if this.lastPendingTokenTypeFromDefaultChannel > 0 {
		// there was a statement in the input (leading NEWLINE tokens are hidden)
		this.insertTrailingTokens()
	}
	this.addPendingToken(this.curToken)
}

// ===================== Pending‑Token Management =====================
// Manages the queue of pending tokens, including emission of normal and hidden
// tokens, preserving correct output order for the token stream.

func (this *PythonLexerBase) hideAndAddPendingToken(originalToken antlr.Token) {
	token := createPythonToken(originalToken, originalToken.GetTokenType(),
		antlr.TokenHiddenChannel /* channel */, originalToken.GetStart(), originalToken.GetStop(), originalToken.GetLine(), originalToken.GetColumn(), originalToken.GetText())
	this.addPendingToken(token)
}

func (this *PythonLexerBase) createAndAddPendingToken(originalToken antlr.Token, tokenType int, tokenText string) {
	token := createPythonToken(originalToken,
		tokenType, /* tokenType */
		antlr.TokenDefaultChannel /* channel */, originalToken.GetStart(),
		originalToken.GetStart()-1 /* stop */, originalToken.GetLine(), originalToken.GetColumn(),
		tokenText /* text */)

	this.addPendingToken(token)
}

func (this *PythonLexerBase) addPendingToken(token antlr.Token) {
	// save the last pending token type because the pendingTokenQueue can be empty by the nextToken()
	this.previousPendingTokenType = token.GetTokenType()
	if token.GetChannel() == antlr.TokenDefaultChannel {
		this.lastPendingTokenTypeFromDefaultChannel = this.previousPendingTokenType
	}
	this.pendingTokenQueue.addLast(token)
}

// ===================== Error Reporting & Diagnostics =====================
// Provides consistent lexer-level error reporting, including generation of
// ERRORTOKEN instances, construction of human-readable diagnostic messages,
// and insertion of error markers into the token stream to ensure that the
// parser receives accurate context for recovery.

func (this *PythonLexerBase) reportLexerError(errMsg string) {
	this.GetErrorListenerDispatch().SyntaxError(this, this.curToken.GetTokenType(), this.curToken.GetLine(), this.curToken.GetColumn(), " LEXER"+ERR_TXT+errMsg, nil)
}

func (this *PythonLexerBase) reportError(errMsg string) {
	this.reportLexerError(errMsg)
	this.createAndAddPendingToken(this.laToken, PythonLexerERRORTOKEN, ERR_TXT+errMsg)
	// the ERRORTOKEN also triggers a parser error
}

// SetInputStream also resets the Python-specific state.
func (this *PythonLexerBase) SetInputStream(input antlr.CharStream) {
	this.BaseLexer.SetInputStream(input)
	this.init()
}

// lexerStack stores the top at the end of the slice; the pending queue uses FIFO operations.
type lexerStack[T any] []T

func (s lexerStack[T]) isEmpty() bool { return len(s) == 0 }
func (s *lexerStack[T]) push(v T)     { *s = append(*s, v) }
func (s lexerStack[T]) peek() T       { return s[len(s)-1] }
func (s lexerStack[T]) peekLast() T   { return s.peek() }
func (s *lexerStack[T]) pop() T {
	v := (*s)[len(*s)-1]
	var zero T
	(*s)[len(*s)-1] = zero
	*s = (*s)[:len(*s)-1]
	return v
}
func (s *lexerStack[T]) addLast(v T) { s.push(v) }
func (s *lexerStack[T]) removeFirst() T {
	v := (*s)[0]
	var zero T
	(*s)[0] = zero
	*s = (*s)[1:]
	return v
}

// The public token factory sets all token metadata at construction time.
// The wrapper preserves explicit empty text, which the runtime otherwise
// treats as a request to retrieve text from the input stream.
type pythonCopiedToken struct {
	antlr.Token
	text string
}

var _ antlr.Token = (*pythonCopiedToken)(nil)

func createPythonToken(originalToken antlr.Token, tokenType, channel, start, stop, line, column int, text string) antlr.Token {
	token := antlr.CommonTokenFactoryDEFAULT.Create(originalToken.GetSource(),
		tokenType, text, channel, start, stop, line, column)
	token.SetTokenIndex(originalToken.GetTokenIndex())
	return &pythonCopiedToken{Token: token, text: text}
}

func copyPythonToken(t antlr.Token) antlr.Token {
	return createPythonToken(t, t.GetTokenType(), t.GetChannel(), t.GetStart(),
		t.GetStop(), t.GetLine(), t.GetColumn(), t.GetText())
}

func (t *pythonCopiedToken) GetText() string { return t.text }
func (t *pythonCopiedToken) SetText(text string) {
	t.text = text
	t.Token.SetText(text)
}

func (t *pythonCopiedToken) String() string {
	text := strings.NewReplacer("\n", "\\n", "\r", "\\r", "\t", "\\t").Replace(t.GetText())
	channel := ""
	if t.GetChannel() > 0 {
		channel = fmt.Sprintf(",channel=%d", t.GetChannel())
	}
	return fmt.Sprintf("[@%d,%d:%d='%s',<%d>%s,%d:%d]", t.GetTokenIndex(),
		t.GetStart(), t.GetStop(), text, t.GetTokenType(), channel, t.GetLine(), t.GetColumn())
}
