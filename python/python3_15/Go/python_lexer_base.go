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
 * Project : A helper class for an ANTLR4 Python lexer grammar that assists in tokenizing indentation,
 *           interpolated strings, and encoding declaration.
 *
 * Developed by : Robert Einhorn, robert.einhorn.hu@gmail.com
 *
 */

package parser

import (
	"fmt"
	"strconv"
	"strings"

	"github.com/antlr4-go/antlr/v4"
)

const DEFAULT_ENCODING = "utf-8"
const TAB_LENGTH = 8
const ERR_TXT = " ERROR: "

var LEXER_MODES_FOR_ISTRING_START = map[string]int{
	"f'":       PythonLexerSQ1__FSTRING_MODE,
	"rf'":      PythonLexerSQ1R_FSTRING_MODE,
	"fr'":      PythonLexerSQ1R_FSTRING_MODE,
	"f\"":      PythonLexerDQ1__FSTRING_MODE,
	"rf\"":     PythonLexerDQ1R_FSTRING_MODE,
	"fr\"":     PythonLexerDQ1R_FSTRING_MODE,
	"f'''":     PythonLexerSQ3__FSTRING_MODE,
	"rf'''":    PythonLexerSQ3R_FSTRING_MODE,
	"fr'''":    PythonLexerSQ3R_FSTRING_MODE,
	"f\"\"\"":  PythonLexerDQ3__FSTRING_MODE,
	"rf\"\"\"": PythonLexerDQ3R_FSTRING_MODE,
	"fr\"\"\"": PythonLexerDQ3R_FSTRING_MODE,
	"t'":       PythonLexerSQ1__TSTRING_MODE,
	"rt'":      PythonLexerSQ1R_TSTRING_MODE,
	"tr'":      PythonLexerSQ1R_TSTRING_MODE,
	"t\"":      PythonLexerDQ1__TSTRING_MODE,
	"rt\"":     PythonLexerDQ1R_TSTRING_MODE,
	"tr\"":     PythonLexerDQ1R_TSTRING_MODE,
	"t'''":     PythonLexerSQ3__TSTRING_MODE,
	"rt'''":    PythonLexerSQ3R_TSTRING_MODE,
	"tr'''":    PythonLexerSQ3R_TSTRING_MODE,
	"t\"\"\"":  PythonLexerDQ3__TSTRING_MODE,
	"rt\"\"\"": PythonLexerDQ3R_TSTRING_MODE,
	"tr\"\"\"": PythonLexerDQ3R_TSTRING_MODE,
}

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
	parenOrBracketOpenedStack  lexerStack[int]
	braceExpressionStack       lexerStack[string]
	lastClosedBraceExpression  string

	// Current interpolated STRING_MIDDLE token type (FSTRING_MIDDLE or TSTRING_MIDDLE)
	activeInterpolatedStringMiddleTokenType int

	// We reimplement mode/modeStack because not all runtimes expose _mode/_modeStack
	currentLexerMode int
	lexerModeStack   lexerStack[int]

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
	this.parenOrBracketOpenedStack = nil
	this.braceExpressionStack = nil
	this.lastClosedBraceExpression = ""
	this.activeInterpolatedStringMiddleTokenType = 0
	this.currentLexerMode = antlr.LexerDefaultMode
	this.lexerModeStack = nil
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
		return this.curToken // Repeated EOF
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
	case PythonLexerFSTRING_MIDDLE, PythonLexerTSTRING_MIDDLE:
		this.handleISTRING_MIDDLEtokenWithDoubleBrace() // does not affect the opened field
		this.addPendingToken(this.curToken)
	case PythonLexerCOLONEQUAL:
		this.handleCOLONEQUALtokenInIString()
	case PythonLexerERRORTOKEN:
		this.reportLexerError("token recognition error at: '" + this.curToken.GetText() + "'")
		this.addPendingToken(this.curToken)
	case antlr.TokenEOF:
		this.handleEOFtoken()
	default:
		this.addPendingToken(this.curToken)
	}
	this.handleFORMAT_SPECIFICATION_MODE()
}

func (this *PythonLexerBase) setCurrentAndLookAheadTokens() {
	if this.laToken == nil {
		this.curToken = this.BaseLexer.NextToken()
	} else {
		this.curToken = this.laToken
	}

	this.normalizeCurToken() // Do not use laToken in this method or any of its submethods — it hasn't been set yet!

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

// ===================== Indentation Handling =====================
// Processes NEWLINE tokens, computes indentation length from leading
// whitespace, manages the INDENT/DEDENT stack, emits the appropriate
// indentation tokens, and detects inconsistent mixing of tabs and spaces

func (this *PythonLexerBase) handleNEWLINEtoken() {
	if !this.lexerModeStack.isEmpty() { // for multi line f/t-string literals
		this.addPendingToken(this.curToken)
		return
	}

	if this.openParenBracketBraceCount > 0 { // We're in an implicit line joining, ignore the current NEWLINE token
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

// ===================== IString Processing =====================
// Handles f- and t-string interpolation, including prefix detection,
// ISTRING_MIDDLE token rewriting, escaped brace handling ({{ and }}),
// quote+brace boundary cases, format-specifier mode transitions,
// and brace-expression accumulation inside interpolated segments.

func (this *PythonLexerBase) normalizeCurToken() {
	switch this.curToken.GetTokenType() {
	case PythonLexerFSTRING_START:
		this.activeInterpolatedStringMiddleTokenType = PythonLexerFSTRING_MIDDLE
		this.setLexerModeByISTRING_STARTtoken()
		return
	case PythonLexerTSTRING_START:
		this.activeInterpolatedStringMiddleTokenType = PythonLexerTSTRING_MIDDLE
		this.setLexerModeByISTRING_STARTtoken()
		return
	case PythonLexerFSTRING_MIDDLE, PythonLexerTSTRING_MIDDLE:
		this.handleISTRING_MIDDLEtokenWithQuoteAndLBrace() // affect the opened field
		switch this.curToken.GetTokenType() {
		case PythonLexerFSTRING_MIDDLE, PythonLexerTSTRING_MIDDLE:
			return // No curToken exchange happened
		}
	case PythonLexerFSTRING_END, PythonLexerTSTRING_END:
		this.popLexerMode()
		return
	default:
		if this.lexerModeStack.isEmpty() {
			return // Not in f/t-string mode
		}
	}
	this.processBraceExpression()
}

func (this *PythonLexerBase) processBraceExpression() {
	switch this.curToken.GetTokenType() { // the following tokens can only come from default mode (after an LBRACE in f/t-string)
	case PythonLexerNEWLINE:
		// append the current brace expression with the current newline
		this.appendToBraceExpression(this.curToken.GetText())
		originalToken := this.curToken
		nlToken := createPythonToken(originalToken, originalToken.GetTokenType(),
			antlr.TokenHiddenChannel /* channel */, originalToken.GetStart(), originalToken.GetStop(), originalToken.GetLine(), originalToken.GetColumn(), originalToken.GetText())
		this.curToken = nlToken
	case PythonLexerLBRACE:
		// the outermost brace expression cannot be a dictionary comprehension or a set comprehension
		this.braceExpressionStack.push("{")
		this.parenOrBracketOpenedStack.push(0)
		this.pushLexerMode(antlr.LexerDefaultMode)
	case PythonLexerLPAR, PythonLexerLSQB:
		// append the current brace expression with a "(" or a "["
		this.appendToBraceExpression(this.curToken.GetText())
		// https://peps.python.org/pep-0498/#lambdas-inside-expressions
		this.incrementBraceDepth()
	case PythonLexerRPAR, PythonLexerRSQB:
		// append the current brace expression with a ")" or a "]"
		this.appendToBraceExpression(this.curToken.GetText())
		this.decrementBraceDepth()
	case PythonLexerCOLON, PythonLexerCOLONEQUAL:
		// append the current brace expression with a ":" or a ":="
		this.appendToBraceExpression(this.curToken.GetText())
		this.setLexerModeByCOLONorCOLONEQUALtoken()
	case PythonLexerRBRACE:
		this.setLexerModeAfterRBRACEtoken()
	default:
		// append the current brace expression with the current token text
		this.appendToBraceExpression(this.curToken.GetText())
	}
}

func (this *PythonLexerBase) appendToBraceExpression(text string) {
	if this.braceExpressionStack.isEmpty() {
		panic("Cannot append to brace expression: stack is empty. (detected at line " + strconv.Itoa(this.curToken.GetLine()) + ")")
	}

	top := this.braceExpressionStack.pop()
	this.braceExpressionStack.push(top + text)
}

func (this *PythonLexerBase) incrementBraceDepth() { // increment the last element
	if this.parenOrBracketOpenedStack.isEmpty() {
		panic("Cannot increment brace depth. (detected at line " + strconv.Itoa(this.curToken.GetLine()) + ")")
	}

	this.parenOrBracketOpenedStack.push(this.parenOrBracketOpenedStack.pop() + 1)
}

func (this *PythonLexerBase) decrementBraceDepth() { // decrement the last element
	if this.parenOrBracketOpenedStack.isEmpty() {
		panic("Cannot decrement brace depth: stack is empty. (detected at line " + strconv.Itoa(this.curToken.GetLine()) + ")")
	}

	top := this.parenOrBracketOpenedStack.pop()
	if top <= 0 {
		panic("Cannot decrement brace depth: depth is already zero. (detected at line " + strconv.Itoa(this.curToken.GetLine()) + ")")
	}

	this.parenOrBracketOpenedStack.push(top - 1)
}

func (this *PythonLexerBase) setLexerModeAfterRBRACEtoken() {
	switch this.currentLexerMode {
	case antlr.LexerDefaultMode:
		this.popLexerMode()
		this.popByBRACE()
	case PythonLexerSQ1__FSTRING_FORMAT_SPECIFICATION_MODE,
		PythonLexerSQ1__TSTRING_FORMAT_SPECIFICATION_MODE,
		PythonLexerSQ1R_FSTRING_FORMAT_SPECIFICATION_MODE,
		PythonLexerSQ1R_TSTRING_FORMAT_SPECIFICATION_MODE,
		PythonLexerDQ1__FSTRING_FORMAT_SPECIFICATION_MODE,
		PythonLexerDQ1__TSTRING_FORMAT_SPECIFICATION_MODE,
		PythonLexerDQ1R_FSTRING_FORMAT_SPECIFICATION_MODE,
		PythonLexerDQ1R_TSTRING_FORMAT_SPECIFICATION_MODE,
		PythonLexerSQ3__FSTRING_FORMAT_SPECIFICATION_MODE,
		PythonLexerSQ3__TSTRING_FORMAT_SPECIFICATION_MODE,
		PythonLexerSQ3R_FSTRING_FORMAT_SPECIFICATION_MODE,
		PythonLexerSQ3R_TSTRING_FORMAT_SPECIFICATION_MODE,
		PythonLexerDQ3__FSTRING_FORMAT_SPECIFICATION_MODE,
		PythonLexerDQ3__TSTRING_FORMAT_SPECIFICATION_MODE,
		PythonLexerDQ3R_FSTRING_FORMAT_SPECIFICATION_MODE,
		PythonLexerDQ3R_TSTRING_FORMAT_SPECIFICATION_MODE:
		this.popLexerMode()
		this.popLexerMode()
		this.popByBRACE()
	default:
		this.reportLexerError("f-string: single '}' is not allowed")
	}
}

func (this *PythonLexerBase) setLexerModeByISTRING_STARTtoken() { // ISTRING = interpolated string (FSTRING or TSTRING)
	interpolatedStringPrefix := strings.ToLower(this.curToken.GetText())
	newLexerMode, ok := LEXER_MODES_FOR_ISTRING_START[interpolatedStringPrefix]
	if ok {
		this.pushLexerMode(newLexerMode)
	} else {
		this.reportLexerError("internal error: unknown interpolated string literal prefix: " + this.curToken.GetText())
	}
}

func (this *PythonLexerBase) setLexerModeByCOLONorCOLONEQUALtoken() {
	if this.parenOrBracketOpenedStack.isEmpty() {
		panic("Cannot peek brace depth: stack is empty. (detected at line " + strconv.Itoa(this.curToken.GetLine()) + ")")
	}

	// Exit early when the current lexer mode indicates an open parenthesis/bracket
	opened := this.parenOrBracketOpenedStack.peek() != 0
	if opened {
		return
	}

	if this.lexerModeStack.isEmpty() {
		panic("Cannot peek lexer mode: stack is empty. (detected at line " + strconv.Itoa(this.curToken.GetLine()) + ")")
	}

	// COLONEQUAL token will be replaced with a COLON token in processCurrentToken()
	prevLexerMode := this.lexerModeStack.peek()
	switch prevLexerMode { // check the previous lexer mode (the current is DEFAULT_MODE)
	case PythonLexerSQ1__FSTRING_MODE, PythonLexerSQ1__FSTRING_FORMAT_SPECIFICATION_MODE:
		this.pushLexerMode(PythonLexerSQ1__FSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
	case PythonLexerSQ1__TSTRING_MODE, PythonLexerSQ1__TSTRING_FORMAT_SPECIFICATION_MODE:
		this.pushLexerMode(PythonLexerSQ1__TSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
	case PythonLexerSQ1R_FSTRING_MODE, PythonLexerSQ1R_FSTRING_FORMAT_SPECIFICATION_MODE:
		this.pushLexerMode(PythonLexerSQ1R_FSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
	case PythonLexerSQ1R_TSTRING_MODE, PythonLexerSQ1R_TSTRING_FORMAT_SPECIFICATION_MODE:
		this.pushLexerMode(PythonLexerSQ1R_TSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
	case PythonLexerDQ1__FSTRING_MODE, PythonLexerDQ1__FSTRING_FORMAT_SPECIFICATION_MODE:
		this.pushLexerMode(PythonLexerDQ1__FSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
	case PythonLexerDQ1__TSTRING_MODE, PythonLexerDQ1__TSTRING_FORMAT_SPECIFICATION_MODE:
		this.pushLexerMode(PythonLexerDQ1__TSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
	case PythonLexerDQ1R_FSTRING_MODE, PythonLexerDQ1R_FSTRING_FORMAT_SPECIFICATION_MODE:
		this.pushLexerMode(PythonLexerDQ1R_FSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
	case PythonLexerDQ1R_TSTRING_MODE, PythonLexerDQ1R_TSTRING_FORMAT_SPECIFICATION_MODE:
		this.pushLexerMode(PythonLexerDQ1R_TSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
	case PythonLexerSQ3__FSTRING_MODE, PythonLexerSQ3__FSTRING_FORMAT_SPECIFICATION_MODE:
		this.pushLexerMode(PythonLexerSQ3__FSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
	case PythonLexerSQ3__TSTRING_MODE, PythonLexerSQ3__TSTRING_FORMAT_SPECIFICATION_MODE:
		this.pushLexerMode(PythonLexerSQ3__TSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
	case PythonLexerSQ3R_FSTRING_MODE, PythonLexerSQ3R_FSTRING_FORMAT_SPECIFICATION_MODE:
		this.pushLexerMode(PythonLexerSQ3R_FSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
	case PythonLexerSQ3R_TSTRING_MODE, PythonLexerSQ3R_TSTRING_FORMAT_SPECIFICATION_MODE:
		this.pushLexerMode(PythonLexerSQ3R_TSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
	case PythonLexerDQ3__FSTRING_MODE, PythonLexerDQ3__FSTRING_FORMAT_SPECIFICATION_MODE:
		this.pushLexerMode(PythonLexerDQ3__FSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
	case PythonLexerDQ3__TSTRING_MODE, PythonLexerDQ3__TSTRING_FORMAT_SPECIFICATION_MODE:
		this.pushLexerMode(PythonLexerDQ3__TSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
	case PythonLexerDQ3R_FSTRING_MODE, PythonLexerDQ3R_FSTRING_FORMAT_SPECIFICATION_MODE:
		this.pushLexerMode(PythonLexerDQ3R_FSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
	case PythonLexerDQ3R_TSTRING_MODE, PythonLexerDQ3R_TSTRING_FORMAT_SPECIFICATION_MODE:
		this.pushLexerMode(PythonLexerDQ3R_TSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
	}
}

func (this *PythonLexerBase) popByBRACE() {
	if this.parenOrBracketOpenedStack.isEmpty() {
		panic("Cannot pop brace depth: stack is empty. (detected at line " + strconv.Itoa(this.curToken.GetLine()) + ")")
	}
	this.parenOrBracketOpenedStack.pop()

	if this.braceExpressionStack.isEmpty() {
		panic("Cannot pop brace expression: stack is empty. (detected at line " + strconv.Itoa(this.curToken.GetLine()) + ")")
	}
	parentBraceExpression := this.braceExpressionStack.pop()

	this.lastClosedBraceExpression = parentBraceExpression + "}"
	if !this.braceExpressionStack.isEmpty() {
		// Extend the current brace expression by adding the previous expression
		parentBraceExpression = this.braceExpressionStack.pop()
		this.braceExpressionStack.push(parentBraceExpression + this.lastClosedBraceExpression)
	}
}

func (this *PythonLexerBase) handleISTRING_MIDDLEtokenWithDoubleBrace() { // ISTRING = interpolated string (FSTRING or TSTRING)
	// replace the trailing double brace with a single brace and insert a hidden brace token
	lastTwoChars := this.getLastTwoCharsOfTheCurTokenText()
	switch lastTwoChars {
	case "{{":
		this.trimLastCharAddPendingTokenSetCurToken(PythonLexerLBRACE, "{", antlr.TokenHiddenChannel)
	case "}}":
		this.trimLastCharAddPendingTokenSetCurToken(PythonLexerRBRACE, "}", antlr.TokenHiddenChannel)
	}
}

func (this *PythonLexerBase) handleISTRING_MIDDLEtokenWithQuoteAndLBrace() { // ISTRING = interpolated string (FSTRING or TSTRING)
	// replace the trailing     quote + left_brace with a quote     and insert an LBRACE token
	// replace the trailing backslash + left_brace with a backslash and insert an LBRACE token
	lastTwoChars := this.getLastTwoCharsOfTheCurTokenText()
	switch lastTwoChars {
	case "\"{", "'{", "\\{":
		this.trimLastCharAddPendingTokenSetCurToken(PythonLexerLBRACE, "{", antlr.TokenDefaultChannel)
	}
}

func (this *PythonLexerBase) getLastTwoCharsOfTheCurTokenText() string {
	text := this.curToken.GetText()
	if len(text) >= 2 {
		return text[len(text)-2:]
	}
	return text
}

func (this *PythonLexerBase) trimLastCharAddPendingTokenSetCurToken(tokenType int, tokenText string, channel int) {
	// trim the last char and add the modified curToken to the pendingTokenQueue
	curTokenText := this.curToken.GetText()
	tokenTextWithoutLastChar := curTokenText[:len(curTokenText)-1]
	originalToken := this.curToken
	token := createPythonToken(originalToken, originalToken.GetTokenType(), originalToken.GetChannel(), originalToken.GetStart(),
		originalToken.GetStop()-1 /* stop */, originalToken.GetLine(), originalToken.GetColumn(),
		tokenTextWithoutLastChar /* text */)
	this.addPendingToken(token)

	this.createNewCurrentTokenInstance(tokenType, tokenText, channel) // set curToken
}

func (this *PythonLexerBase) handleCOLONEQUALtokenInIString() { // ISTRING = interpolated string (FSTRING or TSTRING)
	if !this.lexerModeStack.isEmpty() &&
		this.parenOrBracketOpenedStack.peek() == 0 {

		// In an f/t-string, the walrus operator (:=) is only allowed inside parentheses.
		// If used outside, split the COLONEQUAL token into a COLON
		// (used as a format specifier instead of a walrus operator),
		// and move the equal sign to the beginning of the next token (FSTRING_MIDDLE or TSTRING_MIDDLE).
		originalToken := this.curToken
		colonequalToken := createPythonToken(originalToken,
			PythonLexerCOLON /* tokenType */, originalToken.GetChannel(), originalToken.GetStart(),
			originalToken.GetStart() /* stop */, originalToken.GetLine(), originalToken.GetColumn(),
			":" /* text */)
		this.curToken = colonequalToken

		switch this.laToken.GetTokenType() {
		case PythonLexerFSTRING_MIDDLE, PythonLexerTSTRING_MIDDLE:
			originalToken = this.laToken
			colonequalToken = createPythonToken(originalToken, originalToken.GetTokenType(), originalToken.GetChannel(),
				originalToken.GetStart()-1 /* start */, originalToken.GetStop(), originalToken.GetLine(),
				originalToken.GetColumn()-1, /* column */
				"="+originalToken.GetText() /* text */)
			this.laToken = colonequalToken
		default:
			this.addPendingToken(this.curToken)
			this.createNewCurrentTokenInstance(this.activeInterpolatedStringMiddleTokenType, "=", antlr.TokenDefaultChannel)
		}
	}
	this.addPendingToken(this.curToken)
}

func (this *PythonLexerBase) createNewCurrentTokenInstance(tokenType int, tokenText string, channel int) {
	originalToken := this.curToken
	start := originalToken.GetStart() + 1
	token := createPythonToken(originalToken,
		tokenType, // tokenType
		channel,   // channel
		start,     // start
		start,     // stop
		originalToken.GetLine(),
		originalToken.GetColumn()+1, // column
		tokenText)                   // text
	this.curToken = token
}

// ===================== Lexer‑Mode Management =====================
// Manages the custom lexer mode stack used for interpolated strings.
// Provides controlled push/pop operations independent of ANTLR’s
// internal mode stack to ensure correct behavior in complex IString flows.

func (this *PythonLexerBase) pushLexerMode(mode int) {
	this.PushMode(mode)
	this.lexerModeStack.push(this.currentLexerMode)
	this.currentLexerMode = mode
}

func (this *PythonLexerBase) popLexerMode() {
	if this.lexerModeStack.isEmpty() {
		panic("Cannot pop lexer mode: stack is empty. (detected at line " + strconv.Itoa(this.curToken.GetLine()) + ")")
	}

	this.PopMode()
	this.currentLexerMode = this.lexerModeStack.pop()
}

// ===================== Format‑Specifier Handling =====================

func (this *PythonLexerBase) handleFORMAT_SPECIFICATION_MODE() {
	if this.lexerModeStack.isEmpty() || this.laToken.GetTokenType() != PythonLexerRBRACE {
		return
	}

	// insert an empty FSTRING_MIDDLE or TSTRING_MIDDLE token instead of the missing format specification
	switch this.curToken.GetTokenType() {
	case PythonLexerCOLON:
		this.createAndAddPendingToken(this.laToken, this.activeInterpolatedStringMiddleTokenType, "")
	case PythonLexerRBRACE:
		// only when the previous brace expression is not a dictionary comprehension or set comprehension
		if !isValid_DictionaryOr_SetComprehension_Expression(this.lastClosedBraceExpression) {
			this.createAndAddPendingToken(this.laToken, this.activeInterpolatedStringMiddleTokenType, "")
		}
	default:
	}
}

// Determines whether the collected brace expression forms a dictionary or set
// comprehension. Used to enforce Python’s rule that outermost f-string brace
// expressions cannot be comprehensions.
func isValid_DictionaryOr_SetComprehension_Expression(code string) bool {
	inputStream := antlr.NewInputStream(code)
	lexer := NewPythonLexer(inputStream)
	lexer.RemoveErrorListeners()
	tokenStream := antlr.NewCommonTokenStream(lexer, antlr.TokenDefaultChannel)
	parser := NewPythonParser(tokenStream)
	listener := &pythonLexerErrorCounter{DefaultErrorListener: antlr.NewDefaultErrorListener()}
	parser.RemoveErrorListeners()
	parser.AddErrorListener(listener)
	parser.Dictcomp()
	if listener.count == 0 {
		return true
	}
	tokenStream.Seek(0)
	parser = NewPythonParser(tokenStream)
	listener.count = 0
	parser.RemoveErrorListeners()
	parser.AddErrorListener(listener)
	parser.Setcomp()
	return listener.count == 0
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

type pythonLexerErrorCounter struct {
	*antlr.DefaultErrorListener
	count int
}

func (l *pythonLexerErrorCounter) SyntaxError(_ antlr.Recognizer, _ interface{}, _, _ int, _ string, _ antlr.RecognitionException) {
	l.count++
}
