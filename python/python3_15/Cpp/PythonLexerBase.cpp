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

#include "PythonLexerBase.h"
#include "PythonLexer.h"
#include "PythonParser.h"

#include <algorithm>
#include <cctype>
#include <stdexcept>
#include <utility>

using namespace antlr4;

const std::unordered_map<std::string, size_t> PythonLexerBase::LEXER_MODES_FOR_ISTRING_START = {
    {"f'", PythonLexer::SQ1__FSTRING_MODE},
    {"rf'", PythonLexer::SQ1R_FSTRING_MODE},
    {"fr'", PythonLexer::SQ1R_FSTRING_MODE},
    {"f\"", PythonLexer::DQ1__FSTRING_MODE},
    {"rf\"", PythonLexer::DQ1R_FSTRING_MODE},
    {"fr\"", PythonLexer::DQ1R_FSTRING_MODE},
    {"f'''", PythonLexer::SQ3__FSTRING_MODE},
    {"rf'''", PythonLexer::SQ3R_FSTRING_MODE},
    {"fr'''", PythonLexer::SQ3R_FSTRING_MODE},
    {"f\"\"\"", PythonLexer::DQ3__FSTRING_MODE},
    {"rf\"\"\"", PythonLexer::DQ3R_FSTRING_MODE},
    {"fr\"\"\"", PythonLexer::DQ3R_FSTRING_MODE},
    {"t'", PythonLexer::SQ1__TSTRING_MODE},
    {"rt'", PythonLexer::SQ1R_TSTRING_MODE},
    {"tr'", PythonLexer::SQ1R_TSTRING_MODE},
    {"t\"", PythonLexer::DQ1__TSTRING_MODE},
    {"rt\"", PythonLexer::DQ1R_TSTRING_MODE},
    {"tr\"", PythonLexer::DQ1R_TSTRING_MODE},
    {"t'''", PythonLexer::SQ3__TSTRING_MODE},
    {"rt'''", PythonLexer::SQ3R_TSTRING_MODE},
    {"tr'''", PythonLexer::SQ3R_TSTRING_MODE},
    {"t\"\"\"", PythonLexer::DQ3__TSTRING_MODE},
    {"rt\"\"\"", PythonLexer::DQ3R_TSTRING_MODE},
    {"tr\"\"\"", PythonLexer::DQ3R_TSTRING_MODE},
};

PythonLexerBase::PythonLexerBase(CharStream* input) : Lexer(input) {
    init();
}

void PythonLexerBase::reset() {
    Lexer::reset();
    init();
}

void PythonLexerBase::init() {
    sourceEncoding = "";
    indentationLengthStack = {};
    pendingTokenQueue.clear();
    previousPendingTokenType = 0;
    lastPendingTokenTypeFromDefaultChannel = 0;
    openParenBracketBraceCount = 0;
    parenOrBracketOpenedStack = {};
    braceExpressionStack = {};
    lastClosedBraceExpression = "";
    activeInterpolatedStringMiddleTokenType = 0;
    currentLexerMode = Lexer::DEFAULT_MODE;
    lexerModeStack = {};
    curToken = nullptr;
    laToken = nullptr;
}

/**
 * Sets the encoding to emit an ENCODING token at the start of the token stream.
 * Leave empty if not needed (e.g., when parsing from string).
 *
 * @param encoding the encoding (e.g., "utf-8"), or empty string to disable ENCODING token
 */
void PythonLexerBase::setEncoding(const std::string& encoding) {
    sourceEncoding = encoding;
}

std::unique_ptr<Token> PythonLexerBase::nextToken() { // Reading the input stream until EOF is reached
    processCurrentToken();
    if (pendingTokenQueue.empty()) {
        // ANTLR permits repeated calls after EOF.
        return Lexer::nextToken();
    }
    auto result = std::move(pendingTokenQueue.front());
    pendingTokenQueue.pop_front();
    return result;
}

void PythonLexerBase::processCurrentToken() {
    if (previousPendingTokenType == Token::EOF) {
        return;
    }

    setCurrentAndLookAheadTokens();
    if (indentationLengthStack.empty()) { // We're at the first token
        handleStartOfInput();
    }

    switch (curToken->getType()) {
        case PythonLexer::NEWLINE:
            handleNEWLINEtoken();
            break;
        case PythonLexer::LPAR:
        case PythonLexer::LSQB:
        case PythonLexer::LBRACE:
            openParenBracketBraceCount++;
            addPendingToken(curToken.get());
            break;
        case PythonLexer::RPAR:
        case PythonLexer::RSQB:
        case PythonLexer::RBRACE:
            openParenBracketBraceCount--;
            addPendingToken(curToken.get());
            break;
        case PythonLexer::FSTRING_MIDDLE:
        case PythonLexer::TSTRING_MIDDLE:
            handleISTRING_MIDDLEtokenWithDoubleBrace(); // does not affect the opened field
            addPendingToken(curToken.get());
            break;
        case PythonLexer::COLONEQUAL:
            handleCOLONEQUALtokenInIString();
            break;
        case PythonLexer::ERRORTOKEN:
            reportLexerError("token recognition error at: '" + curToken->getText() + "'");
            addPendingToken(curToken.get());
            break;
        case Token::EOF:
            handleEOFtoken();
            break;
        default:
            addPendingToken(curToken.get());
    }
    handleFORMAT_SPECIFICATION_MODE();
}

void PythonLexerBase::setCurrentAndLookAheadTokens() {
    curToken = laToken ? std::move(laToken) : Lexer::nextToken();

    normalizeCurToken(); // Do not use laToken in this method or any of its submethods — it hasn't been set yet!

    laToken = curToken->getType() == Token::EOF
              ? std::make_unique<CommonToken>(curToken.get())
              : Lexer::nextToken();

}

// ===================== Leading‑Token Preprocessing =====================
// Handles BOM skipping, ENCODING token insertion, suppression of leading
// NEWLINE tokens, and validation of the first INDENT before normal token
// processing begins.

void PythonLexerBase::handleStartOfInput() {
    // - initialize indent stack with a default 0 indentation length
    // - skip BOM token
    // - insert ENCODING token (if any)
    // - hide leading NEWLINE(s)
    // - insert leading INDENT if first statement is indented

    // The initial indentation length is never popped.
    indentationLengthStack.push_back(0);

    if (curToken->getType() == PythonLexer::BOM) {
        setCurrentAndLookAheadTokens();
    }
    insertENCODINGtoken();

    while (curToken->getType() != Token::EOF) {
        if (curToken->getChannel() == Token::DEFAULT_CHANNEL) {
            if (curToken->getType() == PythonLexer::NEWLINE) {
                // all the NEWLINE tokens must be ignored before the first statement
                hideAndAddPendingToken(curToken.get());
            } else { // We're at the first statement
                insertLeadingIndentToken();
                return; // continue the processing of the current token with processCurrentToken()
            }
        } else {
            addPendingToken(curToken.get()); // it can be WS, EXPLICIT_LINE_JOINING or COMMENT token
        }
        setCurrentAndLookAheadTokens();
    }
    // continue the processing of the EOF token with processCurrentToken()
}

void PythonLexerBase::insertENCODINGtoken() { // https://peps.python.org/pep-0263/
    if (sourceEncoding.empty()) {
        return;
    }

    auto encodingToken = std::make_unique<CommonToken>(curToken.get());
    encodingToken->setType(PythonLexer::ENCODING);
    encodingToken->setChannel(Token::HIDDEN_CHANNEL);
    encodingToken->setStartIndex(0);
    encodingToken->setStopIndex(0);
    encodingToken->setText(sourceEncoding);
    encodingToken->setLine(0);
    encodingToken->setCharPositionInLine(-1);
    addPendingToken(encodingToken.get());
}

void PythonLexerBase::insertLeadingIndentToken() {
    if (previousPendingTokenType == PythonLexer::WS) {
        Token* prevToken = pendingTokenQueue.back().get(); // WS token
        if (getIndentationLength(prevToken->getText()) != 0) { // there is an "indentation" before the first statement
            std::string errMsg = "first statement indented";
            reportLexerError(errMsg);
            // insert an INDENT token before the first statement to trigger an 'unexpected indent' error later in the parser
            createAndAddPendingToken(curToken.get(), PythonLexer::INDENT, ERR_TXT + errMsg);
        }
    }
}

// ===================== Indentation Handling =====================
// Processes NEWLINE tokens, computes indentation length from leading
// whitespace, manages the INDENT/DEDENT stack, emits the appropriate
// indentation tokens and detects inconsistent dedents

void PythonLexerBase::handleNEWLINEtoken() {
    if (!lexerModeStack.empty()) { // for multi line f/t-string literals
        addPendingToken(curToken.get());
        return;
    }

    if (openParenBracketBraceCount > 0) { // We're in an implicit line joining, ignore the current NEWLINE token
        hideAndAddPendingToken(curToken.get());
        return;
    }

    auto nlToken = std::make_unique<CommonToken>(curToken.get()); // save the current NEWLINE token
    bool isLookingAhead = laToken->getType() == PythonLexer::WS;
    if (isLookingAhead) {
        setCurrentAndLookAheadTokens(); // set the next two tokens
    }

    switch (laToken->getType()) {
        case PythonLexer::NEWLINE: // We're before a blank line
        case PythonLexer::COMMENT: // We're before a comment
            hideAndAddPendingToken(nlToken.get());
            if (isLookingAhead) {
                addPendingToken(curToken.get()); // WS token
            }
            break;
        default:
            addPendingToken(nlToken.get());
            if (isLookingAhead) { // We're on a whitespace(s) followed by a statement
                addPendingToken(curToken.get()); // WS token
                int indentationLength = getIndentationLength(curToken->getText());
                insertIndentOrDedentToken(indentationLength); // may insert INDENT token or DEDENT token(s)
            } else { // We're at a newline followed by a statement (there is no whitespace before the statement)
                insertIndentOrDedentToken(0); // may insert DEDENT token(s)
            }
    }
}

void PythonLexerBase::insertIndentOrDedentToken(int indentLength) {
    int prevIndentLength = indentationLengthStack.back();
    if (indentLength > prevIndentLength) {
        createAndAddPendingToken(laToken.get(), PythonLexer::INDENT, std::nullopt);
        indentationLengthStack.push_back(indentLength);
        return;
    }

    while (indentLength < prevIndentLength) { // more than 1 DEDENT token may be inserted to the token stream
        indentationLengthStack.pop_back();
        prevIndentLength = indentationLengthStack.back();
        if (indentLength <= prevIndentLength) {
            createAndAddPendingToken(laToken.get(), PythonLexer::DEDENT, std::nullopt);
        } else {
            reportError("inconsistent dedent");
        }
    }
}

int PythonLexerBase::getIndentationLength(const std::string& indentText) { // the indentText may contain spaces, tabs or form feeds
    int length = 0;
    if (laToken->getType() != Token::EOF) {
        for (char ch : indentText) {
            switch (ch) {
                case ' ': // space
                    length++;
                    break;

                case '\t': // tab
                    length += PythonLexerBase::TAB_LENGTH - (length % PythonLexerBase::TAB_LENGTH);
                    break;

                case '\f': // form feed
                    length = 0;
                    break;
            }
        }
    }
    return length;
}

// ===================== IString Processing =====================
// Handles f- and t-string interpolation, including prefix detection,
// ISTRING_MIDDLE token rewriting, escaped brace handling ({{ and }}),
// quote+brace boundary cases, format-specifier mode transitions,
// and brace-expression accumulation inside interpolated segments.

void PythonLexerBase::normalizeCurToken() {
    switch (curToken->getType()) {
        case PythonLexer::FSTRING_START:
            activeInterpolatedStringMiddleTokenType = PythonLexer::FSTRING_MIDDLE;
            setLexerModeByISTRING_STARTtoken();
            return;
        case PythonLexer::TSTRING_START:
            activeInterpolatedStringMiddleTokenType = PythonLexer::TSTRING_MIDDLE;
            setLexerModeByISTRING_STARTtoken();
            return;
        case PythonLexer::FSTRING_MIDDLE:
        case PythonLexer::TSTRING_MIDDLE:
            handleISTRING_MIDDLEtokenWithQuoteAndLBrace(); // affect the opened field
            switch (curToken->getType()) {
                case PythonLexer::FSTRING_MIDDLE:
                case PythonLexer::TSTRING_MIDDLE:
                    return; // No curToken exchange happened
            }
            break;
        case PythonLexer::FSTRING_END:
        case PythonLexer::TSTRING_END:
            popLexerMode();
            return;
        default:
            if (lexerModeStack.empty()) {
                return; // Not in f/t-string mode
            }
    }
    processBraceExpression();
}

void PythonLexerBase::processBraceExpression() {
    switch (curToken->getType()) { // the following tokens can only come from default mode (after an LBRACE in f/t-string)
        case PythonLexer::NEWLINE: {
            // append the current brace expression with the current newline
            appendToBraceExpression(curToken->getText());
            auto nlToken = std::make_unique<CommonToken>(curToken.get());
            nlToken->setChannel(Token::HIDDEN_CHANNEL);
            curToken = std::move(nlToken);
            break;
        }
        case PythonLexer::LBRACE:
            // the outermost brace expression cannot be a dictionary comprehension or a set comprehension
            braceExpressionStack.push_back("{");
            parenOrBracketOpenedStack.push_back(0);
            pushLexerMode(Lexer::DEFAULT_MODE);
            break;
        case PythonLexer::LPAR:
        case PythonLexer::LSQB:
            // append the current brace expression with a "(" or a "["
            appendToBraceExpression(curToken->getText());
            // https://peps.python.org/pep-0498/#lambdas-inside-expressions
            incrementBraceDepth();
            break;
        case PythonLexer::RPAR:
        case PythonLexer::RSQB:
            // append the current brace expression with a ")" or a "]"
            appendToBraceExpression(curToken->getText());
            decrementBraceDepth();
            break;
        case PythonLexer::COLON:
        case PythonLexer::COLONEQUAL:
            // append the current brace expression with a ":" or a ":="
            appendToBraceExpression(curToken->getText());
            setLexerModeByCOLONorCOLONEQUALtoken();
            break;
        case PythonLexer::RBRACE:
            setLexerModeAfterRBRACEtoken();
            break;
        default:
            // append the current brace expression with the current token text
            appendToBraceExpression(curToken->getText());
    }
}

void PythonLexerBase::appendToBraceExpression(const std::string& text) {
    if (braceExpressionStack.empty()) { throw std::runtime_error("Cannot append to brace expression: stack is empty. (detected at line " + std::to_string(curToken->getLine()) + ")"); }

    braceExpressionStack.back() += text;
}

void PythonLexerBase::incrementBraceDepth() { // increment the last element
    if (parenOrBracketOpenedStack.empty()) { throw std::runtime_error("Cannot increment brace depth. (detected at line " + std::to_string(curToken->getLine()) + ")"); }

    ++parenOrBracketOpenedStack.back();
}

void PythonLexerBase::decrementBraceDepth() { // decrement the last element
    if (parenOrBracketOpenedStack.empty()) { throw std::runtime_error("Cannot decrement brace depth: stack is empty. (detected at line " + std::to_string(curToken->getLine()) + ")"); }

    int top = parenOrBracketOpenedStack.back();
    parenOrBracketOpenedStack.pop_back();
    if (top <= 0) { throw std::runtime_error("Cannot decrement brace depth: depth is already zero. (detected at line " + std::to_string(curToken->getLine()) + ")"); }

    parenOrBracketOpenedStack.push_back(top - 1);
}

void PythonLexerBase::setLexerModeAfterRBRACEtoken() {
    switch (currentLexerMode) {
        case Lexer::DEFAULT_MODE:
            popLexerMode();
            popByBRACE();
            break;
        case PythonLexer::SQ1__FSTRING_FORMAT_SPECIFICATION_MODE:
        case PythonLexer::SQ1__TSTRING_FORMAT_SPECIFICATION_MODE:
        case PythonLexer::SQ1R_FSTRING_FORMAT_SPECIFICATION_MODE:
        case PythonLexer::SQ1R_TSTRING_FORMAT_SPECIFICATION_MODE:
        case PythonLexer::DQ1__FSTRING_FORMAT_SPECIFICATION_MODE:
        case PythonLexer::DQ1__TSTRING_FORMAT_SPECIFICATION_MODE:
        case PythonLexer::DQ1R_FSTRING_FORMAT_SPECIFICATION_MODE:
        case PythonLexer::DQ1R_TSTRING_FORMAT_SPECIFICATION_MODE:
        case PythonLexer::SQ3__FSTRING_FORMAT_SPECIFICATION_MODE:
        case PythonLexer::SQ3__TSTRING_FORMAT_SPECIFICATION_MODE:
        case PythonLexer::SQ3R_FSTRING_FORMAT_SPECIFICATION_MODE:
        case PythonLexer::SQ3R_TSTRING_FORMAT_SPECIFICATION_MODE:
        case PythonLexer::DQ3__FSTRING_FORMAT_SPECIFICATION_MODE:
        case PythonLexer::DQ3__TSTRING_FORMAT_SPECIFICATION_MODE:
        case PythonLexer::DQ3R_FSTRING_FORMAT_SPECIFICATION_MODE:
        case PythonLexer::DQ3R_TSTRING_FORMAT_SPECIFICATION_MODE:
            popLexerMode();
            popLexerMode();
            popByBRACE();
            break;
        default:
            reportLexerError("f-string: single '}' is not allowed");
    }
}

void PythonLexerBase::setLexerModeByISTRING_STARTtoken() { // ISTRING = interpolated string (FSTRING or TSTRING)
    std::string interpolatedStringPrefix = curToken->getText();
    std::transform(interpolatedStringPrefix.begin(), interpolatedStringPrefix.end(),
                   interpolatedStringPrefix.begin(), [](unsigned char ch) {
                       return static_cast<char>(std::tolower(ch));
                   });
    const auto newLexerMode = LEXER_MODES_FOR_ISTRING_START.find(interpolatedStringPrefix);
    if (newLexerMode != LEXER_MODES_FOR_ISTRING_START.end()) {
        pushLexerMode(newLexerMode->second);
    } else {
        reportLexerError("internal error: unknown interpolated string literal prefix: " + curToken->getText());
    }
}

void PythonLexerBase::setLexerModeByCOLONorCOLONEQUALtoken() {
    if (parenOrBracketOpenedStack.empty()) { throw std::runtime_error("Cannot peek brace depth: stack is empty. (detected at line " + std::to_string(curToken->getLine()) + ")"); }

    // Exit early when the current lexer mode indicates an open parenthesis/bracket
    bool opened = parenOrBracketOpenedStack.back() != 0;
    if (opened) {
        return;
    }

    if (lexerModeStack.empty()) { throw std::runtime_error("Cannot peek lexer mode: stack is empty. (detected at line " + std::to_string(curToken->getLine()) + ")"); }

    // COLONEQUAL token will be replaced with a COLON token in processCurrentToken()
    size_t prevLexerMode = lexerModeStack.back();
    switch (prevLexerMode) { // check the previous lexer mode (the current is DEFAULT_MODE)
        case PythonLexer::SQ1__FSTRING_MODE:
        case PythonLexer::SQ1__FSTRING_FORMAT_SPECIFICATION_MODE:
            pushLexerMode(PythonLexer::SQ1__FSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
            break;
        case PythonLexer::SQ1__TSTRING_MODE:
        case PythonLexer::SQ1__TSTRING_FORMAT_SPECIFICATION_MODE:
            pushLexerMode(PythonLexer::SQ1__TSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
            break;
        case PythonLexer::SQ1R_FSTRING_MODE:
        case PythonLexer::SQ1R_FSTRING_FORMAT_SPECIFICATION_MODE:
            pushLexerMode(PythonLexer::SQ1R_FSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
            break;
        case PythonLexer::SQ1R_TSTRING_MODE:
        case PythonLexer::SQ1R_TSTRING_FORMAT_SPECIFICATION_MODE:
            pushLexerMode(PythonLexer::SQ1R_TSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
            break;
        case PythonLexer::DQ1__FSTRING_MODE:
        case PythonLexer::DQ1__FSTRING_FORMAT_SPECIFICATION_MODE:
            pushLexerMode(PythonLexer::DQ1__FSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
            break;
        case PythonLexer::DQ1__TSTRING_MODE:
        case PythonLexer::DQ1__TSTRING_FORMAT_SPECIFICATION_MODE:
            pushLexerMode(PythonLexer::DQ1__TSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
            break;
        case PythonLexer::DQ1R_FSTRING_MODE:
        case PythonLexer::DQ1R_FSTRING_FORMAT_SPECIFICATION_MODE:
            pushLexerMode(PythonLexer::DQ1R_FSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
            break;
        case PythonLexer::DQ1R_TSTRING_MODE:
        case PythonLexer::DQ1R_TSTRING_FORMAT_SPECIFICATION_MODE:
            pushLexerMode(PythonLexer::DQ1R_TSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
            break;
        case PythonLexer::SQ3__FSTRING_MODE:
        case PythonLexer::SQ3__FSTRING_FORMAT_SPECIFICATION_MODE:
            pushLexerMode(PythonLexer::SQ3__FSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
            break;
        case PythonLexer::SQ3__TSTRING_MODE:
        case PythonLexer::SQ3__TSTRING_FORMAT_SPECIFICATION_MODE:
            pushLexerMode(PythonLexer::SQ3__TSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
            break;
        case PythonLexer::SQ3R_FSTRING_MODE:
        case PythonLexer::SQ3R_FSTRING_FORMAT_SPECIFICATION_MODE:
            pushLexerMode(PythonLexer::SQ3R_FSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
            break;
        case PythonLexer::SQ3R_TSTRING_MODE:
        case PythonLexer::SQ3R_TSTRING_FORMAT_SPECIFICATION_MODE:
            pushLexerMode(PythonLexer::SQ3R_TSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
            break;
        case PythonLexer::DQ3__FSTRING_MODE:
        case PythonLexer::DQ3__FSTRING_FORMAT_SPECIFICATION_MODE:
            pushLexerMode(PythonLexer::DQ3__FSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
            break;
        case PythonLexer::DQ3__TSTRING_MODE:
        case PythonLexer::DQ3__TSTRING_FORMAT_SPECIFICATION_MODE:
            pushLexerMode(PythonLexer::DQ3__TSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
            break;
        case PythonLexer::DQ3R_FSTRING_MODE:
        case PythonLexer::DQ3R_FSTRING_FORMAT_SPECIFICATION_MODE:
            pushLexerMode(PythonLexer::DQ3R_FSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
            break;
        case PythonLexer::DQ3R_TSTRING_MODE:
        case PythonLexer::DQ3R_TSTRING_FORMAT_SPECIFICATION_MODE:
            pushLexerMode(PythonLexer::DQ3R_TSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
            break;
    }
}

void PythonLexerBase::popByBRACE() {
    if (parenOrBracketOpenedStack.empty()) { throw std::runtime_error("Cannot pop brace depth: stack is empty. (detected at line " + std::to_string(curToken->getLine()) + ")"); }
    parenOrBracketOpenedStack.pop_back();

    if (braceExpressionStack.empty()) { throw std::runtime_error("Cannot pop brace expression: stack is empty. (detected at line " + std::to_string(curToken->getLine()) + ")"); }
    std::string parentBraceExpression = std::move(braceExpressionStack.back());
    braceExpressionStack.pop_back();

    lastClosedBraceExpression = parentBraceExpression + "}";
    if (!braceExpressionStack.empty()) {
        // Extend the current brace expression by adding the previous expression
        braceExpressionStack.back() += lastClosedBraceExpression;
    }
}

void PythonLexerBase::handleISTRING_MIDDLEtokenWithDoubleBrace() { // ISTRING = interpolated string (FSTRING or TSTRING)
    // replace the trailing double brace with a single brace and insert a hidden brace token
    std::string lastTwoChars = getLastTwoCharsOfTheCurTokenText();
    if (lastTwoChars == "{{") {
        trimLastCharAddPendingTokenSetCurToken(PythonLexer::LBRACE, "{", Token::HIDDEN_CHANNEL);
    } else if (lastTwoChars == "}}") {
        trimLastCharAddPendingTokenSetCurToken(PythonLexer::RBRACE, "}", Token::HIDDEN_CHANNEL);
    }
}

void PythonLexerBase::handleISTRING_MIDDLEtokenWithQuoteAndLBrace() { // ISTRING = interpolated string (FSTRING or TSTRING)
    // replace the trailing     quote + left_brace with a quote     and insert an LBRACE token
    // replace the trailing backslash + left_brace with a backslash and insert an LBRACE token
    std::string lastTwoChars = getLastTwoCharsOfTheCurTokenText();
    if (lastTwoChars == "\"{" || lastTwoChars == "'{" || lastTwoChars == "\\{") {
        trimLastCharAddPendingTokenSetCurToken(PythonLexer::LBRACE, "{", Token::DEFAULT_CHANNEL);
    }
}

std::string PythonLexerBase::getLastTwoCharsOfTheCurTokenText() {
    std::string text = curToken->getText();
    return text.size() >= 2 ? text.substr(text.size() - 2) : text;
}

void PythonLexerBase::trimLastCharAddPendingTokenSetCurToken(size_t tokenType, const std::string& tokenText, size_t channel) {
    // trim the last char and add the modified curToken to the pendingTokenQueue
    std::string curTokenText = curToken->getText();
    std::string tokenTextWithoutLastChar = curTokenText.substr(0, curTokenText.size() - 1);
    auto token = std::make_unique<CommonToken>(curToken.get());
    token->setText(tokenTextWithoutLastChar);
    token->setStopIndex(token->getStopIndex() - 1);
    addPendingToken(token.get());

    createNewCurrentTokenInstance(tokenType, tokenText, channel); // set curToken
}

void PythonLexerBase::handleCOLONEQUALtokenInIString() { // ISTRING = interpolated string (FSTRING or TSTRING)
    if (!lexerModeStack.empty() &&
        parenOrBracketOpenedStack.back() == 0) {

        // In an f/t-string, the walrus operator (:=) is only allowed inside parentheses.
        // If used outside, split the COLONEQUAL token into a COLON
        // (used as a format specifier instead of a walrus operator),
        // and move the equal sign to the beginning of the next token (FSTRING_MIDDLE or TSTRING_MIDDLE).
        auto colonequalToken = std::make_unique<CommonToken>(curToken.get());
        colonequalToken->setType(PythonLexer::COLON);
        colonequalToken->setText(":");
        colonequalToken->setStopIndex(colonequalToken->getStartIndex());
        curToken = std::move(colonequalToken);

        switch (laToken->getType()) {
            case PythonLexer::FSTRING_MIDDLE:
            case PythonLexer::TSTRING_MIDDLE:
                colonequalToken = std::make_unique<CommonToken>(laToken.get());
                colonequalToken->setText("=" + colonequalToken->getText());
                colonequalToken->setStartIndex(colonequalToken->getStartIndex() - 1);
                colonequalToken->setCharPositionInLine(colonequalToken->getCharPositionInLine() - 1);
                laToken = std::move(colonequalToken);
                break;
            default:
                addPendingToken(curToken.get());
                createNewCurrentTokenInstance(activeInterpolatedStringMiddleTokenType, "=", Token::DEFAULT_CHANNEL);
        }
    }
    addPendingToken(curToken.get());
}

void PythonLexerBase::createNewCurrentTokenInstance(size_t tokenType, const std::string& tokenText, size_t channel) {
    auto token = std::make_unique<CommonToken>(curToken.get());
    token->setType(tokenType);
    token->setText(tokenText);
    token->setChannel(channel);
    token->setCharPositionInLine(token->getCharPositionInLine() + 1);
    token->setStartIndex(token->getStartIndex() + 1);
    token->setStopIndex(token->getStartIndex());
    curToken = std::move(token);
}

// ===================== Lexer‑Mode Management =====================
// Manages the custom lexer mode stack used for interpolated strings.
// Provides controlled push/pop operations independent of ANTLR’s
// internal mode stack to ensure correct behavior in complex IString flows.

void PythonLexerBase::pushLexerMode(size_t mode) {
    pushMode(mode);
    lexerModeStack.push_back(currentLexerMode);
    currentLexerMode = mode;
}

void PythonLexerBase::popLexerMode() {
    if (lexerModeStack.empty()) { throw std::runtime_error("Cannot pop lexer mode: stack is empty. (detected at line " + std::to_string(curToken->getLine()) + ")"); }

    popMode();
    currentLexerMode = lexerModeStack.back();
    lexerModeStack.pop_back();
}

// ===================== Format‑Specifier Handling =====================

void PythonLexerBase::handleFORMAT_SPECIFICATION_MODE() {
    if (lexerModeStack.empty() || laToken->getType() != PythonLexer::RBRACE) {
        return;
    }

    // insert an empty FSTRING_MIDDLE or TSTRING_MIDDLE token instead of the missing format specification
    switch (curToken->getType()) {
        case PythonLexer::COLON:
            createAndAddPendingToken(laToken.get(), activeInterpolatedStringMiddleTokenType, "");
            break;
        case PythonLexer::RBRACE:
            // only when the previous brace expression is not a dictionary comprehension or set comprehension
            if (!isValid_DictionaryOr_SetComprehension_Expression(lastClosedBraceExpression)) {
                createAndAddPendingToken(laToken.get(), activeInterpolatedStringMiddleTokenType, "");
            }
            break;
        default:
            break;
    }
}

// Determines whether the collected brace expression forms a dictionary or set
// comprehension. Used to enforce Python’s rule that outermost f-string brace
// expressions cannot be comprehensions.
bool PythonLexerBase::isValid_DictionaryOr_SetComprehension_Expression(const std::string& code) {
    ANTLRInputStream inputStream(code);
    PythonLexer lexer(&inputStream);
    CommonTokenStream tokenStream(&lexer);

    lexer.removeErrorListeners();
    PythonParser dictParser(&tokenStream);
    dictParser.removeErrorListeners();
    dictParser.dictcomp();
    if (dictParser.getNumberOfSyntaxErrors() == 0) {
        return true;
    }

    tokenStream.seek(0);
    PythonParser setParser(&tokenStream);
    setParser.removeErrorListeners();
    setParser.setcomp();
    return setParser.getNumberOfSyntaxErrors() == 0;
}

// ===================== Trailing‑Token Finalization =====================
// Handles end-of-input cleanup, including emission of remaining DEDENT tokens,
// NEWLINE normalization, and generation of the EOF token to properly
// terminate the logical token stream.

void PythonLexerBase::insertTrailingTokens() {
    switch (lastPendingTokenTypeFromDefaultChannel) {
        case PythonLexer::NEWLINE:
        case PythonLexer::DEDENT:
            break; // no trailing NEWLINE token is needed
        default: // insert an extra trailing NEWLINE token that serves as the end of the last statement
            createAndAddPendingToken(laToken.get(), PythonLexer::NEWLINE, std::nullopt); // laToken is EOF
    }
    insertIndentOrDedentToken(0); // Now insert as much trailing DEDENT tokens as needed
}

void PythonLexerBase::handleEOFtoken() {
    if (lastPendingTokenTypeFromDefaultChannel > 0) {
        // there was a statement in the input (leading NEWLINE tokens are hidden)
        insertTrailingTokens();
    }
    addPendingToken(curToken.get());
}

// ===================== Pending‑Token Management =====================
// Manages the queue of pending tokens, including emission of normal and hidden
// tokens, preserving correct output order for the token stream.

void PythonLexerBase::hideAndAddPendingToken(Token* originalToken)
{
    auto token = std::make_unique<CommonToken>(originalToken);
    token->setChannel(Token::HIDDEN_CHANNEL);
    addPendingToken(token.get());
}

void PythonLexerBase::createAndAddPendingToken(Token* originalToken, size_t tokenType, const std::optional<std::string>& tokenText)
{
    auto token = std::make_unique<CommonToken>(originalToken);
    token->setType(tokenType);
    token->setChannel(Token::DEFAULT_CHANNEL);
    token->setStopIndex(originalToken->getStartIndex() - 1);
    token->setText(tokenText.has_value()
                ? *tokenText
                : "<" + std::string(getVocabulary().getSymbolicName(tokenType)) + ">");

    addPendingToken(token.get());
}

void PythonLexerBase::addPendingToken(Token* token) {
    // save the last pending token type because the pendingTokenQueue can be empty by the nextToken()
    previousPendingTokenType = token->getType();
    if (token->getChannel() == Token::DEFAULT_CHANNEL) {
        lastPendingTokenTypeFromDefaultChannel = previousPendingTokenType;
    }
    pendingTokenQueue.push_back(std::make_unique<CommonToken>(token));
}

// ===================== Error Reporting & Diagnostics =====================
// Provides consistent lexer-level error reporting, including generation of
// ERRORTOKEN instances, construction of human-readable diagnostic messages,
// and insertion of error markers into the token stream to ensure that the
// parser receives accurate context for recovery.

void PythonLexerBase::reportLexerError(const std::string& errMsg) {
    getErrorListenerDispatch().syntaxError(this, curToken.get(), curToken->getLine(), curToken->getCharPositionInLine(), " LEXER" + ERR_TXT + errMsg, nullptr);
}

void PythonLexerBase::reportError(const std::string& errMsg) {
    reportLexerError(errMsg);
    createAndAddPendingToken(laToken.get(), PythonLexer::ERRORTOKEN, ERR_TXT + errMsg);
    // the ERRORTOKEN also triggers a parser error
}
