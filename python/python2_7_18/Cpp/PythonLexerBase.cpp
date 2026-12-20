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

#include "PythonLexerBase.h"
#include "PythonLexer.h"

#include <utility>

using namespace antlr4;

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
    is_from = false;
    is_from_future = false;
    is_from_future_import = false;
    has_from_future_import_print_function = false;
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
        case PythonLexer::NAME:
            if (is_from_future_import && curToken->getText() == "print_function") {
                has_from_future_import_print_function = true;
            } else if (is_from && curToken->getText() == "__future__") {
                is_from_future = true;
            }
            addPendingToken(curToken.get());
            break;
        case PythonLexer::PRINT:
            normalizePrintToken();
            break;
        case PythonLexer::FROM:
            if (!has_from_future_import_print_function) {
                is_from = true;
            }
            addPendingToken(curToken.get());
            break;
        case PythonLexer::IMPORT:
            if (is_from_future) {
                is_from_future_import = true;
            }
            addPendingToken(curToken.get());
            break;
        case PythonLexer::SEMI:
            processEndOfFromStatement();
            addPendingToken(curToken.get());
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
}

void PythonLexerBase::setCurrentAndLookAheadTokens() {
    curToken = laToken ? std::move(laToken) : Lexer::nextToken();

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
        Token* prevToken = pendingTokenQueue.back().get();
        if (getIndentationLength(prevToken->getText()) != 0) { // there is an "indentation" before the first statement
            std::string errMsg = "first statement indented";
            reportLexerError(errMsg);
            // insert an INDENT token before the first statement to trigger an 'unexpected indent' error later in the parser
            createAndAddPendingToken(curToken.get(), PythonLexer::INDENT, ERR_TXT + errMsg);
        }
    }
}

void PythonLexerBase::processEndOfFromStatement() {
    if (is_from) {
        is_from = false;
        is_from_future = false;
        is_from_future_import = false;
    }
}

void PythonLexerBase::normalizePrintToken() {
    if (has_from_future_import_print_function) {
        // Replace the PRINT token with a NAME token so "print" can be parsed as a function call.
        createAndAddPendingToken(curToken.get(), PythonLexer::NAME, "print");
    } else {
        addPendingToken(curToken.get()); // the PRINT token is kept as is
    }
}

// ===================== Indentation Handling =====================
// Processes NEWLINE tokens, computes indentation length from leading
// whitespace, manages the INDENT/DEDENT stack, emits the appropriate
// indentation tokens and detects inconsistent dedents

void PythonLexerBase::handleNEWLINEtoken() {
    if (openParenBracketBraceCount == 0) {
        processEndOfFromStatement();
    } else if (openParenBracketBraceCount > 0) {
        // We're in an implicit line joining, ignore the current NEWLINE token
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
