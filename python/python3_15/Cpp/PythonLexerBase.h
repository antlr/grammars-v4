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

#pragma once

#include "antlr4-runtime.h"

#include <deque>
#include <memory>
#include <optional>
#include <string>
#include <unordered_map>
#include <vector>

// The C++ runtime hands ownership of each returned token to the token stream.
class PythonLexerBase : public antlr4::Lexer {
public:
    inline static const std::string DEFAULT_ENCODING = "utf-8";

    void reset() override;
    void setEncoding(const std::string& encoding);
    std::unique_ptr<antlr4::Token> nextToken() override;

protected:
    explicit PythonLexerBase(antlr4::CharStream* input);

private:
    static constexpr int TAB_LENGTH = 8;
    inline static const std::string ERR_TXT = " ERROR: ";
    static const std::unordered_map<std::string, size_t> LEXER_MODES_FOR_ISTRING_START;

    std::string sourceEncoding;

    // Indentation handling.
    std::vector<int> indentationLengthStack;

    // Queued tokens waiting to be emitted.
    std::deque<std::unique_ptr<antlr4::Token>> pendingTokenQueue;
    size_t previousPendingTokenType = 0;
    size_t lastPendingTokenTypeFromDefaultChannel = 0;

    // Parenthesis / bracket / brace counts.
    int openParenBracketBraceCount = 0;
    std::vector<int> parenOrBracketOpenedStack;
    std::vector<std::string> braceExpressionStack;
    std::string lastClosedBraceExpression;

    size_t activeInterpolatedStringMiddleTokenType = 0;

    // Mirror the mode stack as in the other ports.
    size_t currentLexerMode = antlr4::Lexer::DEFAULT_MODE;
    std::vector<size_t> lexerModeStack;

    std::unique_ptr<antlr4::Token> curToken;
    std::unique_ptr<antlr4::Token> laToken;

    void init();
    void processCurrentToken();
    void setCurrentAndLookAheadTokens();
    void handleStartOfInput();
    void insertENCODINGtoken();
    void insertLeadingIndentToken();
    void handleNEWLINEtoken();
    void insertIndentOrDedentToken(int indentLength);
    int getIndentationLength(const std::string& indentText);
    void normalizeCurToken();
    void processBraceExpression();
    void appendToBraceExpression(const std::string& text);
    void incrementBraceDepth();
    void decrementBraceDepth();
    void setLexerModeAfterRBRACEtoken();
    void setLexerModeByISTRING_STARTtoken();
    void setLexerModeByCOLONorCOLONEQUALtoken();
    void popByBRACE();
    void handleISTRING_MIDDLEtokenWithDoubleBrace();
    void handleISTRING_MIDDLEtokenWithQuoteAndLBrace();
    std::string getLastTwoCharsOfTheCurTokenText();
    void trimLastCharAddPendingTokenSetCurToken(size_t tokenType, const std::string& tokenText, size_t channel);
    void handleCOLONEQUALtokenInIString();
    void createNewCurrentTokenInstance(size_t tokenType, const std::string& tokenText, size_t channel);
    void pushLexerMode(size_t mode);
    void popLexerMode();
    void handleFORMAT_SPECIFICATION_MODE();
    static bool isValid_DictionaryOr_SetComprehension_Expression(const std::string& code);
    void insertTrailingTokens();
    void handleEOFtoken();
    void hideAndAddPendingToken(antlr4::Token* originalToken);
    void createAndAddPendingToken(antlr4::Token* originalToken, size_t tokenType, const std::optional<std::string>& tokenText);
    void addPendingToken(antlr4::Token* token);
    void reportLexerError(const std::string& errMsg);
    void reportError(const std::string& errMsg);
};
