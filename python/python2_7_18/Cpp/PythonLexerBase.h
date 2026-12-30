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

#pragma once

#include "antlr4-runtime.h"

#include <deque>
#include <memory>
#include <optional>
#include <string>
#include <vector>

// The C++ runtime hands ownership of each returned token to the token stream.
class PythonLexerBase : public antlr4::Lexer {
public:
    // The default encoding for Python 2 source files without an encoding declaration (PEP 263).
    inline static const std::string DEFAULT_ENCODING = "ASCII";

    void reset() override;
    void setEncoding(const std::string& encoding);
    std::unique_ptr<antlr4::Token> nextToken() override;

protected:
    explicit PythonLexerBase(antlr4::CharStream* input);

private:
    static constexpr int TAB_LENGTH = 8;
    inline static const std::string ERR_TXT = " ERROR: ";

    std::string sourceEncoding;

    // Indentation handling.
    std::vector<int> indentationLengthStack;

    // Queued tokens waiting to be emitted.
    std::deque<std::unique_ptr<antlr4::Token>> pendingTokenQueue;
    size_t previousPendingTokenType = 0;
    size_t lastPendingTokenTypeFromDefaultChannel = 0;

    // Parenthesis / bracket / brace counts.
    int openParenBracketBraceCount = 0;

    // State flags for tracking a "from __future__ import ..." statement.
    bool is_from = false;
    bool is_from_future = false;
    bool is_from_future_import = false;
    bool has_from_future_import_print_function = false;

    // Current / lookahead tokens.
    std::unique_ptr<antlr4::Token> curToken;
    std::unique_ptr<antlr4::Token> laToken;

    void init();
    void processCurrentToken();
    void setCurrentAndLookAheadTokens();
    void handleStartOfInput();
    void insertENCODINGtoken();
    void insertLeadingIndentToken();
    void processEndOfFromStatement();
    void normalizePrintToken();
    void handleNEWLINEtoken();
    void insertIndentOrDedentToken(int indentLength);
    int getIndentationLength(const std::string& indentText);
    void insertTrailingTokens();
    void handleEOFtoken();
    void hideAndAddPendingToken(antlr4::Token* originalToken);
    void createAndAddPendingToken(antlr4::Token* originalToken, size_t tokenType, const std::optional<std::string>& tokenText);
    void addPendingToken(antlr4::Token* token);
    void reportLexerError(const std::string& errMsg);
    void reportError(const std::string& errMsg);
};
