// A port of CSharp/CSharpLexerBase.cs. Keep the two in step: change both, in the same way.
// The comments that explain the scanning are in the C# version.

#pragma once
#include "antlr4-runtime.h"
#include <deque>
#include <memory>
#include <string>
#include <unordered_set>
#include <vector>

class CSharpLexerBase : public antlr4::Lexer
{
public:
    CSharpLexerBase(antlr4::CharStream *input);

    std::unique_ptr<antlr4::Token> nextToken() override;

    // The C++ test program does not pass its arguments here: call this for each --DSYM.
    void addSymbol(const std::string &sym) { symbols_.insert(sym); }

protected:
    void OnInterpolatedStringStart();
    void OnRawStringStart();

private:
    enum Part { TEXT, HOLE, FORMAT };

    struct Frame
    {
        int dollars = 0;
        bool verbatim = false;
        int quotes = 0;
        bool multiLine = false;
        Part part = TEXT;
        int depth = 0;
        bool raw() const { return quotes > 0; }
    };

    std::vector<Frame> frames_;

    // Preprocessor state
    std::deque<std::unique_ptr<antlr4::Token>> pending_;
    std::unordered_set<std::string> symbols_;
    std::vector<bool> condition_;
    std::vector<bool> taken_;

    // Expression evaluator: the tokens of the directive's line are owned by lineStorage_
    std::vector<std::unique_ptr<antlr4::Token>> lineStorage_;
    std::vector<antlr4::Token *> expr_;
    size_t epos_ = 0;

    bool restOfLineIsBlank();
    int run(size_t c);
    void consumeChars(int n);
    void error(const std::string &message);
    std::unique_ptr<antlr4::Token> makeToken(size_t type, size_t start, size_t line, size_t column,
                                             size_t channel = antlr4::Token::DEFAULT_CHANNEL);
    std::unique_ptr<antlr4::Token> nextInString(Frame &frame);
    std::unique_ptr<antlr4::Token> scanText(Frame &frame);
    std::unique_ptr<antlr4::Token> endAfterError(size_t start, size_t line, size_t column);
    std::unique_ptr<antlr4::Token> scanFormat(Frame &frame);
    void consumeEscape();
    void trackDepth(const antlr4::Token &token);

    bool isActive() const;
    void handleDefine();
    void handleUndef();
    std::unique_ptr<antlr4::Token> handleIf();
    std::unique_ptr<antlr4::Token> handleElif();
    std::unique_ptr<antlr4::Token> handleElse();
    void handleEndif();
    std::vector<antlr4::Token *> collectLine();
    std::string symbolFromLine(const std::vector<antlr4::Token *> &line);
    std::unique_ptr<antlr4::Token> skipFalseBlock();
    std::string peekKeyword();

    bool evaluate(const std::vector<antlr4::Token *> &tokens);
    size_t peekType();
    antlr4::Token *eConsume();
    bool parseOr();
    bool parseAnd();
    bool parseEq();
    bool parseUnary();
    bool parsePrimary();
};
