// A port of CSharp/CSharpLexerBase.cs. Keep the two in step: change both, in the same way.
// The comments that explain the scanning are in the C# version.

#include "antlr4-runtime.h"
#include "CSharpLexerBase.h"
#include "CSharpLexer.h"
#include <algorithm>

using antlr4::Token;

namespace
{
    constexpr size_t EOF_ = antlr4::IntStream::EOF;

    bool isNewLine(size_t c)
    {
        return c == 0x0D || c == 0x0A || c == 0x85 || c == 0x2028 || c == 0x2029;
    }

    bool isHex(size_t c)
    {
        return (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F');
    }

    bool isEscape(size_t c)
    {
        switch (c)
        {
        case '\'': case '"': case '\\': case '0': case 'a': case 'b': case 'e':
        case 'f': case 'n': case 'r': case 't': case 'v':
            return true;
        default:
            return false;
        }
    }
}

CSharpLexerBase::CSharpLexerBase(antlr4::CharStream *input)
    : antlr4::Lexer(input)
{
}

// -------------------------------------------------------------------------
// Strings that rules alone cannot express (see the C# version)
// -------------------------------------------------------------------------

void CSharpLexerBase::OnInterpolatedStringStart()
{
    Frame frame;
    for (char c : getText())
    {
        if (c == '$') frame.dollars++;
        else if (c == '@') frame.verbatim = true;
        else if (c == '"') frame.quotes++;
    }
    if (frame.quotes < 3) frame.quotes = 0;
    if (frame.raw()) frame.multiLine = restOfLineIsBlank();
    frames_.push_back(frame);
}

void CSharpLexerBase::OnRawStringStart()
{
    int quotes = static_cast<int>(getText().size());
    bool multiLine = restOfLineIsBlank();
    while (true)
    {
        size_t c = _input->LA(1);
        if (c == EOF_) { error("Unterminated raw string literal."); return; }
        if (!multiLine && isNewLine(c)) { error("Newline in a single-line raw string literal."); return; }
        if (c == '"')
        {
            int n = run('"');
            if (n >= quotes)
            {
                if (n > quotes) error("The raw string literal has more closing quotes than opening quotes.");
                consumeChars(n);
                if ((_input->LA(1) == 'u' || _input->LA(1) == 'U') && _input->LA(2) == '8') consumeChars(2);
                return;
            }
            consumeChars(n);
            continue;
        }
        consumeChars(1);
    }
}

bool CSharpLexerBase::restOfLineIsBlank()
{
    for (ssize_t i = 1;; i++)
    {
        size_t c = _input->LA(i);
        if (c == EOF_ || isNewLine(c)) return true;
        if (c != ' ' && c != '\t' && c != 0x0B && c != 0x0C) return false;
    }
}

int CSharpLexerBase::run(size_t c)
{
    int n = 0;
    while (_input->LA(n + 1) == c) n++;
    return n;
}

void CSharpLexerBase::consumeChars(int n)
{
    for (int i = 0; i < n; i++) getInterpreter<antlr4::atn::LexerATNSimulator>()->consume(_input);
}

void CSharpLexerBase::error(const std::string &message)
{
    getErrorListenerDispatch().syntaxError(this, nullptr, getLine(), getCharPositionInLine(), message, nullptr);
}

std::unique_ptr<Token> CSharpLexerBase::makeToken(size_t type, size_t start, size_t line, size_t column, size_t channel)
{
    return _factory->create({this, _input}, type, "", channel, start, _input->index() - 1, line, column);
}

std::unique_ptr<Token> CSharpLexerBase::nextInString(Frame &frame)
{
    if (frame.part == TEXT) return scanText(frame);
    if (frame.part == FORMAT) return scanFormat(frame);
    if (frame.depth > 0) return nullptr;
    size_t c = _input->LA(1);
    if (c == '}')
    {
        size_t start = _input->index(), line = getLine(), column = getCharPositionInLine();
        int need = frame.raw() ? frame.dollars : 1;
        int n = run('}');
        if (n < need) error("The interpolation is closed by too few '}'.");
        consumeChars(std::min(n, need));
        frame.part = TEXT;
        return makeToken(CSharpLexer::INTERPOLATION_CLOSE, start, line, column);
    }
    if (c == ':' && _input->LA(2) != ':')
    {
        size_t start = _input->index(), line = getLine(), column = getCharPositionInLine();
        consumeChars(1);
        frame.part = FORMAT;
        return makeToken(CSharpLexer::COLON, start, line, column);
    }
    return nullptr;
}

std::unique_ptr<Token> CSharpLexerBase::scanText(Frame &frame)
{
    size_t start = _input->index(), line = getLine(), column = getCharPositionInLine();
    while (true)
    {
        size_t c = _input->LA(1);
        bool empty = _input->index() == start;
        if (c == EOF_)
        {
            if (!empty) return makeToken(CSharpLexer::INTERPOLATED_TEXT, start, line, column);
            error("Unterminated interpolated string.");
            frames_.pop_back();
            return makeToken(CSharpLexer::INTERPOLATED_STRING_END, start, line, column);
        }
        if (frame.raw())
        {
            if (c == '"')
            {
                int n = run('"');
                if (n < frame.quotes) { consumeChars(n); continue; }
                if (!empty) return makeToken(CSharpLexer::INTERPOLATED_TEXT, start, line, column);
                if (n > frame.quotes) error("The raw string literal has more closing quotes than opening quotes.");
                consumeChars(n);
                frames_.pop_back();
                return makeToken(CSharpLexer::INTERPOLATED_STRING_END, start, line, column);
            }
            if (c == '{')
            {
                int n = run('{');
                if (n < frame.dollars) { consumeChars(n); continue; }
                if (n - frame.dollars >= frame.dollars) error("Too many '{' for the number of '$' in the raw string literal.");
                if (n > frame.dollars) { consumeChars(n - frame.dollars); continue; }
                if (!empty) return makeToken(CSharpLexer::INTERPOLATED_TEXT, start, line, column);
                consumeChars(n);
                frame.part = HOLE;
                frame.depth = 0;
                return makeToken(CSharpLexer::INTERPOLATION_OPEN, start, line, column);
            }
            if (c == '}')
            {
                int n = run('}');
                if (n >= frame.dollars) error("Too many '}' for the number of '$' in the raw string literal.");
                consumeChars(n);
                continue;
            }
            if (!frame.multiLine && isNewLine(c))
            {
                error("Newline in a single-line raw string literal.");
                return endAfterError(start, line, column);
            }
            consumeChars(1);
            continue;
        }
        if (c == '"')
        {
            if (frame.verbatim && _input->LA(2) == '"') { consumeChars(2); continue; }
            if (!empty) return makeToken(CSharpLexer::INTERPOLATED_TEXT, start, line, column);
            consumeChars(1);
            frames_.pop_back();
            return makeToken(CSharpLexer::INTERPOLATED_STRING_END, start, line, column);
        }
        if (c == '{')
        {
            if (_input->LA(2) == '{') { consumeChars(2); continue; }
            if (!empty) return makeToken(CSharpLexer::INTERPOLATED_TEXT, start, line, column);
            consumeChars(1);
            frame.part = HOLE;
            frame.depth = 0;
            return makeToken(CSharpLexer::INTERPOLATION_OPEN, start, line, column);
        }
        if (c == '}')
        {
            if (_input->LA(2) != '}') error("A '}' in an interpolated string must be doubled.");
            consumeChars(_input->LA(2) == '}' ? 2 : 1);
            continue;
        }
        if (!frame.verbatim && c == '\\') { consumeEscape(); continue; }
        if (!frame.verbatim && isNewLine(c))
        {
            error("Newline in an interpolated string.");
            return endAfterError(start, line, column);
        }
        consumeChars(1);
    }
}

std::unique_ptr<Token> CSharpLexerBase::endAfterError(size_t start, size_t line, size_t column)
{
    frames_.pop_back();
    return makeToken(_input->index() == start ? CSharpLexer::INTERPOLATED_STRING_END : CSharpLexer::INTERPOLATED_TEXT, start, line, column);
}

std::unique_ptr<Token> CSharpLexerBase::scanFormat(Frame &frame)
{
    size_t start = _input->index(), line = getLine(), column = getCharPositionInLine();
    while (true)
    {
        size_t c = _input->LA(1);
        if (c == EOF_ || c == '}') break;
        if (!frame.raw() && !frame.verbatim && isNewLine(c)) break;
        if (!frame.raw() && c == '{') error("A '{' is not allowed in the format of an interpolation.");
        if (!frame.raw() && c == '"' && !(frame.verbatim && _input->LA(2) == '"')) break;
        consumeChars(c == '"' && frame.verbatim && !frame.raw() ? 2 : 1);
    }
    frame.part = HOLE;
    frame.depth = 0;
    if (_input->index() == start) return nextToken();
    return makeToken(CSharpLexer::INTERPOLATION_FORMAT, start, line, column);
}

void CSharpLexerBase::consumeEscape()
{
    size_t c = _input->LA(2);
    if (isEscape(c)) { consumeChars(2); return; }
    if (c == 'x')
    {
        consumeChars(2);
        int n = 0;
        while (n < 4 && isHex(_input->LA(1))) { consumeChars(1); n++; }
        if (n == 0) error("Invalid escape sequence.");
        return;
    }
    if (c == 'u' || c == 'U')
    {
        int want = c == 'u' ? 4 : 8;
        consumeChars(2);
        for (int i = 0; i < want; i++)
        {
            if (!isHex(_input->LA(1))) { error("Invalid escape sequence."); return; }
            consumeChars(1);
        }
        return;
    }
    error("Invalid escape sequence.");
    consumeChars(c == EOF_ ? 1 : 2);
}

void CSharpLexerBase::trackDepth(const Token &token)
{
    if (frames_.empty()) return;
    Frame &frame = frames_.back();
    if (frame.part != HOLE) return;
    switch (token.getType())
    {
    case CSharpLexer::OPEN_PARENS:
    case CSharpLexer::OPEN_BRACKET:
    case CSharpLexer::OPEN_BRACE:
        frame.depth++;
        break;
    case CSharpLexer::CLOSE_PARENS:
    case CSharpLexer::CLOSE_BRACKET:
    case CSharpLexer::CLOSE_BRACE:
        if (frame.depth > 0) frame.depth--;
        break;
    }
}

// -------------------------------------------------------------------------
// Preprocessor
// -------------------------------------------------------------------------

bool CSharpLexerBase::isActive() const
{
    return condition_.empty() || condition_.back();
}

std::unique_ptr<Token> CSharpLexerBase::nextToken()
{
    if (!pending_.empty())
    {
        auto tok = std::move(pending_.front());
        pending_.pop_front();
        return tok;
    }

    if (!frames_.empty())
    {
        auto inString = nextInString(frames_.back());
        if (inString) return inString;
    }

    auto tok = antlr4::Lexer::nextToken();
    trackDepth(*tok);

    if (tok->getChannel() == CSharpLexer::DIRECTIVE)
    {
        std::unique_ptr<Token> skipped;
        switch (tok->getType())
        {
        case CSharpLexer::DEFINE: handleDefine(); break;
        case CSharpLexer::UNDEF: handleUndef(); break;
        case CSharpLexer::IF: skipped = handleIf(); break;
        case CSharpLexer::ELIF: skipped = handleElif(); break;
        case CSharpLexer::ELSE: skipped = handleElse(); break;
        case CSharpLexer::ENDIF: handleEndif(); break;
        }
        if (skipped) pending_.push_back(std::move(skipped));
    }

    return tok;
}

void CSharpLexerBase::handleDefine()
{
    auto sym = symbolFromLine(collectLine());
    if (isActive() && !sym.empty()) symbols_.insert(sym);
}

void CSharpLexerBase::handleUndef()
{
    auto sym = symbolFromLine(collectLine());
    if (isActive() && !sym.empty()) symbols_.erase(sym);
}

std::unique_ptr<Token> CSharpLexerBase::handleIf()
{
    auto line = collectLine();
    bool result = isActive() && evaluate(line);
    condition_.push_back(result);
    taken_.push_back(result);
    return result ? nullptr : skipFalseBlock();
}

std::unique_ptr<Token> CSharpLexerBase::handleElif()
{
    auto line = collectLine();
    bool alreadyTaken = false;
    if (!taken_.empty()) { alreadyTaken = taken_.back(); taken_.pop_back(); }
    if (!condition_.empty()) condition_.pop_back();
    bool result = !alreadyTaken && isActive() && evaluate(line);
    condition_.push_back(result);
    taken_.push_back(alreadyTaken || result);
    return result ? nullptr : skipFalseBlock();
}

std::unique_ptr<Token> CSharpLexerBase::handleElse()
{
    collectLine();
    bool alreadyTaken = false;
    if (!taken_.empty()) { alreadyTaken = taken_.back(); taken_.pop_back(); }
    if (!condition_.empty()) condition_.pop_back();
    bool result = !alreadyTaken && isActive();
    condition_.push_back(result);
    taken_.push_back(true);
    return result ? nullptr : skipFalseBlock();
}

void CSharpLexerBase::handleEndif()
{
    collectLine();
    if (!condition_.empty()) condition_.pop_back();
    if (!taken_.empty()) taken_.pop_back();
}

std::vector<Token *> CSharpLexerBase::collectLine()
{
    lineStorage_.clear();
    std::vector<Token *> tokens;
    while (true)
    {
        auto t = antlr4::Lexer::nextToken();
        Token *p = t.get();
        size_t type = p->getType();
        lineStorage_.push_back(std::move(t));
        if (p->getChannel() != Token::HIDDEN_CHANNEL && p->getChannel() != CSharpLexer::COMMENTS_CHANNEL) tokens.push_back(p);
        if (type == CSharpLexer::DIRECTIVE_NEW_LINE || type == Token::EOF) break;
    }
    return tokens;
}

std::string CSharpLexerBase::symbolFromLine(const std::vector<Token *> &line)
{
    for (auto *t : line)
    {
        if (t->getType() == CSharpLexer::CONDITIONAL_SYMBOL) return t->getText();
    }
    return "";
}

std::unique_ptr<Token> CSharpLexerBase::skipFalseBlock()
{
    int depth = 1;
    bool atLineStart = true;
    size_t start = _input->index(), startLine = getLine(), startColumn = getCharPositionInLine();
    while (true)
    {
        size_t c = _input->LA(1);
        if (c == EOF_) break;
        if (isNewLine(c))
        {
            consumeChars(c == 0x0D && _input->LA(2) == 0x0A ? 2 : 1);
            atLineStart = true;
            continue;
        }
        if (atLineStart && (c == ' ' || c == '\t')) { consumeChars(1); continue; }
        if (atLineStart && c == '#')
        {
            auto kw = peekKeyword();
            if (kw == "if")
                depth++;
            else if (kw == "endif")
            {
                if (--depth == 0) break;
            }
            else if ((kw == "else" || kw == "elif") && depth == 1)
                break;
        }
        atLineStart = false;
        consumeChars(1);
    }
    return makeToken(CSharpLexer::SKIPPED_SECTION, start, startLine, startColumn, Token::HIDDEN_CHANNEL);
}

std::string CSharpLexerBase::peekKeyword()
{
    ssize_t i = 2;
    while (_input->LA(i) == ' ' || _input->LA(i) == '\t') i++;
    std::string s;
    size_t c;
    while (((c = _input->LA(i)) >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z'))
    {
        s += static_cast<char>(c);
        i++;
    }
    return s;
}

bool CSharpLexerBase::evaluate(const std::vector<Token *> &tokens)
{
    expr_ = tokens;
    epos_ = 0;
    return parseOr();
}

size_t CSharpLexerBase::peekType()
{
    if (epos_ < expr_.size())
    {
        size_t t = expr_[epos_]->getType();
        if (t != CSharpLexer::DIRECTIVE_NEW_LINE && t != Token::EOF) return t;
    }
    return Token::INVALID_TYPE;
}

Token *CSharpLexerBase::eConsume() { return expr_[epos_++]; }

bool CSharpLexerBase::parseOr()
{
    bool v = parseAnd();
    while (peekType() == CSharpLexer::OP_OR) { eConsume(); bool r = parseAnd(); v = r || v; }
    return v;
}

bool CSharpLexerBase::parseAnd()
{
    bool v = parseEq();
    while (peekType() == CSharpLexer::OP_AND) { eConsume(); bool r = parseEq(); v = r && v; }
    return v;
}

bool CSharpLexerBase::parseEq()
{
    bool v = parseUnary();
    if (peekType() == CSharpLexer::OP_EQ) { eConsume(); return v == parseUnary(); }
    if (peekType() == CSharpLexer::OP_NE) { eConsume(); return v != parseUnary(); }
    return v;
}

bool CSharpLexerBase::parseUnary()
{
    if (peekType() == CSharpLexer::BANG) { eConsume(); return !parseUnary(); }
    return parsePrimary();
}

bool CSharpLexerBase::parsePrimary()
{
    size_t t = peekType();
    if (t == CSharpLexer::TRUE) { eConsume(); return true; }
    if (t == CSharpLexer::FALSE) { eConsume(); return false; }
    if (t == CSharpLexer::CONDITIONAL_SYMBOL) return symbols_.count(eConsume()->getText()) > 0;
    if (t == CSharpLexer::OPEN_PARENS)
    {
        eConsume();
        bool v = parseOr();
        if (peekType() == CSharpLexer::CLOSE_PARENS) eConsume();
        return v;
    }
    return false;
}
