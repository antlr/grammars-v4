#pragma once
#include <memory>
#include <vector>
#include "antlr4-runtime.h"
#include "PlSqlPreprocessor.h"
#include "support/Utf8.h"

class PlSqlLexerBase : public antlr4::Lexer
{
public:
  PlSqlLexerBase(antlr4::CharStream *input) : Lexer(input) { };

public:
  // Values for conditional compilation, "debug:true, level:2"; to be set before the first token is read.
  void setPlsqlCcflags(const std::string &ccflags)
  {
    preprocessor.setCcflags(antlrcpp::Utf8::lenientDecode(ccflags));
  };

  void reset() override
  {
    reported = false;
    Lexer::reset();
  };

  void setInputStream(antlr4::IntStream *input) override
  {
    preprocessed = false;
    Lexer::setInputStream(input);
  };

  // SQL*Plus commands and conditional compilation go before the first token is read.
  std::unique_ptr<antlr4::Token> nextToken() override
  {
    if (!preprocessed)
    {
      std::u32string text = _input->size() == 0 ? std::u32string()
          : antlrcpp::Utf8::lenientDecode(_input->getText(antlr4::misc::Interval(static_cast<size_t>(0), _input->size() - 1)));
      std::u32string code = preprocessor.process(text);
      if (code != text)
      {
        size_t line = getLine();
        size_t column = getCharPositionInLine();
        auto stream = std::make_unique<antlr4::ANTLRInputStream>(antlrcpp::Utf8::lenientEncode(code));
        stream->name = _input->getSourceName();
        Lexer::setInputStream(stream.get());
        setLine(line);
        setCharPositionInLine(column);
        replaced.push_back(std::move(stream));
      }
      preprocessed = true;
    }
    if (!reported)
    {
      reported = true;
      for (const PlSqlPreprocessor::Problem &problem : preprocessor.getProblems())
      {
        getErrorListenerDispatch().syntaxError(this, nullptr, getLine() + problem.line - 1, problem.column,
            antlrcpp::Utf8::lenientEncode(problem.message), nullptr);
      }
    }
    return Lexer::nextToken();
  };

  bool IsQQuoteDelimiter()
  {
    ssize_t offset = static_cast<ssize_t>(tokenStartCharIndex) + 2 - static_cast<ssize_t>(getCharIndex());
    int opening = _input->LA(offset);
    int closing = _input->LA(-2);
    if (opening == '[') return closing == ']';
    if (opening == '{') return closing == '}';
    if (opening == '<') return closing == '>';
    if (opening == '(') return closing == ')';
    return closing == opening;
  };

private:
  PlSqlPreprocessor preprocessor;
  bool preprocessed = false;
  bool reported = false;
  // The lexer does not own its input streams. These live here, because tokens point to them.
  std::vector<std::unique_ptr<antlr4::CharStream>> replaced;
};
