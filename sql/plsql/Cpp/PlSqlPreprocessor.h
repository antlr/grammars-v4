#pragma once
#include <string>
#include <string_view>
#include <unordered_map>
#include <unordered_set>
#include <variant>
#include <vector>

/**
 * Removes what Oracle handles before the PL/SQL compiler sees the text:
 * SQL*Plus commands (SET, PROMPT, SPOOL, EXEC, &name, ...) and conditional
 * compilation ($IF, $ERROR). PlSqlLexerBase runs it before the first token.
 *
 * The removed text becomes spaces and line breaks stay, so positions do not
 * change. Of "exec p.x" the call stays, "&name" becomes the name "xname". A
 * condition is evaluated like in Oracle: a flag without a value is NULL,
 * DBMS_DB_VERSION is the latest version unless it is set.
 *
 * The same class exists for every target. Keep them alike.
 */
class PlSqlPreprocessor
{
public:
  /** An error that the parser cannot see. */
  struct Problem
  {
    int line;
    int column;
    std::u32string message;
  };

  /** Values for conditions in the format of PLSQL_CCFLAGS, package constants too: "debug:true, level:2, dbms_db_version.version:19". */
  void setCcflags(const std::u32string &ccflags);

  const std::vector<Problem> &getProblems() const;

  std::u32string process(const std::u32string &input);

private:
  /** A value in a condition: a bool, a number, or nothing for NULL and for everything that is not allowed there. */
  using Value = std::variant<std::monostate, bool, long long>;

  struct Condition;

  std::unordered_map<std::string, Value> flags;
  std::vector<Problem> problems;
  std::u32string text;
  std::u32string output;

  /** The start of an EXECUTE line whose call has no ';' yet. */
  int openCall = -1;

  // --- SQL*Plus ---

  void removeCommands();
  bool isCommand(int pos, int previousEnd) const;
  bool isCommandWord(const std::unordered_set<std::u32string> &words, int pos) const;
  int joinLines(int start);
  bool isContinuation(int pos) const;
  void removePart(int start, int end);
  void dropOpenCall(int end);
  void removeExecute(int start, int end);
  int codeEnd(int start, int previousEnd);
  bool isUnit(int start) const;
  bool isTerminator(int pos, int previousEnd) const;
  bool isMisplaced(int slash, int previousEnd) const;
  char32_t adaptCode(int start, int end);
  void replaceVariable(int pos);

  // --- conditional compilation ---

  void removeDirectives();
  int processBranch(int start, bool isActive);
  int removeDirective(int pos, bool isActive);
  int removeSelection(int start, bool isActive);
  bool isTrue(int start, int end);
  int nextDirective(int start) const;
  int removeError(int start, bool isActive);
  int removeUnexpected(int pos);
  void reportUnexpected(int pos);
  void reportMissing(int pos, const std::u32string &partner);

  // --- words, tokens and lines ---

  int length() const;
  bool isWord(const std::u32string &word, int pos) const;
  bool isOneOf(const std::unordered_set<std::u32string> &words, int pos) const;
  std::u32string wordAt(int pos) const;
  int next(int pos) const;
  int wordEnd(int start) const;
  bool isName(int pos) const;
  bool isSign(std::u32string_view signs, int pos) const;
  bool startsWith(std::u32string_view prefix, int pos) const;
  int tokenEnd(int start) const;
  int quotedEnd(int start) const;
  int skipTrivia(int start) const;
  int skipBlanks(int start) const;
  bool startsLine(int pos, int previousEnd) const;
  bool endsLine(int pos) const;
  bool isLastOnLine(int pos) const;
  bool hasLineBreak(int start, int end) const;
  int nextLine(int pos) const;
  int blank(int start, int end);
  void report(int pos, const std::u32string &message);
};
