#include "PlSqlPreprocessor.h"

#include <algorithm>
#include <cctype>
#include <functional>
#include <regex>
#include <sstream>

namespace
{
  std::unordered_set<std::u32string> withAbbreviations(const std::string &commands)
  {
    std::unordered_set<std::u32string> spellings;
    std::istringstream list(commands);
    for (std::string command; list >> command;)
    {
      std::u32string name(command.begin(), command.end());
      size_t bar = name.find(U'|');
      if (bar != std::u32string::npos)
      {
        name.erase(bar, 1);
      }
      size_t shortest = bar != std::u32string::npos ? bar : name.size();
      for (size_t length = shortest; length <= name.size(); length++)
      {
        spellings.insert(name.substr(0, length));
      }
    }
    return spellings;
  }

  /** '|' stands after the shortest abbreviation. Editing commands and one-letter ones are left out: too close to PL/SQL. */
  const std::unordered_set<std::u32string> COMMANDS = withAbbreviations(
      "acc|ept archive attribute bre|ak bti|tle cl|ear col|umn comp|ute conn|ect copy def|ine desc|ribe disc|onnect exit get help"
      " ho|st list passw|ord pau|se pri|nt pro|mpt quit recover rem|ark repf|ooter reph|eader run sav|e set sho|w shutdown spo|ol"
      " sta|rt startup store timi|ng tti|tle undef|ine var|iable whenever xquery");
  const std::u32string COMMAND_SIGNS = U"@!?";
  const std::unordered_set<std::u32string> EXECUTE = {U"exec", U"execute"};
  const std::unordered_set<std::u32string> COMMAND_LIKE_STATEMENTS =
      {U"exit when", U"set transaction", U"set constraint", U"set constraints", U"execute immediate"};
  const std::unordered_set<std::u32string> NOT_CALLS = {U"if", U"while", U"case", U"null"};
  const std::regex CALL(R"([^\s(;:='/-]+\s*(-\s*)?([(;]|--|/\*|$))");

  const std::unordered_set<std::u32string> CREATE_OPTIONS = {U"create", U"or", U"replace", U"editionable", U"noneditionable"};
  const std::unordered_set<std::u32string> STORED_UNITS = {U"function", U"procedure", U"package", U"trigger", U"type", U"library"};
  const std::unordered_set<std::u32string> BLOCK_STARTS = {U"declare", U"begin"};
  const std::unordered_set<std::u32string> STATEMENT_STARTS =
      {U"select", U"insert", U"update", U"delete", U"merge", U"create", U"alter", U"drop", U"declare", U"begin"};
  const std::u32string UNIT_END = U"end";
  const std::u32string TERMINATORS = U"/."; // of a unit, alone on a line
  const std::u32string WITH = U"with";
  const std::unordered_set<std::u32string> CODE_AFTER_WITH = {U"function", U"procedure"};
  const std::u32string AS = U"as";

  const std::u32string IF = U"$if";
  const std::u32string THEN = U"$then";
  const std::u32string ELSIF = U"$elsif";
  const std::u32string ELSE = U"$else";
  const std::u32string END = U"$end";
  const std::u32string ERROR = U"$error";
  const std::unordered_set<std::u32string> DIRECTIVES = {IF, THEN, ELSIF, ELSE, END, ERROR};
  const std::unordered_set<std::u32string> BRANCH_ENDS = {ELSIF, ELSE, END};

  const std::unordered_set<std::u32string> QUOTE_OPERATORS = {U"q", U"nq"}; // q'[it's]'
  const std::u32string OPENING_BRACKETS = U"[({<";
  const std::u32string CLOSING_BRACKETS = U"])}>";

  const std::regex WHITE_SPACE(R"(\s+)");
  const int NONE = -1;

  // --- characters ---

  /** The byte order mark is a blank too. */
  bool isBlank(char32_t c)
  {
    return (c < 128 && std::isspace(static_cast<int>(c))) || c == U'\u00A0' || c == U'\u3000' || c == U'\uFEFF';
  }

  bool isDigit(char32_t c)
  {
    return c < 128 && std::isdigit(static_cast<int>(c));
  }

  /** Beyond ASCII letters are not told from other characters, but the characters from U+D800 (emoji) are no letters. */
  bool isLetterOrDigit(char32_t c)
  {
    if (c < 128)
    {
      return std::isalnum(static_cast<int>(c));
    }
    return c < 0xD800 && !isBlank(c);
  }

  /** ASCII letters only, the words that matter are made of them. */
  std::u32string toLowerCase(std::u32string value)
  {
    std::transform(value.begin(), value.end(), value.begin(),
        [](char32_t c) { return c < 128 ? static_cast<char32_t>(std::tolower(static_cast<int>(c))) : c; });
    return value;
  }

  /** For std::regex. Characters beyond ASCII become ' ' if they are blanks, otherwise '_': a word stays a word. */
  std::string toAscii(const std::u32string &value)
  {
    std::string ascii(value.size(), ' ');
    std::transform(value.begin(), value.end(), ascii.begin(),
        [](char32_t c) { return c < 128 ? static_cast<char>(c) : isBlank(c) ? ' ' : '_'; });
    return ascii;
  }
}

/**
 * A condition of $IF. Every method reads one level of it, from OR down to a single value. A value is a bool, a number, or
 * nothing for NULL and for everything that is not allowed in a condition.
 */
struct PlSqlPreprocessor::Condition
{
  /** A comment, or in the group a word, a number or a sign. */
  static inline const std::regex TOKEN{R"(--.*|/\*[\s\S]*?\*/|([\w$#.]+|[<>!^~]=|<>|\S))"};
  static inline const std::regex WORD{R"([\w$#.]+)"};
  static inline const std::regex NUMBER{R"(-?[0-9]{1,10})"}; // PLS_INTEGER ends at 2147483647
  static inline const std::string END_OF_CONDITION;

  static inline const std::string OR = "or";
  static inline const std::string AND = "and";
  static inline const std::string NOT = "not";
  static inline const std::string IS = "is";
  static inline const std::string NULL_WORD = "null";
  static inline const std::string TRUE_WORD = "true";
  static inline const std::string FALSE_WORD = "false";

  /** What an operator says about its operands. */
  static inline const std::unordered_map<std::string, std::function<bool(const Value &, const Value &)>> COMPARISONS = {
      {"=", std::equal_to<>()},
      {"<>", std::not_equal_to<>()},
      {"!=", std::not_equal_to<>()},
      {"^=", std::not_equal_to<>()},
      {"~=", std::not_equal_to<>()},
      {"<", std::less<>()},
      {"<=", std::less_equal<>()},
      {">", std::greater<>()},
      {">=", std::greater_equal<>()}};

  static inline const std::string FLAG_PREFIX = "$$";
  static inline const std::string OWNER_PREFIX = "sys.";
  static inline const std::string VERSION = "dbms_db_version.version";
  static inline const std::string VERSION_LIMIT = "dbms_db_version.ver_le_";
  static inline const long long LATEST_VERSION = 23;

  const std::unordered_map<std::string, Value> &flags;
  std::vector<std::string> tokens;
  size_t current = 0;

  Condition(const std::u32string &text, const std::unordered_map<std::string, Value> &flags) : flags(flags)
  {
    const std::string ascii = toAscii(toLowerCase(text));
    for (std::sregex_iterator match(ascii.begin(), ascii.end(), TOKEN), last; match != last; ++match)
    {
      if ((*match)[1].matched)
      {
        tokens.push_back((*match)[1]);
      }
    }
    tokens.push_back(END_OF_CONDITION);
  }

  bool isTrue()
  {
    Value value = disjunction();
    return accept(END_OF_CONDITION) && value == Value(true);
  }

  Value disjunction()
  {
    Value value = conjunction();
    while (accept(OR))
    {
      value = combine(value, conjunction(), true);
    }
    return value;
  }

  Value conjunction()
  {
    Value value = negation();
    while (accept(AND))
    {
      value = combine(value, negation(), false);
    }
    return value;
  }

  /** One decisive value is enough, even if the other one is NULL: TRUE for OR, FALSE for AND. */
  static Value combine(const Value &left, const Value &right, bool decisive)
  {
    if (left == Value(decisive) || right == Value(decisive))
    {
      return decisive;
    }
    if (std::holds_alternative<bool>(left) && std::holds_alternative<bool>(right))
    {
      return !decisive;
    }
    return {};
  }

  Value negation()
  {
    if (accept(NOT))
    {
      Value value = negation();
      if (std::holds_alternative<bool>(value))
      {
        return !std::get<bool>(value);
      }
      return {};
    }
    return comparison();
  }

  Value comparison()
  {
    Value left = operand();
    if (accept(IS))
    {
      bool isNegated = accept(NOT);
      if (accept(NULL_WORD))
      {
        return std::holds_alternative<std::monostate>(left) != isNegated;
      }
      return {};
    }
    const std::string symbol = tokens[current];
    if (COMPARISONS.count(symbol) > 0)
    {
      current++;
      return compare(left, symbol, operand());
    }
    return left;
  }

  static Value compare(const Value &left, const std::string &symbol, const Value &right)
  {
    if (left.index() != right.index() || std::holds_alternative<std::monostate>(left))
    {
      return {};
    }
    return COMPARISONS.at(symbol)(left, right);
  }

  Value operand()
  {
    if (accept("("))
    {
      Value value = disjunction();
      return accept(")") ? value : Value();
    }
    const std::string sign = accept("-") ? "-" : "";
    const std::string word = tokens[current];
    if (!std::regex_match(word, WORD))
    {
      return {}; // the token stays, so the condition is not true
    }
    current++;
    return valueOf(sign + word);
  }

  /** The value of a flag, of a constant of a package or of a literal. */
  Value valueOf(const std::string &word) const
  {
    const std::string name = withoutPrefix(withoutPrefix(word, FLAG_PREFIX), OWNER_PREFIX);
    auto known = flags.find(VERSION);
    const Value version = known != flags.end() ? known->second : Value(LATEST_VERSION);
    if (name == VERSION)
    {
      return version;
    }
    if (name.compare(0, VERSION_LIMIT.size(), VERSION_LIMIT) == 0) // VER_LE_12_1 is true up to version 12
    {
      const std::string limit = withoutPrefix(name, VERSION_LIMIT);
      return compare(version, "<=", literal(limit.substr(0, limit.find('_'))));
    }
    auto flag = flags.find(name);
    return flag != flags.end() ? flag->second : literal(name);
  }

  static std::string withoutPrefix(const std::string &word, const std::string &prefix)
  {
    return word.compare(0, prefix.size(), prefix) == 0 ? word.substr(prefix.size()) : word;
  }

  static Value literal(const std::string &word)
  {
    if (word == TRUE_WORD || word == FALSE_WORD)
    {
      return word == TRUE_WORD;
    }
    if (std::regex_match(word, NUMBER))
    {
      return std::stoll(word);
    }
    return {};
  }

  bool accept(const std::string &token)
  {
    if (tokens[current] != token)
    {
      return false;
    }
    current++;
    return true;
  }
};

/** Values for conditions in the format of PLSQL_CCFLAGS, package constants too: "debug:true, level:2, dbms_db_version.version:19". */
void PlSqlPreprocessor::setCcflags(const std::u32string &ccflags)
{
  flags.clear();
  std::istringstream list(std::regex_replace(toAscii(toLowerCase(ccflags)), WHITE_SPACE, ""));
  for (std::string flag; std::getline(list, flag, ',');)
  {
    size_t colon = flag.find(':');
    if (colon != std::string::npos)
    {
      flags[flag.substr(0, colon)] = Condition::literal(flag.substr(colon + 1));
    }
  }
}

const std::vector<PlSqlPreprocessor::Problem> &PlSqlPreprocessor::getProblems() const
{
  return problems;
}

std::u32string PlSqlPreprocessor::process(const std::u32string &input)
{
  problems.clear();
  openCall = NONE;
  text = input;
  output = input;
  removeCommands();
  if (input.find(U'$') != std::u32string::npos)
  {
    text = output;
    removeDirectives();
  }
  return output;
}

// --- SQL*Plus ---

void PlSqlPreprocessor::removeCommands()
{
  int end = 0;
  for (int start = skipTrivia(0); start < length(); start = skipTrivia(end))
  {
    bool isFirst = startsLine(start, end);
    if (isFirst && isCommand(start, end))
    {
      end = joinLines(start);
      removePart(start, end);
    }
    else if (isFirst && isCommandWord(EXECUTE, start))
    {
      end = joinLines(start);
      removeExecute(start, end);
    }
    else
    {
      dropOpenCall(end);
      end = codeEnd(start, end);
      adaptCode(start, end);
    }
  }
}

bool PlSqlPreprocessor::isCommand(int pos, int previousEnd) const
{
  return isSign(COMMAND_SIGNS, pos) || startsWith(U"$ ", pos)
      || isTerminator(pos, previousEnd) // it ends nothing here, so it means "run it again"
      || isCommandWord(COMMANDS, pos);
}

/** Not in EXIT WHEN, run := 1, save(1), list.x and get%type: they begin like a command but are code. */
bool PlSqlPreprocessor::isCommandWord(const std::unordered_set<std::u32string> &words, int pos) const
{
  int end = wordEnd(pos);
  return isOneOf(words, pos) && COMMAND_LIKE_STATEMENTS.count(wordAt(pos) + U" " + wordAt(next(pos))) == 0
      && !startsWith(U":=", skipTrivia(end)) && !isSign(U"(.%", end);
}

/** Removes the hyphens that join the lines of a command and returns its end. */
int PlSqlPreprocessor::joinLines(int start)
{
  if (isSign(TERMINATORS, start))
  {
    return start + 1;
  }
  int end = nextLine(start);
  for (int pos = start; pos < end; pos++)
  {
    if (isContinuation(pos))
    {
      output[pos] = U' ';
      end = nextLine(end);
    }
  }
  return end;
}

/** '-' at the end of a line joins the next line to a command. So does a row of dashes, but nobody means it. */
bool PlSqlPreprocessor::isContinuation(int pos) const
{
  return text[pos] == U'-' && isLastOnLine(pos) && (pos == 0 || text[pos - 1] != U'-');
}

/** The parser wants a ';' after a call. The next removed part has a place for it. */
void PlSqlPreprocessor::removePart(int start, int end)
{
  blank(start, end);
  if (openCall != NONE)
  {
    output[start] = U';';
    openCall = NONE;
  }
}

/** Code follows at once: no place for the ';'. The call goes, or the parser would not understand the code. */
void PlSqlPreprocessor::dropOpenCall(int end)
{
  if (openCall != NONE)
  {
    blank(openCall + 1, end); // the first character may be the ';' of the call before it
    openCall = NONE;
  }
}

/** A block or a call stays without its EXECUTE. The parser knows no other statements outside of a unit. */
void PlSqlPreprocessor::removeExecute(int start, int end)
{
  int call = skipBlanks(wordEnd(start));
  bool isCall = !isOneOf(NOT_CALLS, call)
      && std::regex_search(toAscii(text.substr(call, end - call)), CALL, std::regex_constants::match_continuous);
  bool stays = isCall || isOneOf(BLOCK_STARTS, call);
  removePart(start, stays ? call : end);
  if (stays && adaptCode(call, end) != U';')
  {
    openCall = start;
  }
}

/** The end of a statement or a unit. Strings, quoted names and comments hide the terminators. Reports a misplaced '/'. */
int PlSqlPreprocessor::codeEnd(int start, int previousEnd)
{
  bool isInUnit = isUnit(start);
  bool endsAtSemicolon = !isInUnit;
  int beforeLast = start;
  int last = start;
  int end = previousEnd;
  for (int pos = start; pos < length(); pos = skipTrivia(end))
  {
    char32_t sign = text[pos];
    if (isTerminator(pos, end))
    {
      if (isInUnit && (isWord(UNIT_END, last) || (isWord(UNIT_END, beforeLast) && isName(last))))
      {
        report(pos, std::u32string(U"missing ';' at '") + sign + U"'");
      }
      return sign == U'/' ? pos + 1 : end; // '.' is a command of its own
    }
    if (sign == U';' && endsAtSemicolon)
    {
      return pos + 1;
    }
    if (sign == U'/' && isMisplaced(pos, end))
    {
      report(pos, U"'/' is not alone on its line");
    }
    if (isWord(WITH, pos) && isOneOf(CODE_AFTER_WITH, next(pos)) && !isWord(AS, next(next(pos))))
    {
      endsAtSemicolon = false;
    }
    beforeLast = last;
    last = pos;
    end = tokenEnd(pos);
  }
  return length();
}

/** A unit holds semicolons and ends at '/'. The text of ALL_SOURCE starts without CREATE. */
bool PlSqlPreprocessor::isUnit(int start) const
{
  int kind = start;
  while (isOneOf(CREATE_OPTIONS, kind))
  {
    kind = next(kind);
  }
  return isOneOf(STORED_UNITS, kind) || isOneOf(BLOCK_STARTS, start) || startsWith(U"<<", start);
}

/** '/' or '.' without other code on its line. */
bool PlSqlPreprocessor::isTerminator(int pos, int previousEnd) const
{
  return isSign(TERMINATORS, pos) && endsLine(pos) && startsLine(pos, previousEnd);
}

/** A '/' that divides nothing: it follows a ';', or a statement follows on its line. */
bool PlSqlPreprocessor::isMisplaced(int slash, int previousEnd) const
{
  if (endsLine(slash))
  {
    return text[previousEnd - 1] == U';';
  }
  return startsLine(slash, previousEnd) && isOneOf(STATEMENT_STARTS, skipBlanks(slash + 1));
}

/** Replaces substitution variables, removes hyphens that join lines. Returns the first character of the last token. */
char32_t PlSqlPreprocessor::adaptCode(int start, int end)
{
  char32_t last = U' ';
  for (int pos = skipTrivia(start); pos < end; pos = skipTrivia(tokenEnd(pos)))
  {
    last = text[pos];
    if (last == U'&')
    {
      replaceVariable(pos);
    }
    else if (isContinuation(pos) && isSign(U",);", skipTrivia(pos + 1)))
    {
      output[pos] = U' '; // no minus can stand here, so it joins two lines
    }
  }
  return last;
}

/** &name, &&name. and &1 become names of the same length. */
void PlSqlPreprocessor::replaceVariable(int pos)
{
  int name = pos + 1;
  if (skipTrivia(name) > name)
  {
    return;
  }
  output[pos] = U'x';
  int dot = wordEnd(name);
  if (dot > name && startsWith(U".", dot)) // it ends the name: &schema..table, &prefix._log
  {
    output[dot] = isName(dot + 1) ? U'_' : U' ';
  }
}

// --- conditional compilation ---

void PlSqlPreprocessor::removeDirectives()
{
  int pos = processBranch(0, true);
  while (pos < length())
  {
    pos = processBranch(removeUnexpected(pos), true);
  }
}

/** Removes the directives inside a branch. Returns the position of the directive that ends it. */
int PlSqlPreprocessor::processBranch(int start, bool isActive)
{
  int pos = skipTrivia(start);
  while (pos < length() && !isOneOf(BRANCH_ENDS, pos))
  {
    pos = skipTrivia(removeDirective(pos, isActive));
  }
  return pos;
}

/** Returns the end of the directive, or of the token if it is none. */
int PlSqlPreprocessor::removeDirective(int pos, bool isActive)
{
  const std::u32string word = wordAt(pos);
  if (word == IF)
  {
    return removeSelection(pos, isActive);
  }
  if (word == ERROR)
  {
    return removeError(pos, isActive);
  }
  if (word == THEN)
  {
    return removeUnexpected(pos);
  }
  return tokenEnd(pos);
}

/** $IF ... $END: at most one branch stays. */
int PlSqlPreprocessor::removeSelection(int start, bool isActive)
{
  bool isSearching = isActive;
  int removed = start; // from here to the next kept branch everything goes
  int branch = start;
  int pos = start;
  while (pos < length() && !isWord(END, pos))
  {
    bool isElse = isWord(ELSE, pos);
    int headEnd = isElse ? pos : nextDirective(wordEnd(pos)); // the $ELSE itself or the $THEN
    bool isComplete = isElse || isWord(THEN, headEnd);
    if (!isComplete)
    {
      reportMissing(pos, THEN);
    }
    bool isTaken = isSearching && isComplete && (isElse || isTrue(wordEnd(pos), headEnd));
    branch = isComplete ? wordEnd(headEnd) : headEnd;
    pos = processBranch(branch, isTaken);
    if (isTaken)
    {
      blank(removed, branch);
      removed = pos;
      isSearching = false;
    }
    if (isElse && pos < length() && !isWord(END, pos))
    {
      reportUnexpected(pos);
    }
  }
  if (pos == length())
  {
    reportMissing(start, END);
  }
  blank(removed, isWord(END, pos) ? wordEnd(pos) : branch); // without $END the last branch stays
  return wordEnd(pos);
}

/** Evaluates a condition. Reports a name with only one '$': it is no flag. */
bool PlSqlPreprocessor::isTrue(int start, int end)
{
  for (int pos = skipTrivia(start); pos < end; pos = skipTrivia(tokenEnd(pos)))
  {
    if (isSign(U"$", pos) && !startsWith(U"$$", pos))
    {
      reportUnexpected(pos);
    }
  }
  return Condition(text.substr(start, end - start), flags).isTrue();
}

int PlSqlPreprocessor::nextDirective(int start) const
{
  int pos = skipTrivia(start);
  while (pos < length() && !isOneOf(DIRECTIVES, pos))
  {
    pos = skipTrivia(tokenEnd(pos));
  }
  return pos;
}

int PlSqlPreprocessor::removeError(int start, bool isActive)
{
  int messageEnd = nextDirective(wordEnd(start));
  if (!isWord(END, messageEnd))
  {
    reportMissing(start, END);
    return blank(start, nextLine(start));
  }
  if (isActive)
  {
    std::u32string message = text.substr(start, messageEnd - start);
    message.erase(message.find_last_not_of(U" \t\n\v\f\r") + 1);
    report(start, message);
  }
  return blank(start, wordEnd(messageEnd));
}

int PlSqlPreprocessor::removeUnexpected(int pos)
{
  reportUnexpected(pos);
  return blank(pos, wordEnd(pos));
}

void PlSqlPreprocessor::reportUnexpected(int pos)
{
  report(pos, U"unexpected '" + wordAt(pos) + U"'");
}

void PlSqlPreprocessor::reportMissing(int pos, const std::u32string &partner)
{
  report(pos, U"'" + wordAt(pos) + U"' without '" + partner + U"'");
}

// --- words, tokens and lines ---

int PlSqlPreprocessor::length() const
{
  return static_cast<int>(text.size());
}

bool PlSqlPreprocessor::isWord(const std::u32string &word, int pos) const
{
  return wordAt(pos) == word;
}

bool PlSqlPreprocessor::isOneOf(const std::unordered_set<std::u32string> &words, int pos) const
{
  return words.count(wordAt(pos)) > 0;
}

/** In lower case; empty if there is no word. */
std::u32string PlSqlPreprocessor::wordAt(int pos) const
{
  return toLowerCase(text.substr(pos, wordEnd(pos) - pos));
}

/** The position of the token after the word. */
int PlSqlPreprocessor::next(int pos) const
{
  return skipTrivia(wordEnd(pos));
}

/** v$end is one word, 1$end are two. */
int PlSqlPreprocessor::wordEnd(int start) const
{
  bool isNumber = start < length() && isDigit(text[start]);
  std::u32string_view signs = isNumber ? U"_#" : U"_#$";
  int end = start;
  while (end < length() && (isLetterOrDigit(text[end]) || signs.find(text[end]) != std::u32string_view::npos))
  {
    end++;
  }
  return end;
}

bool PlSqlPreprocessor::isName(int pos) const
{
  return wordEnd(pos) > pos || startsWith(U"\"", pos);
}

bool PlSqlPreprocessor::isSign(std::u32string_view signs, int pos) const
{
  return pos < length() && signs.find(text[pos]) != std::u32string_view::npos;
}

bool PlSqlPreprocessor::startsWith(std::u32string_view prefix, int pos) const
{
  return pos <= length() && text.compare(pos, prefix.size(), prefix) == 0;
}

/** The end of a word, of a string, of a quoted name or of a single other character. */
int PlSqlPreprocessor::tokenEnd(int start) const
{
  if (isSign(U"'\"", start))
  {
    return quotedEnd(start);
  }
  int end = wordEnd(start);
  if (isOneOf(QUOTE_OPERATORS, start) && startsWith(U"'", end) && end + 2 < length())
  {
    char32_t opening = text[end + 1];
    size_t bracket = OPENING_BRACKETS.find(opening);
    char32_t closing = bracket == std::u32string::npos ? opening : CLOSING_BRACKETS[bracket];
    size_t found = text.find(std::u32string{closing, U'\''}, end + 2);
    return found == std::u32string::npos ? end : static_cast<int>(found) + 2;
  }
  return std::max(end, start + 1);
}

/** it''s are two strings side by side. A quote without a partner is a single character, a name does not leave its line. */
int PlSqlPreprocessor::quotedEnd(int start) const
{
  char32_t quote = text[start];
  size_t close = text.find(quote, start + 1);
  bool isClosed = close != std::u32string::npos && (quote == U'\'' || !hasLineBreak(start, static_cast<int>(close)));
  return isClosed ? static_cast<int>(close) + 1 : start + 1;
}

/** Skips blanks, line breaks and comments. */
int PlSqlPreprocessor::skipTrivia(int start) const
{
  int pos = start;
  while (pos < length())
  {
    if (isBlank(text[pos]))
    {
      pos++;
    }
    else if (startsWith(U"--", pos))
    {
      pos = nextLine(pos);
    }
    else if (startsWith(U"/*", pos))
    {
      size_t close = text.find(U"*/", pos + 2);
      pos = close == std::u32string::npos ? length() : static_cast<int>(close) + 2;
    }
    else
    {
      break;
    }
  }
  return pos;
}

/** Skips blanks up to the end of the line. */
int PlSqlPreprocessor::skipBlanks(int start) const
{
  int pos = start;
  while (pos < length() && text[pos] != U'\n' && isBlank(text[pos]))
  {
    pos++;
  }
  return pos;
}

/** No code stands before the position on its line; previousEnd is the end of the code before it. */
bool PlSqlPreprocessor::startsLine(int pos, int previousEnd) const
{
  return previousEnd == 0 || hasLineBreak(previousEnd - 1, pos); // a removed command ends after its line break
}

/** No code stands after the character on its line. */
bool PlSqlPreprocessor::endsLine(int pos) const
{
  int following = skipTrivia(pos + 1);
  return following == length() || hasLineBreak(pos, following);
}

/** Not even a comment stands after the character on its line. */
bool PlSqlPreprocessor::isLastOnLine(int pos) const
{
  int following = skipBlanks(pos + 1);
  return following == length() || text[following] == U'\n';
}

bool PlSqlPreprocessor::hasLineBreak(int start, int end) const
{
  return std::u32string_view(text).substr(start, end - start).find(U'\n') != std::u32string_view::npos;
}

int PlSqlPreprocessor::nextLine(int pos) const
{
  size_t end = text.find(U'\n', pos);
  return end == std::u32string::npos ? length() : static_cast<int>(end) + 1;
}

/** Returns the end. */
int PlSqlPreprocessor::blank(int start, int end)
{
  for (int pos = start; pos < end; pos++)
  {
    if (output[pos] != U'\n' && output[pos] != U'\r')
    {
      output[pos] = U' ';
    }
  }
  return end;
}

void PlSqlPreprocessor::report(int pos, const std::u32string &message)
{
  std::u32string_view before = std::u32string_view(text).substr(0, pos);
  int line = static_cast<int>(std::count(before.begin(), before.end(), U'\n')) + 1;
  size_t lineStart = before.rfind(U'\n') + 1; // 0 if there is no line break: npos + 1
  problems.push_back({line, static_cast<int>(before.size() - lineStart), message});
}
