// Removes what Oracle handles before the PL/SQL compiler sees the text:
// SQL*Plus commands (SET, PROMPT, SPOOL, EXEC, &name, ...) and conditional
// compilation ($IF, $ERROR). PlSqlLexerBase runs it before the first token.
//
// The removed text becomes spaces and line breaks stay, so positions do not
// change. Of "exec p.x" the call stays, "&name" becomes the name "xname". A
// condition is evaluated like in Oracle: a flag without a value is NULL,
// DBMS_DB_VERSION is the latest version unless it is set.
//
// The same class exists for every target. Keep them alike.

import 'dart:math';

/// An error that the parser cannot see.
class Problem {
  final int line;
  final int column;
  final String message;

  Problem(this.line, this.column, this.message);
}

class PlSqlPreprocessor {
  /// '|' stands after the shortest abbreviation. Editing commands and one-letter ones are left out: too close to PL/SQL.
  static final Set<String> _commands = _withAbbreviations(
      'acc|ept archive attribute bre|ak bti|tle cl|ear col|umn comp|ute conn|ect copy def|ine desc|ribe disc|onnect exit get help'
      ' ho|st list passw|ord pau|se pri|nt pro|mpt quit recover rem|ark repf|ooter reph|eader run sav|e set sho|w shutdown spo|ol'
      ' sta|rt startup store timi|ng tti|tle undef|ine var|iable whenever xquery');
  static const String _commandSigns = '@!?';
  static const Set<String> _execute = {'exec', 'execute'};
  static const Set<String> _commandLikeStatements = {
    'exit when',
    'set transaction',
    'set constraint',
    'set constraints',
    'execute immediate'
  };
  static const Set<String> _notCalls = {'if', 'while', 'case', 'null'};
  static final RegExp _call = RegExp(r"[^\s(;:='/-]+\s*(-\s*)?([(;]|--|/\*|$)");

  static const Set<String> _createOptions = {'create', 'or', 'replace', 'editionable', 'noneditionable'};
  static const Set<String> _storedUnits = {'function', 'procedure', 'package', 'trigger', 'type', 'library'};
  static const Set<String> _blockStarts = {'declare', 'begin'};
  static const Set<String> _statementStarts = {
    'select',
    'insert',
    'update',
    'delete',
    'merge',
    'create',
    'alter',
    'drop',
    'declare',
    'begin'
  };
  static const String _unitEnd = 'end';
  static const String _terminators = '/.'; // of a unit, alone on a line
  static const String _with = 'with';
  static const Set<String> _codeAfterWith = {'function', 'procedure'};
  static const String _as = 'as';

  static const String _if = r'$if';
  static const String _then = r'$then';
  static const String _elsif = r'$elsif';
  static const String _else = r'$else';
  static const String _end = r'$end';
  static const String _error = r'$error';
  static const Set<String> _directives = {_if, _then, _elsif, _else, _end, _error};
  static const Set<String> _branchEnds = {_elsif, _else, _end};

  static const Set<String> _quoteOperators = {'q', 'nq'}; // q'[it's]'
  static const String _openingBrackets = '[({<';
  static const String _closingBrackets = '])}>';

  static final RegExp _whiteSpace = RegExp(r'\s+');
  static const int _none = -1;

  // A letter or a digit, a digit, a blank (the byte order mark is one too).
  static final RegExp _letterOrDigit = RegExp(r'[\p{L}\p{Nd}]', unicode: true);
  static final RegExp _digit = RegExp(r'\p{Nd}', unicode: true);
  static final RegExp _blankCharacter = RegExp(r'\s');

  final Map<String, Object?> _flags = {};
  final List<Problem> _problems = [];
  String _text = '';
  List<String> _output = [];

  /// The start of an EXECUTE line whose call has no ';' yet.
  int _openCall = _none;

  /// Values for conditions in the format of PLSQL_CCFLAGS, package constants too: "debug:true, level:2, dbms_db_version.version:19".
  void setCcflags(String ccflags) {
    _flags.clear();
    for (final flag in ccflags.toLowerCase().replaceAll(_whiteSpace, '').split(',')) {
      final colon = flag.indexOf(':');
      if (colon >= 0) {
        _flags[flag.substring(0, colon)] = _Condition.literal(flag.substring(colon + 1));
      }
    }
  }

  List<Problem> getProblems() {
    return _problems;
  }

  String process(String input) {
    _problems.clear();
    _openCall = _none;
    _text = input;
    _output = input.split('');
    _removeCommands();
    if (input.contains(r'$')) {
      _text = _output.join();
      _removeDirectives();
    }
    return _output.join();
  }

  // --- SQL*Plus ---

  static Set<String> _withAbbreviations(String commands) {
    final spellings = <String>{};
    for (final command in commands.split(' ')) {
      final name = command.replaceAll('|', '');
      final shortest = command.contains('|') ? command.indexOf('|') : name.length;
      for (var length = shortest; length <= name.length; length++) {
        spellings.add(name.substring(0, length));
      }
    }
    return spellings;
  }

  void _removeCommands() {
    var end = 0;
    for (var start = _skipTrivia(0); start < _text.length; start = _skipTrivia(end)) {
      final isFirst = _startsLine(start, end);
      if (isFirst && _isCommand(start, end)) {
        end = _joinLines(start);
        _removePart(start, end);
      } else if (isFirst && _isCommandWord(_execute, start)) {
        end = _joinLines(start);
        _removeExecute(start, end);
      } else {
        _dropOpenCall(end);
        end = _codeEnd(start, end);
        _adaptCode(start, end);
      }
    }
  }

  bool _isCommand(int pos, int previousEnd) {
    return _isSign(_commandSigns, pos) ||
        _text.startsWith(r'$ ', pos) ||
        _isTerminator(pos, previousEnd) || // it ends nothing here, so it means "run it again"
        _isCommandWord(_commands, pos);
  }

  /// Not in EXIT WHEN, run := 1, save(1), list.x and get%type: they begin like a command but are code.
  bool _isCommandWord(Set<String> words, int pos) {
    final end = _wordEnd(pos);
    return _isOneOf(words, pos) &&
        !_commandLikeStatements.contains(_wordAt(pos) + ' ' + _wordAt(_next(pos))) &&
        !_text.startsWith(':=', _skipTrivia(end)) &&
        !_isSign('(.%', end);
  }

  /// Removes the hyphens that join the lines of a command and returns its end.
  int _joinLines(int start) {
    if (_isSign(_terminators, start)) {
      return start + 1;
    }
    var end = _nextLine(start);
    for (var pos = start; pos < end; pos++) {
      if (_isContinuation(pos)) {
        _output[pos] = ' ';
        end = _nextLine(end);
      }
    }
    return end;
  }

  /// '-' at the end of a line joins the next line to a command. So does a row of dashes, but nobody means it.
  bool _isContinuation(int pos) {
    return _text[pos] == '-' && _isLastOnLine(pos) && (pos == 0 || _text[pos - 1] != '-');
  }

  /// The parser wants a ';' after a call. The next removed part has a place for it.
  void _removePart(int start, int end) {
    _blank(start, end);
    if (_openCall != _none) {
      _output[start] = ';';
      _openCall = _none;
    }
  }

  /// Code follows at once: no place for the ';'. The call goes, or the parser would not understand the code.
  void _dropOpenCall(int end) {
    if (_openCall != _none) {
      _blank(_openCall + 1, end); // the first character may be the ';' of the call before it
      _openCall = _none;
    }
  }

  /// A block or a call stays without its EXECUTE. The parser knows no other statements outside of a unit.
  void _removeExecute(int start, int end) {
    final call = _skipBlanks(_wordEnd(start));
    final isCall = !_isOneOf(_notCalls, call) && _call.matchAsPrefix(_text.substring(call, end)) != null;
    final stays = isCall || _isOneOf(_blockStarts, call);
    _removePart(start, stays ? call : end);
    if (stays && _adaptCode(call, end) != ';') {
      _openCall = start;
    }
  }

  /// The end of a statement or a unit. Strings, quoted names and comments hide the terminators. Reports a misplaced '/'.
  int _codeEnd(int start, int previousEnd) {
    final isInUnit = _isUnit(start);
    var endsAtSemicolon = !isInUnit;
    var beforeLast = start;
    var last = start;
    var end = previousEnd;
    for (var pos = start; pos < _text.length; pos = _skipTrivia(end)) {
      final sign = _text[pos];
      if (_isTerminator(pos, end)) {
        if (isInUnit && (_isWord(_unitEnd, last) || _isWord(_unitEnd, beforeLast) && _isName(last))) {
          _report(pos, "missing ';' at '" + sign + "'");
        }
        return sign == '/' ? pos + 1 : end; // '.' is a command of its own
      }
      if (sign == ';' && endsAtSemicolon) {
        return pos + 1;
      }
      if (sign == '/' && _isMisplaced(pos, end)) {
        _report(pos, "'/' is not alone on its line");
      }
      if (_isWord(_with, pos) && _isOneOf(_codeAfterWith, _next(pos)) && !_isWord(_as, _next(_next(pos)))) {
        endsAtSemicolon = false;
      }
      beforeLast = last;
      last = pos;
      end = _tokenEnd(pos);
    }
    return _text.length;
  }

  /// A unit holds semicolons and ends at '/'. The text of ALL_SOURCE starts without CREATE.
  bool _isUnit(int start) {
    var kind = start;
    while (_isOneOf(_createOptions, kind)) {
      kind = _next(kind);
    }
    return _isOneOf(_storedUnits, kind) || _isOneOf(_blockStarts, start) || _text.startsWith('<<', start);
  }

  /// '/' or '.' without other code on its line.
  bool _isTerminator(int pos, int previousEnd) {
    return _isSign(_terminators, pos) && _endsLine(pos) && _startsLine(pos, previousEnd);
  }

  /// A '/' that divides nothing: it follows a ';', or a statement follows on its line.
  bool _isMisplaced(int slash, int previousEnd) {
    if (_endsLine(slash)) {
      return _text[previousEnd - 1] == ';';
    }
    return _startsLine(slash, previousEnd) && _isOneOf(_statementStarts, _skipBlanks(slash + 1));
  }

  /// Replaces substitution variables, removes hyphens that join lines. Returns the first character of the last token.
  String _adaptCode(int start, int end) {
    var last = ' ';
    for (var pos = _skipTrivia(start); pos < end; pos = _skipTrivia(_tokenEnd(pos))) {
      last = _text[pos];
      if (last == '&') {
        _replaceVariable(pos);
      } else if (_isContinuation(pos) && _isSign(',);', _skipTrivia(pos + 1))) {
        _output[pos] = ' '; // no minus can stand here, so it joins two lines
      }
    }
    return last;
  }

  /// &name, &&name. and &1 become names of the same length.
  void _replaceVariable(int pos) {
    final name = pos + 1;
    if (_skipTrivia(name) > name) {
      return;
    }
    _output[pos] = 'x';
    final dot = _wordEnd(name);
    if (dot > name && _text.startsWith('.', dot)) {
      // it ends the name: &schema..table, &prefix._log
      _output[dot] = _isName(dot + 1) ? '_' : ' ';
    }
  }

  // --- conditional compilation ---

  void _removeDirectives() {
    var pos = _processBranch(0, true);
    while (pos < _text.length) {
      pos = _processBranch(_removeUnexpected(pos), true);
    }
  }

  /// Removes the directives inside a branch. Returns the position of the directive that ends it.
  int _processBranch(int start, bool isActive) {
    var pos = _skipTrivia(start);
    while (pos < _text.length && !_isOneOf(_branchEnds, pos)) {
      pos = _skipTrivia(_removeDirective(pos, isActive));
    }
    return pos;
  }

  /// Returns the end of the directive, or of the token if it is none.
  int _removeDirective(int pos, bool isActive) {
    switch (_wordAt(pos)) {
      case _if:
        return _removeSelection(pos, isActive);
      case _error:
        return _removeError(pos, isActive);
      case _then:
        return _removeUnexpected(pos);
      default:
        return _tokenEnd(pos);
    }
  }

  /// $IF ... $END: at most one branch stays.
  int _removeSelection(int start, bool isActive) {
    var isSearching = isActive;
    var removed = start; // from here to the next kept branch everything goes
    var branch = start;
    var pos = start;
    while (pos < _text.length && !_isWord(_end, pos)) {
      final isElse = _isWord(_else, pos);
      final headEnd = isElse ? pos : _nextDirective(_wordEnd(pos)); // the $ELSE itself or the $THEN
      final isComplete = isElse || _isWord(_then, headEnd);
      if (!isComplete) {
        _reportMissing(pos, _then);
      }
      final isTaken = isSearching && isComplete && (isElse || _isTrue(_wordEnd(pos), headEnd));
      branch = isComplete ? _wordEnd(headEnd) : headEnd;
      pos = _processBranch(branch, isTaken);
      if (isTaken) {
        _blank(removed, branch);
        removed = pos;
        isSearching = false;
      }
      if (isElse && pos < _text.length && !_isWord(_end, pos)) {
        _reportUnexpected(pos);
      }
    }
    if (pos == _text.length) {
      _reportMissing(start, _end);
    }
    _blank(removed, _isWord(_end, pos) ? _wordEnd(pos) : branch); // without $END the last branch stays
    return _wordEnd(pos);
  }

  /// Evaluates a condition. Reports a name with only one '$': it is no flag.
  bool _isTrue(int start, int end) {
    for (var pos = _skipTrivia(start); pos < end; pos = _skipTrivia(_tokenEnd(pos))) {
      if (_isSign(r'$', pos) && !_text.startsWith(r'$$', pos)) {
        _reportUnexpected(pos);
      }
    }
    return _Condition(_text.substring(start, end), _flags).isTrue();
  }

  int _nextDirective(int start) {
    var pos = _skipTrivia(start);
    while (pos < _text.length && !_isOneOf(_directives, pos)) {
      pos = _skipTrivia(_tokenEnd(pos));
    }
    return pos;
  }

  int _removeError(int start, bool isActive) {
    final messageEnd = _nextDirective(_wordEnd(start));
    if (!_isWord(_end, messageEnd)) {
      _reportMissing(start, _end);
      return _blank(start, _nextLine(start));
    }
    if (isActive) {
      _report(start, _text.substring(start, messageEnd).trim());
    }
    return _blank(start, _wordEnd(messageEnd));
  }

  int _removeUnexpected(int pos) {
    _reportUnexpected(pos);
    return _blank(pos, _wordEnd(pos));
  }

  void _reportUnexpected(int pos) {
    _report(pos, "unexpected '" + _wordAt(pos) + "'");
  }

  void _reportMissing(int pos, String partner) {
    _report(pos, "'" + _wordAt(pos) + "' without '" + partner + "'");
  }

  // --- words, tokens and lines ---

  bool _isWord(String word, int pos) {
    return _wordAt(pos) == word;
  }

  bool _isOneOf(Set<String> words, int pos) {
    return words.contains(_wordAt(pos));
  }

  /// In lower case; empty if there is no word.
  String _wordAt(int pos) {
    return _text.substring(pos, _wordEnd(pos)).toLowerCase();
  }

  /// The position of the token after the word.
  int _next(int pos) {
    return _skipTrivia(_wordEnd(pos));
  }

  /// v$end is one word, 1$end are two.
  int _wordEnd(int start) {
    final isNumber = start < _text.length && _digit.hasMatch(_text[start]);
    final signs = isNumber ? '_#' : r'_#$';
    var end = start;
    while (end < _text.length && (_letterOrDigit.hasMatch(_text[end]) || signs.contains(_text[end]))) {
      end++;
    }
    return end;
  }

  bool _isName(int pos) {
    return _wordEnd(pos) > pos || _text.startsWith('"', pos);
  }

  bool _isSign(String signs, int pos) {
    return pos < _text.length && signs.contains(_text[pos]);
  }

  /// The end of a word, of a string, of a quoted name or of a single other character.
  int _tokenEnd(int start) {
    if (_isSign('\'"', start)) {
      return _quotedEnd(start);
    }
    final end = _wordEnd(start);
    if (_isOneOf(_quoteOperators, start) && _text.startsWith("'", end) && end + 2 < _text.length) {
      final opening = _text[end + 1];
      final bracket = _openingBrackets.indexOf(opening);
      final closing = bracket < 0 ? opening : _closingBrackets[bracket];
      final found = _text.indexOf(closing + "'", end + 2);
      return found < 0 ? end : found + 2;
    }
    return max(end, start + 1);
  }

  /// it''s are two strings side by side. A quote without a partner is a single character, a name does not leave its line.
  int _quotedEnd(int start) {
    final quote = _text[start];
    final close = _text.indexOf(quote, start + 1);
    final isClosed = close >= 0 && (quote == "'" || !_hasLineBreak(start, close));
    return isClosed ? close + 1 : start + 1;
  }

  /// Skips blanks, line breaks and comments.
  int _skipTrivia(int start) {
    var pos = start;
    while (pos < _text.length) {
      if (_isBlank(_text[pos])) {
        pos++;
      } else if (_text.startsWith('--', pos)) {
        pos = _nextLine(pos);
      } else if (_text.startsWith('/*', pos)) {
        final close = _text.indexOf('*/', pos + 2);
        pos = close < 0 ? _text.length : close + 2;
      } else {
        break;
      }
    }
    return pos;
  }

  /// Skips blanks up to the end of the line.
  int _skipBlanks(int start) {
    var pos = start;
    while (pos < _text.length && _text[pos] != '\n' && _isBlank(_text[pos])) {
      pos++;
    }
    return pos;
  }

  /// The byte order mark is a blank too.
  static bool _isBlank(String c) {
    return _blankCharacter.hasMatch(c);
  }

  /// No code stands before the position on its line; previousEnd is the end of the code before it.
  bool _startsLine(int pos, int previousEnd) {
    return previousEnd == 0 || _hasLineBreak(previousEnd - 1, pos); // a removed command ends after its line break
  }

  /// No code stands after the character on its line.
  bool _endsLine(int pos) {
    final following = _skipTrivia(pos + 1);
    return following == _text.length || _hasLineBreak(pos, following);
  }

  /// Not even a comment stands after the character on its line.
  bool _isLastOnLine(int pos) {
    final following = _skipBlanks(pos + 1);
    return following == _text.length || _text[following] == '\n';
  }

  bool _hasLineBreak(int start, int end) {
    return _text.substring(start, end).contains('\n');
  }

  int _nextLine(int pos) {
    final end = _text.indexOf('\n', pos);
    return end < 0 ? _text.length : end + 1;
  }

  /// Returns the end.
  int _blank(int start, int end) {
    for (var pos = start; pos < end; pos++) {
      if (_output[pos] != '\n' && _output[pos] != '\r') {
        _output[pos] = ' ';
      }
    }
    return end;
  }

  void _report(int pos, String message) {
    final lines = _text.substring(0, pos).split('\n');
    _problems.add(Problem(lines.length, lines.last.runes.length, message)); // ANTLR counts code points too
  }
}

/// A condition of $IF. Every method reads one level of it, from OR down to a single value. A value is a bool, an int, or
/// null for NULL and for everything that is not allowed in a condition.
class _Condition {
  /// A comment, or in the group a word, a number or a sign.
  static final RegExp _token = RegExp(r'--.*|/\*[\s\S]*?\*/|([\p{L}\p{Nd}_$#.]+|[<>!^~]=|<>|\S)', unicode: true);
  static final RegExp _word = RegExp(r'^[\p{L}\p{Nd}_$#.]+$', unicode: true);
  static final RegExp _number = RegExp(r'^-?[0-9]{1,10}$', unicode: true); // PLS_INTEGER ends at 2147483647
  static const String _endOfCondition = '';

  static const String _or = 'or';
  static const String _and = 'and';
  static const String _not = 'not';
  static const String _is = 'is';
  static const String _null = 'null';
  static const String _true = 'true';
  static const String _false = 'false';

  /// What an operator says about the order of its operands.
  static final Map<String, bool Function(int)> _comparisons = {
    '=': (order) => order == 0,
    '<>': (order) => order != 0,
    '!=': (order) => order != 0,
    '^=': (order) => order != 0,
    '~=': (order) => order != 0,
    '<': (order) => order < 0,
    '<=': (order) => order <= 0,
    '>': (order) => order > 0,
    '>=': (order) => order >= 0,
  };

  static const String _flagPrefix = r'$$';
  static const String _ownerPrefix = 'sys.';
  static const String _version = 'dbms_db_version.version';
  static const String _versionLimit = 'dbms_db_version.ver_le_';
  static const int _latestVersion = 23;

  final Map<String, Object?> _flags;
  final List<String> _tokens = [];
  int _current = 0;

  _Condition(String text, this._flags) {
    for (final match in _token.allMatches(text.toLowerCase())) {
      final token = match.group(1);
      if (token != null) {
        _tokens.add(token);
      }
    }
    _tokens.add(_endOfCondition);
  }

  bool isTrue() {
    final value = _disjunction();
    return _accept(_endOfCondition) && value == true;
  }

  Object? _disjunction() {
    var value = _conjunction();
    while (_accept(_or)) {
      value = _combine(value, _conjunction(), true);
    }
    return value;
  }

  Object? _conjunction() {
    var value = _negation();
    while (_accept(_and)) {
      value = _combine(value, _negation(), false);
    }
    return value;
  }

  /// One decisive value is enough, even if the other one is NULL: TRUE for OR, FALSE for AND.
  static bool? _combine(Object? left, Object? right, bool decisive) {
    if (left == decisive || right == decisive) {
      return decisive;
    }
    return left is bool && right is bool ? !decisive : null;
  }

  Object? _negation() {
    if (_accept(_not)) {
      final value = _negation();
      return value is bool ? !value : null;
    }
    return _comparison();
  }

  Object? _comparison() {
    final left = _operand();
    if (_accept(_is)) {
      final isNegated = _accept(_not);
      return _accept(_null) ? (left == null) != isNegated : null;
    }
    final operator = _tokens[_current];
    if (_comparisons.containsKey(operator)) {
      _current++;
      return _compare(left, operator, _operand());
    }
    return left;
  }

  static bool? _compare(Object? left, String operator, Object? right) {
    if (left is bool && right is bool) {
      // false comes before true
      return _comparisons[operator]!((left ? 1 : 0).compareTo(right ? 1 : 0));
    }
    if (left is int && right is int) {
      return _comparisons[operator]!(left.compareTo(right));
    }
    return null;
  }

  Object? _operand() {
    if (_accept('(')) {
      final value = _disjunction();
      return _accept(')') ? value : null;
    }
    final sign = _accept('-') ? '-' : '';
    final word = _tokens[_current];
    if (!_word.hasMatch(word)) {
      return null; // the token stays, so the condition is not true
    }
    _current++;
    return _valueOf(sign + word);
  }

  /// The value of a flag, of a constant of a package or of a literal.
  Object? _valueOf(String word) {
    final name = _withoutPrefix(_withoutPrefix(word, _flagPrefix), _ownerPrefix);
    final version = _flags.containsKey(_version) ? _flags[_version] : _latestVersion;
    if (name == _version) {
      return version;
    }
    if (name.startsWith(_versionLimit)) {
      // VER_LE_12_1 is true up to version 12
      final limit = _withoutPrefix(name, _versionLimit).split('_')[0];
      return _compare(version, '<=', literal(limit));
    }
    return _flags.containsKey(name) ? _flags[name] : literal(name);
  }

  static String _withoutPrefix(String word, String prefix) {
    return word.startsWith(prefix) ? word.substring(prefix.length) : word;
  }

  static Object? literal(String word) {
    if (word == _true || word == _false) {
      return word == _true;
    }
    return _number.hasMatch(word) ? int.parse(word) : null;
  }

  bool _accept(String token) {
    if (_tokens[_current] != token) {
      return false;
    }
    _current++;
    return true;
  }
}
