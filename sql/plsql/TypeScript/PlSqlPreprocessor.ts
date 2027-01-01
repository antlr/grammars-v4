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

/** An error that the parser cannot see. */
export class Problem {
  readonly line: number;
  readonly column: number;
  readonly message: string;

  constructor(line: number, column: number, message: string) {
    this.line = line;
    this.column = column;
    this.message = message;
  }
}

/** '|' stands after the shortest abbreviation. Editing commands and one-letter ones are left out: too close to PL/SQL. */
const COMMANDS = withAbbreviations(
  'acc|ept archive attribute bre|ak bti|tle cl|ear col|umn comp|ute conn|ect copy def|ine desc|ribe disc|onnect exit get help'
  + ' ho|st list passw|ord pau|se pri|nt pro|mpt quit recover rem|ark repf|ooter reph|eader run sav|e set sho|w shutdown spo|ol'
  + ' sta|rt startup store timi|ng tti|tle undef|ine var|iable whenever xquery');
const COMMAND_SIGNS = '@!?';
const EXECUTE = new Set(['exec', 'execute']);
const COMMAND_LIKE_STATEMENTS = new Set(['exit when', 'set transaction', 'set constraint', 'set constraints', 'execute immediate']);
const NOT_CALLS = new Set(['if', 'while', 'case', 'null']);
const CALL = /^[^\s(;:='/-]+\s*(-\s*)?([(;]|--|\/\*|$)/;

const CREATE_OPTIONS = new Set(['create', 'or', 'replace', 'editionable', 'noneditionable']);
const STORED_UNITS = new Set(['function', 'procedure', 'package', 'trigger', 'type', 'library']);
const BLOCK_STARTS = new Set(['declare', 'begin']);
const STATEMENT_STARTS = new Set(['select', 'insert', 'update', 'delete', 'merge', 'create', 'alter', 'drop', 'declare', 'begin']);
const UNIT_END = 'end';
const TERMINATORS = '/.'; // of a unit, alone on a line
const WITH = 'with';
const CODE_AFTER_WITH = new Set(['function', 'procedure']);
const AS = 'as';

const IF = '$if';
const THEN = '$then';
const ELSIF = '$elsif';
const ELSE = '$else';
const END = '$end';
const ERROR = '$error';
const DIRECTIVES = new Set([IF, THEN, ELSIF, ELSE, END, ERROR]);
const BRANCH_ENDS = new Set([ELSIF, ELSE, END]);

const QUOTE_OPERATORS = new Set(['q', 'nq']); // q'[it's]'
const OPENING_BRACKETS = '[({<';
const CLOSING_BRACKETS = '])}>';

const WHITE_SPACE = /\s+/g;
const NONE = -1;

/** A letter or a digit, a digit, a blank (the byte order mark is one too). */
const LETTER_OR_DIGIT = /[\p{L}\p{Nd}]/u;
const DIGIT = /\p{Nd}/u;
const BLANK = /\s/;

function withAbbreviations(commands: string): Set<string> {
  const spellings = new Set<string>();
  for (const command of commands.split(' ')) {
    const name = command.replace('|', '');
    const shortest = command.includes('|') ? command.indexOf('|') : name.length;
    for (let length = shortest; length <= name.length; length++) {
      spellings.add(name.substring(0, length));
    }
  }
  return spellings;
}

export default class PlSqlPreprocessor {
  private readonly flags = new Map<string, Value>();
  private problems: Problem[] = [];
  private text = '';
  private output: string[] = [];

  /** The start of an EXECUTE line whose call has no ';' yet. */
  private openCall = NONE;

  /** Values for conditions in the format of PLSQL_CCFLAGS, package constants too: "debug:true, level:2, dbms_db_version.version:19". */
  setCcflags(ccflags: string): void {
    this.flags.clear();
    for (const flag of ccflags.toLowerCase().replace(WHITE_SPACE, '').split(',')) {
      const colon = flag.indexOf(':');
      if (colon >= 0) {
        this.flags.set(flag.substring(0, colon), Condition.literal(flag.substring(colon + 1)));
      }
    }
  }

  getProblems(): Problem[] {
    return this.problems;
  }

  process(input: string): string {
    this.problems = [];
    this.openCall = NONE;
    this.text = input;
    this.output = input.split('');
    this.removeCommands();
    if (input.includes('$')) {
      this.text = this.output.join('');
      this.removeDirectives();
    }
    return this.output.join('');
  }

  // --- SQL*Plus ---

  private removeCommands(): void {
    let end = 0;
    for (let start = this.skipTrivia(0); start < this.text.length; start = this.skipTrivia(end)) {
      const isFirst = this.startsLine(start, end);
      if (isFirst && this.isCommand(start, end)) {
        end = this.joinLines(start);
        this.removePart(start, end);
      } else if (isFirst && this.isCommandWord(EXECUTE, start)) {
        end = this.joinLines(start);
        this.removeExecute(start, end);
      } else {
        this.dropOpenCall(end);
        end = this.codeEnd(start, end);
        this.adaptCode(start, end);
      }
    }
  }

  private isCommand(pos: number, previousEnd: number): boolean {
    return this.isSign(COMMAND_SIGNS, pos) || this.text.startsWith('$ ', pos)
      || this.isTerminator(pos, previousEnd) // it ends nothing here, so it means "run it again"
      || this.isCommandWord(COMMANDS, pos);
  }

  /** Not in EXIT WHEN, run := 1, save(1), list.x and get%type: they begin like a command but are code. */
  private isCommandWord(words: Set<string>, pos: number): boolean {
    const end = this.wordEnd(pos);
    return this.isOneOf(words, pos) && !COMMAND_LIKE_STATEMENTS.has(this.wordAt(pos) + ' ' + this.wordAt(this.next(pos)))
      && !this.text.startsWith(':=', this.skipTrivia(end)) && !this.isSign('(.%', end);
  }

  /** Removes the hyphens that join the lines of a command and returns its end. */
  private joinLines(start: number): number {
    if (this.isSign(TERMINATORS, start)) {
      return start + 1;
    }
    let end = this.nextLine(start);
    for (let pos = start; pos < end; pos++) {
      if (this.isContinuation(pos)) {
        this.output[pos] = ' ';
        end = this.nextLine(end);
      }
    }
    return end;
  }

  /** '-' at the end of a line joins the next line to a command. So does a row of dashes, but nobody means it. */
  private isContinuation(pos: number): boolean {
    return this.text[pos] === '-' && this.isLastOnLine(pos) && (pos === 0 || this.text[pos - 1] !== '-');
  }

  /** The parser wants a ';' after a call. The next removed part has a place for it. */
  private removePart(start: number, end: number): void {
    this.blank(start, end);
    if (this.openCall !== NONE) {
      this.output[start] = ';';
      this.openCall = NONE;
    }
  }

  /** Code follows at once: no place for the ';'. The call goes, or the parser would not understand the code. */
  private dropOpenCall(end: number): void {
    if (this.openCall !== NONE) {
      this.blank(this.openCall + 1, end); // the first character may be the ';' of the call before it
      this.openCall = NONE;
    }
  }

  /** A block or a call stays without its EXECUTE. The parser knows no other statements outside of a unit. */
  private removeExecute(start: number, end: number): void {
    const call = this.skipBlanks(this.wordEnd(start));
    const isCall = !this.isOneOf(NOT_CALLS, call) && CALL.test(this.text.substring(call, end));
    const stays = isCall || this.isOneOf(BLOCK_STARTS, call);
    this.removePart(start, stays ? call : end);
    if (stays && this.adaptCode(call, end) !== ';') {
      this.openCall = start;
    }
  }

  /** The end of a statement or a unit. Strings, quoted names and comments hide the terminators. Reports a misplaced '/'. */
  private codeEnd(start: number, previousEnd: number): number {
    const isInUnit = this.isUnit(start);
    let endsAtSemicolon = !isInUnit;
    let beforeLast = start;
    let last = start;
    let end = previousEnd;
    for (let pos = start; pos < this.text.length; pos = this.skipTrivia(end)) {
      const sign = this.text[pos];
      if (this.isTerminator(pos, end)) {
        if (isInUnit && (this.isWord(UNIT_END, last) || this.isWord(UNIT_END, beforeLast) && this.isName(last))) {
          this.report(pos, "missing ';' at '" + sign + "'");
        }
        return sign === '/' ? pos + 1 : end; // '.' is a command of its own
      }
      if (sign === ';' && endsAtSemicolon) {
        return pos + 1;
      }
      if (sign === '/' && this.isMisplaced(pos, end)) {
        this.report(pos, "'/' is not alone on its line");
      }
      if (this.isWord(WITH, pos) && this.isOneOf(CODE_AFTER_WITH, this.next(pos)) && !this.isWord(AS, this.next(this.next(pos)))) {
        endsAtSemicolon = false;
      }
      beforeLast = last;
      last = pos;
      end = this.tokenEnd(pos);
    }
    return this.text.length;
  }

  /** A unit holds semicolons and ends at '/'. The text of ALL_SOURCE starts without CREATE. */
  private isUnit(start: number): boolean {
    let kind = start;
    while (this.isOneOf(CREATE_OPTIONS, kind)) {
      kind = this.next(kind);
    }
    return this.isOneOf(STORED_UNITS, kind) || this.isOneOf(BLOCK_STARTS, start) || this.text.startsWith('<<', start);
  }

  /** '/' or '.' without other code on its line. */
  private isTerminator(pos: number, previousEnd: number): boolean {
    return this.isSign(TERMINATORS, pos) && this.endsLine(pos) && this.startsLine(pos, previousEnd);
  }

  /** A '/' that divides nothing: it follows a ';', or a statement follows on its line. */
  private isMisplaced(slash: number, previousEnd: number): boolean {
    if (this.endsLine(slash)) {
      return this.text[previousEnd - 1] === ';';
    }
    return this.startsLine(slash, previousEnd) && this.isOneOf(STATEMENT_STARTS, this.skipBlanks(slash + 1));
  }

  /** Replaces substitution variables, removes hyphens that join lines. Returns the first character of the last token. */
  private adaptCode(start: number, end: number): string {
    let last = ' ';
    for (let pos = this.skipTrivia(start); pos < end; pos = this.skipTrivia(this.tokenEnd(pos))) {
      last = this.text[pos];
      if (last === '&') {
        this.replaceVariable(pos);
      } else if (this.isContinuation(pos) && this.isSign(',);', this.skipTrivia(pos + 1))) {
        this.output[pos] = ' '; // no minus can stand here, so it joins two lines
      }
    }
    return last;
  }

  /** &name, &&name. and &1 become names of the same length. */
  private replaceVariable(pos: number): void {
    const name = pos + 1;
    if (this.skipTrivia(name) > name) {
      return;
    }
    this.output[pos] = 'x';
    const dot = this.wordEnd(name);
    if (dot > name && this.text.startsWith('.', dot)) { // it ends the name: &schema..table, &prefix._log
      this.output[dot] = this.isName(dot + 1) ? '_' : ' ';
    }
  }

  // --- conditional compilation ---

  private removeDirectives(): void {
    let pos = this.processBranch(0, true);
    while (pos < this.text.length) {
      pos = this.processBranch(this.removeUnexpected(pos), true);
    }
  }

  /** Removes the directives inside a branch. Returns the position of the directive that ends it. */
  private processBranch(start: number, isActive: boolean): number {
    let pos = this.skipTrivia(start);
    while (pos < this.text.length && !this.isOneOf(BRANCH_ENDS, pos)) {
      pos = this.skipTrivia(this.removeDirective(pos, isActive));
    }
    return pos;
  }

  /** Returns the end of the directive, or of the token if it is none. */
  private removeDirective(pos: number, isActive: boolean): number {
    switch (this.wordAt(pos)) {
      case IF:
        return this.removeSelection(pos, isActive);
      case ERROR:
        return this.removeError(pos, isActive);
      case THEN:
        return this.removeUnexpected(pos);
      default:
        return this.tokenEnd(pos);
    }
  }

  /** $IF ... $END: at most one branch stays. */
  private removeSelection(start: number, isActive: boolean): number {
    let isSearching = isActive;
    let removed = start; // from here to the next kept branch everything goes
    let branch = start;
    let pos = start;
    while (pos < this.text.length && !this.isWord(END, pos)) {
      const isElse = this.isWord(ELSE, pos);
      const headEnd = isElse ? pos : this.nextDirective(this.wordEnd(pos)); // the $ELSE itself or the $THEN
      const isComplete = isElse || this.isWord(THEN, headEnd);
      if (!isComplete) {
        this.reportMissing(pos, THEN);
      }
      const isTaken = isSearching && isComplete && (isElse || this.isTrue(this.wordEnd(pos), headEnd));
      branch = isComplete ? this.wordEnd(headEnd) : headEnd;
      pos = this.processBranch(branch, isTaken);
      if (isTaken) {
        this.blank(removed, branch);
        removed = pos;
        isSearching = false;
      }
      if (isElse && pos < this.text.length && !this.isWord(END, pos)) {
        this.reportUnexpected(pos);
      }
    }
    if (pos === this.text.length) {
      this.reportMissing(start, END);
    }
    this.blank(removed, this.isWord(END, pos) ? this.wordEnd(pos) : branch); // without $END the last branch stays
    return this.wordEnd(pos);
  }

  /** Evaluates a condition. Reports a name with only one '$': it is no flag. */
  private isTrue(start: number, end: number): boolean {
    for (let pos = this.skipTrivia(start); pos < end; pos = this.skipTrivia(this.tokenEnd(pos))) {
      if (this.isSign('$', pos) && !this.text.startsWith('$$', pos)) {
        this.reportUnexpected(pos);
      }
    }
    return new Condition(this.text.substring(start, end), this.flags).isTrue();
  }

  private nextDirective(start: number): number {
    let pos = this.skipTrivia(start);
    while (pos < this.text.length && !this.isOneOf(DIRECTIVES, pos)) {
      pos = this.skipTrivia(this.tokenEnd(pos));
    }
    return pos;
  }

  private removeError(start: number, isActive: boolean): number {
    const messageEnd = this.nextDirective(this.wordEnd(start));
    if (!this.isWord(END, messageEnd)) {
      this.reportMissing(start, END);
      return this.blank(start, this.nextLine(start));
    }
    if (isActive) {
      this.report(start, this.text.substring(start, messageEnd).trim());
    }
    return this.blank(start, this.wordEnd(messageEnd));
  }

  private removeUnexpected(pos: number): number {
    this.reportUnexpected(pos);
    return this.blank(pos, this.wordEnd(pos));
  }

  private reportUnexpected(pos: number): void {
    this.report(pos, "unexpected '" + this.wordAt(pos) + "'");
  }

  private reportMissing(pos: number, partner: string): void {
    this.report(pos, "'" + this.wordAt(pos) + "' without '" + partner + "'");
  }

  // --- words, tokens and lines ---

  private isWord(word: string, pos: number): boolean {
    return this.wordAt(pos) === word;
  }

  private isOneOf(words: Set<string>, pos: number): boolean {
    return words.has(this.wordAt(pos));
  }

  /** In lower case; empty if there is no word. */
  private wordAt(pos: number): string {
    return this.text.substring(pos, this.wordEnd(pos)).toLowerCase();
  }

  /** The position of the token after the word. */
  private next(pos: number): number {
    return this.skipTrivia(this.wordEnd(pos));
  }

  /** v$end is one word, 1$end are two. */
  private wordEnd(start: number): number {
    const isNumber = start < this.text.length && DIGIT.test(this.text[start]);
    const signs = isNumber ? '_#' : '_#$';
    let end = start;
    while (end < this.text.length && (LETTER_OR_DIGIT.test(this.text[end]) || signs.includes(this.text[end]))) {
      end++;
    }
    return end;
  }

  private isName(pos: number): boolean {
    return this.wordEnd(pos) > pos || this.text.startsWith('"', pos);
  }

  private isSign(signs: string, pos: number): boolean {
    return pos < this.text.length && signs.includes(this.text[pos]);
  }

  /** The end of a word, of a string, of a quoted name or of a single other character. */
  private tokenEnd(start: number): number {
    if (this.isSign('\'"', start)) {
      return this.quotedEnd(start);
    }
    const end = this.wordEnd(start);
    if (this.isOneOf(QUOTE_OPERATORS, start) && this.text.startsWith("'", end) && end + 2 < this.text.length) {
      const opening = this.text[end + 1];
      const bracket = OPENING_BRACKETS.indexOf(opening);
      const closing = bracket < 0 ? opening : CLOSING_BRACKETS[bracket];
      const found = this.text.indexOf(closing + "'", end + 2);
      return found < 0 ? end : found + 2;
    }
    return Math.max(end, start + 1);
  }

  /** it''s are two strings side by side. A quote without a partner is a single character, a name does not leave its line. */
  private quotedEnd(start: number): number {
    const quote = this.text[start];
    const close = this.text.indexOf(quote, start + 1);
    const isClosed = close >= 0 && (quote === "'" || !this.hasLineBreak(start, close));
    return isClosed ? close + 1 : start + 1;
  }

  /** Skips blanks, line breaks and comments. */
  private skipTrivia(start: number): number {
    let pos = start;
    while (pos < this.text.length) {
      if (this.isBlank(this.text[pos])) {
        pos++;
      } else if (this.text.startsWith('--', pos)) {
        pos = this.nextLine(pos);
      } else if (this.text.startsWith('/*', pos)) {
        const close = this.text.indexOf('*/', pos + 2);
        pos = close < 0 ? this.text.length : close + 2;
      } else {
        break;
      }
    }
    return pos;
  }

  /** Skips blanks up to the end of the line. */
  private skipBlanks(start: number): number {
    let pos = start;
    while (pos < this.text.length && this.text[pos] !== '\n' && this.isBlank(this.text[pos])) {
      pos++;
    }
    return pos;
  }

  /** The byte order mark is a blank too. */
  private isBlank(c: string): boolean {
    return BLANK.test(c);
  }

  /** No code stands before the position on its line; previousEnd is the end of the code before it. */
  private startsLine(pos: number, previousEnd: number): boolean {
    return previousEnd === 0 || this.hasLineBreak(previousEnd - 1, pos); // a removed command ends after its line break
  }

  /** No code stands after the character on its line. */
  private endsLine(pos: number): boolean {
    const following = this.skipTrivia(pos + 1);
    return following === this.text.length || this.hasLineBreak(pos, following);
  }

  /** Not even a comment stands after the character on its line. */
  private isLastOnLine(pos: number): boolean {
    const following = this.skipBlanks(pos + 1);
    return following === this.text.length || this.text[following] === '\n';
  }

  private hasLineBreak(start: number, end: number): boolean {
    return this.text.substring(start, end).includes('\n');
  }

  private nextLine(pos: number): number {
    const end = this.text.indexOf('\n', pos);
    return end < 0 ? this.text.length : end + 1;
  }

  /** Returns the end. */
  private blank(start: number, end: number): number {
    for (let pos = start; pos < end; pos++) {
      if (this.output[pos] !== '\n' && this.output[pos] !== '\r') {
        this.output[pos] = ' ';
      }
    }
    return end;
  }

  private report(pos: number, message: string): void {
    const lines = this.text.substring(0, pos).split('\n');
    const last = lines[lines.length - 1]!;
    this.problems.push(new Problem(lines.length, [...last].length, message)); // ANTLR counts code points too
  }
}

/** A comment, or in the group a word, a number or a sign. */
const TOKEN = /--.*|\/\*[\s\S]*?\*\/|([\p{L}\p{Nd}_$#.]+|[<>!^~]=|<>|\S)/gu;
const WORD = /^[\p{L}\p{Nd}_$#.]+$/u;
const NUMBER = /^-?[0-9]{1,10}$/; // PLS_INTEGER ends at 2147483647
const END_OF_CONDITION = '';

const OR = 'or';
const AND = 'and';
const NOT = 'not';
const IS = 'is';
const NULL = 'null';
const TRUE = 'true';
const FALSE = 'false';

/** A value of a condition. */
type Value = boolean | number | null;
type Comparison = (left: boolean | number, right: boolean | number) => boolean;

/** What an operator says about its two operands. */
const COMPARISONS = new Map<string, Comparison>([
  ['=', (left, right) => left === right],
  ['<>', (left, right) => left !== right],
  ['!=', (left, right) => left !== right],
  ['^=', (left, right) => left !== right],
  ['~=', (left, right) => left !== right],
  ['<', (left, right) => left < right],
  ['<=', (left, right) => left <= right],
  ['>', (left, right) => left > right],
  ['>=', (left, right) => left >= right],
]);

const FLAG_PREFIX = '$$';
const OWNER_PREFIX = 'sys.';
const VERSION = 'dbms_db_version.version';
const VERSION_LIMIT = 'dbms_db_version.ver_le_';
const LATEST_VERSION = 23;

/**
 * A condition of $IF. Every method reads one level of it, from OR down to a single value. A value is a boolean, a number, or
 * null for NULL and for everything that is not allowed in a condition.
 */
class Condition {
  private readonly flags: Map<string, Value>;
  private readonly tokens: string[] = [];
  private current = 0;

  constructor(text: string, flags: Map<string, Value>) {
    this.flags = flags;
    for (const match of text.toLowerCase().matchAll(TOKEN)) {
      if (match[1] !== undefined) {
        this.tokens.push(match[1]);
      }
    }
    this.tokens.push(END_OF_CONDITION);
  }

  isTrue(): boolean {
    const value = this.disjunction();
    return this.accept(END_OF_CONDITION) && value === true;
  }

  private disjunction(): Value {
    let value = this.conjunction();
    while (this.accept(OR)) {
      value = Condition.combine(value, this.conjunction(), true);
    }
    return value;
  }

  private conjunction(): Value {
    let value = this.negation();
    while (this.accept(AND)) {
      value = Condition.combine(value, this.negation(), false);
    }
    return value;
  }

  /** One decisive value is enough, even if the other one is NULL: TRUE for OR, FALSE for AND. */
  private static combine(left: Value, right: Value, decisive: boolean): Value {
    if (left === decisive || right === decisive) {
      return decisive;
    }
    return typeof left === 'boolean' && typeof right === 'boolean' ? !decisive : null;
  }

  private negation(): Value {
    if (this.accept(NOT)) {
      const value = this.negation();
      return typeof value === 'boolean' ? !value : null;
    }
    return this.comparison();
  }

  private comparison(): Value {
    const left = this.operand();
    if (this.accept(IS)) {
      const isNegated = this.accept(NOT);
      return this.accept(NULL) ? (left === null) !== isNegated : null;
    }
    const operator = this.tokens[this.current];
    if (COMPARISONS.has(operator)) {
      this.current++;
      return Condition.compare(left, operator, this.operand());
    }
    return left;
  }

  private static compare(left: Value, operator: string, right: Value): Value {
    if (left !== null && right !== null && typeof left === typeof right) {
      return COMPARISONS.get(operator)!(left, right);
    }
    return null;
  }

  private operand(): Value {
    if (this.accept('(')) {
      const value = this.disjunction();
      return this.accept(')') ? value : null;
    }
    const sign = this.accept('-') ? '-' : '';
    const word = this.tokens[this.current];
    if (!WORD.test(word)) {
      return null; // the token stays, so the condition is not true
    }
    this.current++;
    return this.valueOf(sign + word);
  }

  /** The value of a flag, of a constant of a package or of a literal. */
  private valueOf(word: string): Value {
    const name = Condition.withoutPrefix(Condition.withoutPrefix(word, FLAG_PREFIX), OWNER_PREFIX);
    const version = this.flags.has(VERSION) ? this.flags.get(VERSION) as Value : LATEST_VERSION;
    if (name === VERSION) {
      return version;
    }
    if (name.startsWith(VERSION_LIMIT)) { // VER_LE_12_1 is true up to version 12
      const limit = Condition.withoutPrefix(name, VERSION_LIMIT).split('_')[0]!;
      return Condition.compare(version, '<=', Condition.literal(limit));
    }
    return this.flags.has(name) ? this.flags.get(name) as Value : Condition.literal(name);
  }

  private static withoutPrefix(word: string, prefix: string): string {
    return word.startsWith(prefix) ? word.substring(prefix.length) : word;
  }

  static literal(word: string): Value {
    if (word === TRUE || word === FALSE) {
      return word === TRUE;
    }
    return NUMBER.test(word) ? Number(word) : null;
  }

  private accept(token: string): boolean {
    if (this.tokens[this.current] !== token) {
      return false;
    }
    this.current++;
    return true;
  }
}
