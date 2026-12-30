package parser

import (
    "cmp"
    "regexp"
    "slices"
    "strconv"
    "strings"
    "unicode"
    "unicode/utf8"
)

// PlSqlPreprocessor removes what Oracle handles before the PL/SQL compiler sees the text:
// SQL*Plus commands (SET, PROMPT, SPOOL, EXEC, &name, ...) and conditional
// compilation ($IF, $ERROR). PlSqlLexerBase runs it before the first token.
//
// The removed text becomes spaces and line breaks stay, so positions do not
// change. Of "exec p.x" the call stays, "&name" becomes the name "xname". A
// condition is evaluated like in Oracle: a flag without a value is NULL,
// DBMS_DB_VERSION is the latest version unless it is set.
//
// The same class exists for every target. Keep them alike.
type PlSqlPreprocessor struct {
    flags    map[string]any
    problems []PlSqlProblem
    text     []rune
    output   []rune

    // The start of an EXECUTE line whose call has no ';' yet.
    openCall int
}

// PlSqlProblem is an error that the parser cannot see.
type PlSqlProblem struct {
    Line    int
    Column  int
    Message string
}

// '|' stands after the shortest abbreviation. Editing commands and one-letter ones are left out: too close to PL/SQL.
var plsqlCommands = plsqlWithAbbreviations("acc|ept archive attribute bre|ak bti|tle cl|ear col|umn comp|ute conn|ect copy def|ine desc|ribe disc|onnect exit get help" +
    " ho|st list passw|ord pau|se pri|nt pro|mpt quit recover rem|ark repf|ooter reph|eader run sav|e set sho|w shutdown spo|ol" +
    " sta|rt startup store timi|ng tti|tle undef|ine var|iable whenever xquery")

const plsqlCommandSigns = "@!?"

var plsqlExecute = plsqlWordSet("exec", "execute")
var plsqlCommandLikeStatements = plsqlWordSet("exit when", "set transaction", "set constraint", "set constraints", "execute immediate")
var plsqlNotCalls = plsqlWordSet("if", "while", "case", "null")
var plsqlCall = regexp.MustCompile(`^[^\s(;:='/-]+\s*(-\s*)?([(;]|--|/\*|$)`)

var plsqlCreateOptions = plsqlWordSet("create", "or", "replace", "editionable", "noneditionable")
var plsqlStoredUnits = plsqlWordSet("function", "procedure", "package", "trigger", "type", "library")
var plsqlBlockStarts = plsqlWordSet("declare", "begin")
var plsqlStatementStarts = plsqlWordSet("select", "insert", "update", "delete", "merge", "create", "alter", "drop", "declare", "begin")

const plsqlUnitEnd = "end"
const plsqlTerminators = "/." // of a unit, alone on a line
const plsqlWith = "with"

var plsqlCodeAfterWith = plsqlWordSet("function", "procedure")

const plsqlAs = "as"

const (
    plsqlIf    = "$if"
    plsqlThen  = "$then"
    plsqlElsif = "$elsif"
    plsqlElse  = "$else"
    plsqlEnd   = "$end"
    plsqlError = "$error"
)

var plsqlDirectives = plsqlWordSet(plsqlIf, plsqlThen, plsqlElsif, plsqlElse, plsqlEnd, plsqlError)
var plsqlBranchEnds = plsqlWordSet(plsqlElsif, plsqlElse, plsqlEnd)

var plsqlQuoteOperators = plsqlWordSet("q", "nq") // q'[it's]'

const plsqlOpeningBrackets = "[({<"
const plsqlClosingBrackets = "])}>"

var plsqlWhiteSpace = regexp.MustCompile(`\s+`)

const plsqlNone = -1

// SetCcflags takes values for conditions in the format of PLSQL_CCFLAGS, package constants too: "debug:true, level:2, dbms_db_version.version:19".
func (p *PlSqlPreprocessor) SetCcflags(ccflags string) {
    p.flags = make(map[string]any)
    for _, flag := range strings.Split(plsqlWhiteSpace.ReplaceAllString(strings.ToLower(ccflags), ""), ",") {
        name, value, found := strings.Cut(flag, ":")
        if found {
            p.flags[name] = plsqlLiteral(value)
        }
    }
}

func (p *PlSqlPreprocessor) GetProblems() []PlSqlProblem {
    return p.problems
}

func (p *PlSqlPreprocessor) Process(input string) string {
    p.problems = nil
    p.openCall = plsqlNone
    p.text = []rune(input)
    p.output = []rune(input)
    p.removeCommands()
    if strings.ContainsRune(input, '$') {
        p.text = slices.Clone(p.output)
        p.removeDirectives()
    }
    return string(p.output)
}

// --- SQL*Plus ---

func plsqlWordSet(words ...string) map[string]bool {
    set := make(map[string]bool)
    for _, word := range words {
        set[word] = true
    }
    return set
}

func plsqlWithAbbreviations(commands string) map[string]bool {
    spellings := make(map[string]bool)
    for _, command := range strings.Split(commands, " ") {
        name := strings.Replace(command, "|", "", 1)
        shortest := strings.IndexByte(command, '|')
        if shortest < 0 {
            shortest = len(name)
        }
        for length := shortest; length <= len(name); length++ {
            spellings[name[:length]] = true
        }
    }
    return spellings
}

func (p *PlSqlPreprocessor) removeCommands() {
    end := 0
    for start := p.skipTrivia(0); start < len(p.text); start = p.skipTrivia(end) {
        isFirst := p.startsLine(start, end)
        if isFirst && p.isCommand(start, end) {
            end = p.joinLines(start)
            p.removePart(start, end)
        } else if isFirst && p.isCommandWord(plsqlExecute, start) {
            end = p.joinLines(start)
            p.removeExecute(start, end)
        } else {
            p.dropOpenCall(end)
            end = p.codeEnd(start, end)
            p.adaptCode(start, end)
        }
    }
}

func (p *PlSqlPreprocessor) isCommand(pos int, previousEnd int) bool {
    return p.isSign(plsqlCommandSigns, pos) || p.startsWith("$ ", pos) ||
        p.isTerminator(pos, previousEnd) || // it ends nothing here, so it means "run it again"
        p.isCommandWord(plsqlCommands, pos)
}

// Not in EXIT WHEN, run := 1, save(1), list.x and get%type: they begin like a command but are code.
func (p *PlSqlPreprocessor) isCommandWord(words map[string]bool, pos int) bool {
    end := p.wordEnd(pos)
    return p.isOneOf(words, pos) && !plsqlCommandLikeStatements[p.wordAt(pos)+" "+p.wordAt(p.next(pos))] &&
        !p.startsWith(":=", p.skipTrivia(end)) && !p.isSign("(.%", end)
}

// Removes the hyphens that join the lines of a command and returns its end.
func (p *PlSqlPreprocessor) joinLines(start int) int {
    if p.isSign(plsqlTerminators, start) {
        return start + 1
    }
    end := p.nextLine(start)
    for pos := start; pos < end; pos++ {
        if p.isContinuation(pos) {
            p.output[pos] = ' '
            end = p.nextLine(end)
        }
    }
    return end
}

// '-' at the end of a line joins the next line to a command. So does a row of dashes, but nobody means it.
func (p *PlSqlPreprocessor) isContinuation(pos int) bool {
    return p.text[pos] == '-' && p.isLastOnLine(pos) && (pos == 0 || p.text[pos-1] != '-')
}

// The parser wants a ';' after a call. The next removed part has a place for it.
func (p *PlSqlPreprocessor) removePart(start int, end int) {
    p.blank(start, end)
    if p.openCall != plsqlNone {
        p.output[start] = ';'
        p.openCall = plsqlNone
    }
}

// Code follows at once: no place for the ';'. The call goes, or the parser would not understand the code.
func (p *PlSqlPreprocessor) dropOpenCall(end int) {
    if p.openCall != plsqlNone {
        p.blank(p.openCall+1, end) // the first character may be the ';' of the call before it
        p.openCall = plsqlNone
    }
}

// A block or a call stays without its EXECUTE. The parser knows no other statements outside of a unit.
func (p *PlSqlPreprocessor) removeExecute(start int, end int) {
    call := p.skipBlanks(p.wordEnd(start))
    isCall := !p.isOneOf(plsqlNotCalls, call) && plsqlCall.MatchString(string(p.text[call:end]))
    stays := isCall || p.isOneOf(plsqlBlockStarts, call)
    if stays {
        p.removePart(start, call)
    } else {
        p.removePart(start, end)
    }
    if stays && p.adaptCode(call, end) != ';' {
        p.openCall = start
    }
}

// The end of a statement or a unit. Strings, quoted names and comments hide the terminators. Reports a misplaced '/'.
func (p *PlSqlPreprocessor) codeEnd(start int, previousEnd int) int {
    isInUnit := p.isUnit(start)
    endsAtSemicolon := !isInUnit
    beforeLast := start
    last := start
    end := previousEnd
    for pos := start; pos < len(p.text); pos = p.skipTrivia(end) {
        sign := p.text[pos]
        if p.isTerminator(pos, end) {
            if isInUnit && (p.isWord(plsqlUnitEnd, last) || p.isWord(plsqlUnitEnd, beforeLast) && p.isName(last)) {
                p.report(pos, "missing ';' at '"+string(sign)+"'")
            }
            if sign == '/' {
                return pos + 1
            }
            return end // '.' is a command of its own
        }
        if sign == ';' && endsAtSemicolon {
            return pos + 1
        }
        if sign == '/' && p.isMisplaced(pos, end) {
            p.report(pos, "'/' is not alone on its line")
        }
        if p.isWord(plsqlWith, pos) && p.isOneOf(plsqlCodeAfterWith, p.next(pos)) && !p.isWord(plsqlAs, p.next(p.next(pos))) {
            endsAtSemicolon = false
        }
        beforeLast = last
        last = pos
        end = p.tokenEnd(pos)
    }
    return len(p.text)
}

// A unit holds semicolons and ends at '/'. The text of ALL_SOURCE starts without CREATE.
func (p *PlSqlPreprocessor) isUnit(start int) bool {
    kind := start
    for p.isOneOf(plsqlCreateOptions, kind) {
        kind = p.next(kind)
    }
    return p.isOneOf(plsqlStoredUnits, kind) || p.isOneOf(plsqlBlockStarts, start) || p.startsWith("<<", start)
}

// '/' or '.' without other code on its line.
func (p *PlSqlPreprocessor) isTerminator(pos int, previousEnd int) bool {
    return p.isSign(plsqlTerminators, pos) && p.endsLine(pos) && p.startsLine(pos, previousEnd)
}

// A '/' that divides nothing: it follows a ';', or a statement follows on its line.
func (p *PlSqlPreprocessor) isMisplaced(slash int, previousEnd int) bool {
    if p.endsLine(slash) {
        return p.text[previousEnd-1] == ';'
    }
    return p.startsLine(slash, previousEnd) && p.isOneOf(plsqlStatementStarts, p.skipBlanks(slash+1))
}

// Replaces substitution variables, removes hyphens that join lines. Returns the first character of the last token.
func (p *PlSqlPreprocessor) adaptCode(start int, end int) rune {
    last := ' '
    for pos := p.skipTrivia(start); pos < end; pos = p.skipTrivia(p.tokenEnd(pos)) {
        last = p.text[pos]
        if last == '&' {
            p.replaceVariable(pos)
        } else if p.isContinuation(pos) && p.isSign(",);", p.skipTrivia(pos+1)) {
            p.output[pos] = ' ' // no minus can stand here, so it joins two lines
        }
    }
    return last
}

// &name, &&name. and &1 become names of the same length.
func (p *PlSqlPreprocessor) replaceVariable(pos int) {
    name := pos + 1
    if p.skipTrivia(name) > name {
        return
    }
    p.output[pos] = 'x'
    dot := p.wordEnd(name)
    if dot > name && p.startsWith(".", dot) { // it ends the name: &schema..table, &prefix._log
        if p.isName(dot + 1) {
            p.output[dot] = '_'
        } else {
            p.output[dot] = ' '
        }
    }
}

// --- conditional compilation ---

func (p *PlSqlPreprocessor) removeDirectives() {
    pos := p.processBranch(0, true)
    for pos < len(p.text) {
        pos = p.processBranch(p.removeUnexpected(pos), true)
    }
}

// Removes the directives inside a branch. Returns the position of the directive that ends it.
func (p *PlSqlPreprocessor) processBranch(start int, isActive bool) int {
    pos := p.skipTrivia(start)
    for pos < len(p.text) && !p.isOneOf(plsqlBranchEnds, pos) {
        pos = p.skipTrivia(p.removeDirective(pos, isActive))
    }
    return pos
}

// Returns the end of the directive, or of the token if it is none.
func (p *PlSqlPreprocessor) removeDirective(pos int, isActive bool) int {
    switch p.wordAt(pos) {
    case plsqlIf:
        return p.removeSelection(pos, isActive)
    case plsqlError:
        return p.removeError(pos, isActive)
    case plsqlThen:
        return p.removeUnexpected(pos)
    default:
        return p.tokenEnd(pos)
    }
}

// $IF ... $END: at most one branch stays.
func (p *PlSqlPreprocessor) removeSelection(start int, isActive bool) int {
    isSearching := isActive
    removed := start // from here to the next kept branch everything goes
    branch := start
    pos := start
    for pos < len(p.text) && !p.isWord(plsqlEnd, pos) {
        isElse := p.isWord(plsqlElse, pos)
        headEnd := pos // the $ELSE itself or the $THEN
        if !isElse {
            headEnd = p.nextDirective(p.wordEnd(pos))
        }
        isComplete := isElse || p.isWord(plsqlThen, headEnd)
        if !isComplete {
            p.reportMissing(pos, plsqlThen)
        }
        isTaken := isSearching && isComplete && (isElse || p.isTrue(p.wordEnd(pos), headEnd))
        branch = headEnd
        if isComplete {
            branch = p.wordEnd(headEnd)
        }
        pos = p.processBranch(branch, isTaken)
        if isTaken {
            p.blank(removed, branch)
            removed = pos
            isSearching = false
        }
        if isElse && pos < len(p.text) && !p.isWord(plsqlEnd, pos) {
            p.reportUnexpected(pos)
        }
    }
    if pos == len(p.text) {
        p.reportMissing(start, plsqlEnd)
    }
    if p.isWord(plsqlEnd, pos) {
        p.blank(removed, p.wordEnd(pos))
    } else {
        p.blank(removed, branch) // without $END the last branch stays
    }
    return p.wordEnd(pos)
}

// Evaluates a condition. Reports a name with only one '$': it is no flag.
func (p *PlSqlPreprocessor) isTrue(start int, end int) bool {
    for pos := p.skipTrivia(start); pos < end; pos = p.skipTrivia(p.tokenEnd(pos)) {
        if p.isSign("$", pos) && !p.startsWith("$$", pos) {
            p.reportUnexpected(pos)
        }
    }
    return newPlsqlCondition(string(p.text[start:end]), p.flags).isTrue()
}

func (p *PlSqlPreprocessor) nextDirective(start int) int {
    pos := p.skipTrivia(start)
    for pos < len(p.text) && !p.isOneOf(plsqlDirectives, pos) {
        pos = p.skipTrivia(p.tokenEnd(pos))
    }
    return pos
}

func (p *PlSqlPreprocessor) removeError(start int, isActive bool) int {
    messageEnd := p.nextDirective(p.wordEnd(start))
    if !p.isWord(plsqlEnd, messageEnd) {
        p.reportMissing(start, plsqlEnd)
        return p.blank(start, p.nextLine(start))
    }
    if isActive {
        p.report(start, strings.TrimSpace(string(p.text[start:messageEnd])))
    }
    return p.blank(start, p.wordEnd(messageEnd))
}

func (p *PlSqlPreprocessor) removeUnexpected(pos int) int {
    p.reportUnexpected(pos)
    return p.blank(pos, p.wordEnd(pos))
}

func (p *PlSqlPreprocessor) reportUnexpected(pos int) {
    p.report(pos, "unexpected '"+p.wordAt(pos)+"'")
}

func (p *PlSqlPreprocessor) reportMissing(pos int, partner string) {
    p.report(pos, "'"+p.wordAt(pos)+"' without '"+partner+"'")
}

// --- words, tokens and lines ---

func (p *PlSqlPreprocessor) isWord(word string, pos int) bool {
    return p.wordAt(pos) == word
}

func (p *PlSqlPreprocessor) isOneOf(words map[string]bool, pos int) bool {
    return words[p.wordAt(pos)]
}

// In lower case; empty if there is no word.
func (p *PlSqlPreprocessor) wordAt(pos int) string {
    return strings.ToLower(string(p.text[pos:p.wordEnd(pos)]))
}

// The position of the token after the word.
func (p *PlSqlPreprocessor) next(pos int) int {
    return p.skipTrivia(p.wordEnd(pos))
}

// v$end is one word, 1$end are two.
func (p *PlSqlPreprocessor) wordEnd(start int) int {
    isNumber := start < len(p.text) && unicode.IsDigit(p.text[start])
    signs := "_#$"
    if isNumber {
        signs = "_#"
    }
    end := start
    for end < len(p.text) && (unicode.IsLetter(p.text[end]) || unicode.IsDigit(p.text[end]) || strings.ContainsRune(signs, p.text[end])) {
        end++
    }
    return end
}

func (p *PlSqlPreprocessor) isName(pos int) bool {
    return p.wordEnd(pos) > pos || p.startsWith("\"", pos)
}

func (p *PlSqlPreprocessor) isSign(signs string, pos int) bool {
    return pos < len(p.text) && strings.ContainsRune(signs, p.text[pos])
}

func (p *PlSqlPreprocessor) startsWith(prefix string, pos int) bool {
    for _, c := range prefix {
        if pos >= len(p.text) || p.text[pos] != c {
            return false
        }
        pos++
    }
    return true
}

// The position of the symbol at or after "from", -1 if there is none.
func (p *PlSqlPreprocessor) indexOf(symbol string, from int) int {
    for pos := from; pos < len(p.text); pos++ {
        if p.startsWith(symbol, pos) {
            return pos
        }
    }
    return -1
}

// The end of a word, of a string, of a quoted name or of a single other character.
func (p *PlSqlPreprocessor) tokenEnd(start int) int {
    if p.isSign("'\"", start) {
        return p.quotedEnd(start)
    }
    end := p.wordEnd(start)
    if p.isOneOf(plsqlQuoteOperators, start) && p.startsWith("'", end) && end+2 < len(p.text) {
        opening := p.text[end+1]
        closing := opening
        bracket := strings.IndexRune(plsqlOpeningBrackets, opening)
        if bracket >= 0 {
            closing = rune(plsqlClosingBrackets[bracket])
        }
        found := p.indexOf(string(closing)+"'", end+2)
        if found < 0 {
            return end
        }
        return found + 2
    }
    return max(end, start+1)
}

// it''s are two strings side by side. A quote without a partner is a single character, a name does not leave its line.
func (p *PlSqlPreprocessor) quotedEnd(start int) int {
    quote := p.text[start]
    length := slices.Index(p.text[start+1:], quote)
    isClosed := length >= 0 && (quote == '\'' || !p.hasLineBreak(start, start+1+length))
    if isClosed {
        return start + 1 + length + 1
    }
    return start + 1
}

// Skips blanks, line breaks and comments.
func (p *PlSqlPreprocessor) skipTrivia(start int) int {
    pos := start
    for pos < len(p.text) {
        if p.isBlank(p.text[pos]) {
            pos++
        } else if p.startsWith("--", pos) {
            pos = p.nextLine(pos)
        } else if p.startsWith("/*", pos) {
            closing := p.indexOf("*/", pos+2)
            if closing < 0 {
                pos = len(p.text)
            } else {
                pos = closing + 2
            }
        } else {
            break
        }
    }
    return pos
}

// Skips blanks up to the end of the line.
func (p *PlSqlPreprocessor) skipBlanks(start int) int {
    pos := start
    for pos < len(p.text) && p.text[pos] != '\n' && p.isBlank(p.text[pos]) {
        pos++
    }
    return pos
}

// The byte order mark is a blank too.
func (p *PlSqlPreprocessor) isBlank(c rune) bool {
    return unicode.IsSpace(c) || c == '\uFEFF'
}

// No code stands before the position on its line; previousEnd is the end of the code before it.
func (p *PlSqlPreprocessor) startsLine(pos int, previousEnd int) bool {
    return previousEnd == 0 || p.hasLineBreak(previousEnd-1, pos) // a removed command ends after its line break
}

// No code stands after the character on its line.
func (p *PlSqlPreprocessor) endsLine(pos int) bool {
    following := p.skipTrivia(pos + 1)
    return following == len(p.text) || p.hasLineBreak(pos, following)
}

// Not even a comment stands after the character on its line.
func (p *PlSqlPreprocessor) isLastOnLine(pos int) bool {
    following := p.skipBlanks(pos + 1)
    return following == len(p.text) || p.text[following] == '\n'
}

func (p *PlSqlPreprocessor) hasLineBreak(start int, end int) bool {
    return slices.Contains(p.text[start:end], '\n')
}

func (p *PlSqlPreprocessor) nextLine(pos int) int {
    end := slices.Index(p.text[pos:], '\n')
    if end < 0 {
        return len(p.text)
    }
    return pos + end + 1
}

// Returns the end.
func (p *PlSqlPreprocessor) blank(start int, end int) int {
    for pos := start; pos < end; pos++ {
        if p.output[pos] != '\n' && p.output[pos] != '\r' {
            p.output[pos] = ' '
        }
    }
    return end
}

func (p *PlSqlPreprocessor) report(pos int, message string) {
    lines := strings.Split(string(p.text[:pos]), "\n")
    column := utf8.RuneCountInString(lines[len(lines)-1]) // ANTLR counts code points too
    p.problems = append(p.problems, PlSqlProblem{len(lines), column, message})
}

// A condition of $IF. Every method reads one level of it, from OR down to a single value. A value is a bool, an int64, or
// nil for NULL and for everything that is not allowed in a condition.
type plsqlCondition struct {
    flags   map[string]any
    tokens  []string
    current int
}

// A comment, or in the group a word, a number or a sign.
var plsqlToken = regexp.MustCompile(`--.*|/\*[\s\S]*?\*/|([\p{L}\p{Nd}_$#.]+|[<>!^~]=|<>|[^\s\p{Z}])`)
var plsqlWord = regexp.MustCompile(`^[\p{L}\p{Nd}_$#.]+$`)
var plsqlNumber = regexp.MustCompile(`^-?[0-9]{1,10}$`) // PLS_INTEGER ends at 2147483647

const plsqlEndOfCondition = ""

const (
    plsqlOr    = "or"
    plsqlAnd   = "and"
    plsqlNot   = "not"
    plsqlIs    = "is"
    plsqlNull  = "null"
    plsqlTrue  = "true"
    plsqlFalse = "false"
)

// What an operator says about the order of its operands.
var plsqlComparisons = map[string]func(order int) bool{
    "=":  func(order int) bool { return order == 0 },
    "<>": func(order int) bool { return order != 0 },
    "!=": func(order int) bool { return order != 0 },
    "^=": func(order int) bool { return order != 0 },
    "~=": func(order int) bool { return order != 0 },
    "<":  func(order int) bool { return order < 0 },
    "<=": func(order int) bool { return order <= 0 },
    ">":  func(order int) bool { return order > 0 },
    ">=": func(order int) bool { return order >= 0 },
}

const plsqlFlagPrefix = "$$"
const plsqlOwnerPrefix = "sys."
const plsqlVersion = "dbms_db_version.version"
const plsqlVersionLimit = "dbms_db_version.ver_le_"
const plsqlLatestVersion int64 = 23

func newPlsqlCondition(text string, flags map[string]any) *plsqlCondition {
    c := &plsqlCondition{flags: flags}
    for _, match := range plsqlToken.FindAllStringSubmatch(strings.ToLower(text), -1) {
        if match[1] != "" {
            c.tokens = append(c.tokens, match[1])
        }
    }
    c.tokens = append(c.tokens, plsqlEndOfCondition)
    return c
}

func (c *plsqlCondition) isTrue() bool {
    value := c.disjunction()
    return c.accept(plsqlEndOfCondition) && value == true
}

func (c *plsqlCondition) disjunction() any {
    value := c.conjunction()
    for c.accept(plsqlOr) {
        value = c.combine(value, c.conjunction(), true)
    }
    return value
}

func (c *plsqlCondition) conjunction() any {
    value := c.negation()
    for c.accept(plsqlAnd) {
        value = c.combine(value, c.negation(), false)
    }
    return value
}

// One decisive value is enough, even if the other one is NULL: TRUE for OR, FALSE for AND.
func (c *plsqlCondition) combine(left any, right any, decisive bool) any {
    if left == decisive || right == decisive {
        return decisive
    }
    _, isLeftKnown := left.(bool)
    _, isRightKnown := right.(bool)
    if isLeftKnown && isRightKnown {
        return !decisive
    }
    return nil
}

func (c *plsqlCondition) negation() any {
    if c.accept(plsqlNot) {
        if value, ok := c.negation().(bool); ok {
            return !value
        }
        return nil
    }
    return c.comparison()
}

func (c *plsqlCondition) comparison() any {
    left := c.operand()
    if c.accept(plsqlIs) {
        isNegated := c.accept(plsqlNot)
        if c.accept(plsqlNull) {
            return (left == nil) != isNegated
        }
        return nil
    }
    operator := c.tokens[c.current]
    if _, ok := plsqlComparisons[operator]; ok {
        c.current++
        return c.compare(left, operator, c.operand())
    }
    return left
}

func (c *plsqlCondition) compare(left any, operator string, right any) any {
    switch leftValue := left.(type) {
    case bool:
        if rightValue, ok := right.(bool); ok {
            return plsqlComparisons[operator](cmp.Compare(plsqlBoolOrder(leftValue), plsqlBoolOrder(rightValue)))
        }
    case int64:
        if rightValue, ok := right.(int64); ok {
            return plsqlComparisons[operator](cmp.Compare(leftValue, rightValue))
        }
    }
    return nil
}

// FALSE comes before TRUE.
func plsqlBoolOrder(value bool) int {
    if value {
        return 1
    }
    return 0
}

func (c *plsqlCondition) operand() any {
    if c.accept("(") {
        value := c.disjunction()
        if c.accept(")") {
            return value
        }
        return nil
    }
    sign := ""
    if c.accept("-") {
        sign = "-"
    }
    word := c.tokens[c.current]
    if !plsqlWord.MatchString(word) {
        return nil // the token stays, so the condition is not true
    }
    c.current++
    return c.valueOf(sign + word)
}

// The value of a flag, of a constant of a package or of a literal.
func (c *plsqlCondition) valueOf(word string) any {
    name := strings.TrimPrefix(strings.TrimPrefix(word, plsqlFlagPrefix), plsqlOwnerPrefix)
    version, known := c.flags[plsqlVersion]
    if !known {
        version = plsqlLatestVersion
    }
    if name == plsqlVersion {
        return version
    }
    if strings.HasPrefix(name, plsqlVersionLimit) { // VER_LE_12_1 is true up to version 12
        limit, _, _ := strings.Cut(strings.TrimPrefix(name, plsqlVersionLimit), "_")
        return c.compare(version, "<=", plsqlLiteral(limit))
    }
    if value, ok := c.flags[name]; ok {
        return value
    }
    return plsqlLiteral(name)
}

func plsqlLiteral(word string) any {
    if word == plsqlTrue || word == plsqlFalse {
        return word == plsqlTrue
    }
    if plsqlNumber.MatchString(word) {
        number, _ := strconv.ParseInt(word, 10, 64) // 10 digits cannot fail
        return number
    }
    return nil
}

func (c *plsqlCondition) accept(token string) bool {
    if c.tokens[c.current] != token {
        return false
    }
    c.current++
    return true
}
