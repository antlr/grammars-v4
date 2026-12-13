// CSharpLexerBase (see CSharp/CSharpLexerBase.cs, the reference) for antlr4rust.
//
// antlr4rust has no superClass and its lexer cannot be overridden, so the work of the C# NextToken
// override is done by CSharpTokenSource, a TokenSource that wraps the generated lexer: the parser reads
// tokens from it instead of from the lexer. transformGrammar.py removes the two lexer actions
// (OnRawStringStart, OnInterpolatedStringStart); the wrapper does their work when the lexer returns the
// token they belong to. (Inside a lexer action, antlr4rust's lexer has lent out its simulator, so an
// action cannot consume characters.)
//
// Strings that rules alone cannot express
//
// Interpolated strings ($"...", $@"...", @$"...", $"""...""", $$"""...""") and raw
// string literals ("""...""") are scanned here, the way Roslyn's lexer does:
//
// - The lexer rule INTERPOLATED_STRING_START matches the opening ('$' characters,
//   '@', quotes); the wrapper then pushes a frame. While a frame is on top, next_token produces
//   INTERPOLATED_TEXT tokens for the text between holes, INTERPOLATION_OPEN for the
//   brace(s) that open a hole, and INTERPOLATED_STRING_END for the closing quote(s).
// - Inside a hole the ordinary rules apply. The frame counts (), [] and {} so that
//   a ':' or '}' only ends the hole at depth 0 (a ':' followed by ':' is '::').
//   A ':' at depth 0 starts the format, which is INTERPOLATION_FORMAT up to the
//   '}'. The '}' (or, in a raw string, as many '}' as there are '$') is
//   INTERPOLATION_CLOSE.
// - A raw string has as many '$' as braces needed to open a hole: with $$, "{" is
//   text and "{{" opens a hole; in a run of more braces the extra ones are text.
// - RAW_STRING ("""...""") is matched up to the opening quotes by the lexer rule;
//   the wrapper consumes the rest, so the token covers the whole literal.
//
// Errors (an unterminated string, a lone '}' in a non-raw string, a bad escape,
// a newline in a regular string) are reported to the error handler given to new().
#![allow(dead_code)]

use std::collections::{HashSet, VecDeque};

use antlr4rust::char_stream::CharStream;
use antlr4rust::int_stream::{IntStream, EOF};
use antlr4rust::lexer_atn_simulator::ILexerATNSimulator;
use antlr4rust::token::{Token, TOKEN_EOF};
use antlr4rust::token_factory::{CommonTokenFactory, TokenFactory};
use antlr4rust::TokenSource;

use crate::r#gen::csharplexer::*;

type CharFrom<'a> = <CommonTokenFactory as TokenFactory<'a>>::From;
type Tok<'input> = <CommonTokenFactory as TokenFactory<'input>>::Tok;

// The channels of the lexer grammar (antlr4rust generates no constants for them).
const HIDDEN: i32 = 1;
const COMMENTS_CHANNEL: i32 = 2;
const DIRECTIVE: i32 = 3;
const DEFAULT_CHANNEL: i32 = 0;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Part {
    Text,
    Hole,
    Format,
}

struct Frame {
    dollars: usize,   // number of '$'
    verbatim: bool,   // $@"..." or @$"..."
    quotes: usize,    // number of quotes of a raw string; 0 if not raw
    multi_line: bool, // raw string whose opening quotes end the line
    part: Part,
    depth: usize, // nesting of (), [] and {} inside the current hole
}

impl Frame {
    fn raw(&self) -> bool {
        self.quotes > 0
    }
}

/// Error handler: line, column, message.
pub type ErrorHandler<'input> = Box<dyn FnMut(isize, isize, &str) + 'input>;

pub struct CSharpTokenSource<'input, Input: CharStream<CharFrom<'input>>> {
    lexer: CSharpLexer<'input, Input>,
    frames: Vec<Frame>,
    pending: VecDeque<Tok<'input>>,
    symbols: HashSet<String>,
    condition: Vec<bool>, // is current section active?
    taken: Vec<bool>,     // was any branch taken at this level?
    on_error: ErrorHandler<'input>,
}

// CommonTokenStream and the parser need the token source to be TidAble, as the generated lexer is.
antlr4rust::tid! { impl<'input, Input> TidAble<'input> for CSharpTokenSource<'input, Input> where Input: CharStream<CharFrom<'input>> }

fn is_new_line(c: i32) -> bool {
    c == '\r' as i32 || c == '\n' as i32 || c == 0x85 || c == 0x2028 || c == 0x2029
}

fn is_hex(c: i32) -> bool {
    (c >= '0' as i32 && c <= '9' as i32) || (c >= 'a' as i32 && c <= 'f' as i32) || (c >= 'A' as i32 && c <= 'F' as i32)
}

impl<'input, Input: CharStream<CharFrom<'input>>> CSharpTokenSource<'input, Input> {
    pub fn new(lexer: CSharpLexer<'input, Input>, on_error: ErrorHandler<'input>) -> Self {
        let mut symbols = HashSet::new();
        // Pre-populate from --DSYM or --DSYM;SYM2 command-line arguments (mirrors csc /define:)
        for arg in std::env::args() {
            if let Some(rest) = arg.strip_prefix("--D") {
                for sym in rest.split(';') {
                    if !sym.is_empty() {
                        symbols.insert(sym.to_owned());
                    }
                }
            }
        }
        CSharpTokenSource {
            lexer,
            frames: Vec::new(),
            pending: VecDeque::new(),
            symbols,
            condition: Vec::new(),
            taken: Vec::new(),
            on_error,
        }
    }

    // ---------------------------------------------------------------------------------------------
    // Access to the characters, through the lexer so that its line and column stay right
    // ---------------------------------------------------------------------------------------------

    fn la(&mut self, k: isize) -> i32 {
        self.lexer.input.as_mut().unwrap().la(k)
    }

    fn index(&mut self) -> isize {
        self.lexer.input.as_mut().unwrap().index()
    }

    fn line(&self) -> isize {
        self.lexer.interpreter.as_ref().unwrap().get_line()
    }

    fn column(&self) -> isize {
        self.lexer.interpreter.as_ref().unwrap().get_char_position_in_line()
    }

    fn consume_chars(&mut self, n: usize) {
        let base = &mut *self.lexer;
        for _ in 0..n {
            base.interpreter.as_ref().unwrap().consume(base.input.as_mut().unwrap());
        }
    }

    fn run(&mut self, c: char) -> usize {
        let mut n = 0;
        while self.la(n as isize + 1) == c as i32 {
            n += 1;
        }
        n
    }

    fn error(&mut self, message: &str) {
        let (line, column) = (self.line(), self.column());
        (self.on_error)(line, column, message);
    }

    // Tokens are made through the lexer's token factory, from the characters start..index-1.
    fn make_token(&mut self, ttype: i32, start: isize, line: isize, column: isize, channel: i32) -> Tok<'input> {
        let stop = self.index() - 1;
        let base = &mut *self.lexer;
        let factory = base.get_token_factory();
        factory.create(base.input.as_mut(), ttype, None, channel, start, stop, line, column)
    }

    fn rest_of_line_is_blank(&mut self) -> bool {
        let mut i = 1;
        loop {
            let c = self.la(i);
            if c == EOF || is_new_line(c) {
                return true;
            }
            if c != ' ' as i32 && c != '\t' as i32 && c != 0x0B && c != 0x0C {
                return false;
            }
            i += 1;
        }
    }

    // ---------------------------------------------------------------------------------------------
    // The work of the two lexer actions, after the lexer returns their token
    // ---------------------------------------------------------------------------------------------

    fn on_interpolated_string_start(&mut self, text: &str) {
        let mut frame = Frame {
            dollars: 0,
            verbatim: false,
            quotes: 0,
            multi_line: false,
            part: Part::Text,
            depth: 0,
        };
        for c in text.chars() {
            match c {
                '$' => frame.dollars += 1,
                '@' => frame.verbatim = true,
                '"' => frame.quotes += 1,
                _ => {}
            }
        }
        if frame.quotes < 3 {
            frame.quotes = 0;
        }
        if frame.raw() {
            frame.multi_line = self.rest_of_line_is_blank();
        }
        self.frames.push(frame);
    }

    // Consumes the rest of a raw string literal whose opening quotes the lexer matched.
    fn on_raw_string_start(&mut self, quotes: usize) {
        let multi_line = self.rest_of_line_is_blank();
        loop {
            let c = self.la(1);
            if c == EOF {
                self.error("Unterminated raw string literal.");
                return;
            }
            if !multi_line && is_new_line(c) {
                self.error("Newline in a single-line raw string literal.");
                return;
            }
            if c == '"' as i32 {
                let n = self.run('"');
                if n >= quotes {
                    if n > quotes {
                        self.error("The raw string literal has more closing quotes than opening quotes.");
                    }
                    self.consume_chars(n);
                    if (self.la(1) == 'u' as i32 || self.la(1) == 'U' as i32) && self.la(2) == '8' as i32 {
                        self.consume_chars(2);
                    }
                    return;
                }
                self.consume_chars(n);
                continue;
            }
            self.consume_chars(1);
        }
    }

    // ---------------------------------------------------------------------------------------------
    // Interpolated strings
    // ---------------------------------------------------------------------------------------------

    // Called while a frame is on top. Returns None when the ordinary rules should produce the next
    // token (inside a hole).
    fn next_in_string(&mut self) -> Option<Tok<'input>> {
        let (part, depth, raw, dollars) = {
            let f = self.frames.last().unwrap();
            (f.part, f.depth, f.raw(), f.dollars)
        };
        match part {
            Part::Text => return Some(self.scan_text()),
            Part::Format => return Some(self.scan_format()),
            Part::Hole => {}
        }
        if depth > 0 {
            return None;
        }
        let c = self.la(1);
        if c == '}' as i32 {
            let (start, line, column) = (self.index(), self.line(), self.column());
            let need = if raw { dollars } else { 1 };
            let n = self.run('}');
            if n < need {
                self.error("The interpolation is closed by too few '}'.");
            }
            self.consume_chars(n.min(need));
            self.frames.last_mut().unwrap().part = Part::Text;
            return Some(self.make_token(INTERPOLATION_CLOSE, start, line, column, DEFAULT_CHANNEL));
        }
        if c == ':' as i32 && self.la(2) != ':' as i32 {
            let (start, line, column) = (self.index(), self.line(), self.column());
            self.consume_chars(1);
            self.frames.last_mut().unwrap().part = Part::Format;
            return Some(self.make_token(COLON, start, line, column, DEFAULT_CHANNEL));
        }
        None
    }

    fn scan_text(&mut self) -> Tok<'input> {
        let (start, line, column) = (self.index(), self.line(), self.column());
        let (raw, quotes, dollars, verbatim, multi_line) = {
            let f = self.frames.last().unwrap();
            (f.raw(), f.quotes, f.dollars, f.verbatim, f.multi_line)
        };
        loop {
            let c = self.la(1);
            let empty = self.index() == start;
            if c == EOF {
                if !empty {
                    return self.make_token(INTERPOLATED_TEXT, start, line, column, DEFAULT_CHANNEL);
                }
                self.error("Unterminated interpolated string.");
                self.frames.pop();
                return self.make_token(INTERPOLATED_STRING_END, start, line, column, DEFAULT_CHANNEL);
            }
            if raw {
                if c == '"' as i32 {
                    let n = self.run('"');
                    if n < quotes {
                        self.consume_chars(n);
                        continue;
                    }
                    if !empty {
                        return self.make_token(INTERPOLATED_TEXT, start, line, column, DEFAULT_CHANNEL);
                    }
                    if n > quotes {
                        self.error("The raw string literal has more closing quotes than opening quotes.");
                    }
                    self.consume_chars(n);
                    self.frames.pop();
                    return self.make_token(INTERPOLATED_STRING_END, start, line, column, DEFAULT_CHANNEL);
                }
                if c == '{' as i32 {
                    let n = self.run('{');
                    if n < dollars {
                        self.consume_chars(n);
                        continue;
                    }
                    if n - dollars >= dollars {
                        self.error("Too many '{' for the number of '$' in the raw string literal.");
                    }
                    if n > dollars {
                        self.consume_chars(n - dollars);
                        continue;
                    }
                    if !empty {
                        return self.make_token(INTERPOLATED_TEXT, start, line, column, DEFAULT_CHANNEL);
                    }
                    self.consume_chars(n);
                    let f = self.frames.last_mut().unwrap();
                    f.part = Part::Hole;
                    f.depth = 0;
                    return self.make_token(INTERPOLATION_OPEN, start, line, column, DEFAULT_CHANNEL);
                }
                if c == '}' as i32 {
                    let n = self.run('}');
                    if n >= dollars {
                        self.error("Too many '}' for the number of '$' in the raw string literal.");
                    }
                    self.consume_chars(n);
                    continue;
                }
                if !multi_line && is_new_line(c) {
                    self.error("Newline in a single-line raw string literal.");
                    return self.end_after_error(start, line, column);
                }
                self.consume_chars(1);
                continue;
            }
            if c == '"' as i32 {
                if verbatim && self.la(2) == '"' as i32 {
                    self.consume_chars(2);
                    continue;
                }
                if !empty {
                    return self.make_token(INTERPOLATED_TEXT, start, line, column, DEFAULT_CHANNEL);
                }
                self.consume_chars(1);
                self.frames.pop();
                return self.make_token(INTERPOLATED_STRING_END, start, line, column, DEFAULT_CHANNEL);
            }
            if c == '{' as i32 {
                if self.la(2) == '{' as i32 {
                    self.consume_chars(2);
                    continue;
                }
                if !empty {
                    return self.make_token(INTERPOLATED_TEXT, start, line, column, DEFAULT_CHANNEL);
                }
                self.consume_chars(1);
                let f = self.frames.last_mut().unwrap();
                f.part = Part::Hole;
                f.depth = 0;
                return self.make_token(INTERPOLATION_OPEN, start, line, column, DEFAULT_CHANNEL);
            }
            if c == '}' as i32 {
                let doubled = self.la(2) == '}' as i32;
                if !doubled {
                    self.error("A '}' in an interpolated string must be doubled.");
                }
                self.consume_chars(if doubled { 2 } else { 1 });
                continue;
            }
            if !verbatim && c == '\\' as i32 {
                self.consume_escape();
                continue;
            }
            if !verbatim && is_new_line(c) {
                self.error("Newline in an interpolated string.");
                return self.end_after_error(start, line, column);
            }
            self.consume_chars(1);
        }
    }

    // After an error that ends the string, return what was read and drop the frame.
    fn end_after_error(&mut self, start: isize, line: isize, column: isize) -> Tok<'input> {
        self.frames.pop();
        let ttype = if self.index() == start { INTERPOLATED_STRING_END } else { INTERPOLATED_TEXT };
        self.make_token(ttype, start, line, column, DEFAULT_CHANNEL)
    }

    fn scan_format(&mut self) -> Tok<'input> {
        let (start, line, column) = (self.index(), self.line(), self.column());
        let (raw, verbatim) = {
            let f = self.frames.last().unwrap();
            (f.raw(), f.verbatim)
        };
        loop {
            let c = self.la(1);
            if c == EOF || c == '}' as i32 {
                break;
            }
            if !raw && !verbatim && is_new_line(c) {
                break;
            }
            if !raw && c == '{' as i32 {
                self.error("A '{' is not allowed in the format of an interpolation.");
            }
            if !raw && c == '"' as i32 && !(verbatim && self.la(2) == '"' as i32) {
                break;
            }
            self.consume_chars(if c == '"' as i32 && verbatim && !raw { 2 } else { 1 });
        }
        {
            let f = self.frames.last_mut().unwrap();
            f.part = Part::Hole;
            f.depth = 0;
        }
        if self.index() == start {
            return self.next_token_inner();
        }
        self.make_token(INTERPOLATION_FORMAT, start, line, column, DEFAULT_CHANNEL)
    }

    // An escape sequence in a regular (non-verbatim, non-raw) interpolated string.
    fn consume_escape(&mut self) {
        let c = self.la(2);
        if c >= 0 && c < 0x80 && "'\"\\0abefnrtv".contains(char::from(c as u8)) {
            self.consume_chars(2);
            return;
        }
        if c == 'x' as i32 {
            self.consume_chars(2);
            let mut n = 0;
            while n < 4 && is_hex(self.la(1)) {
                self.consume_chars(1);
                n += 1;
            }
            if n == 0 {
                self.error("Invalid escape sequence.");
            }
            return;
        }
        if c == 'u' as i32 || c == 'U' as i32 {
            let want = if c == 'u' as i32 { 4 } else { 8 };
            self.consume_chars(2);
            for _ in 0..want {
                if !is_hex(self.la(1)) {
                    self.error("Invalid escape sequence.");
                    return;
                }
                self.consume_chars(1);
            }
            return;
        }
        self.error("Invalid escape sequence.");
        self.consume_chars(if c == EOF { 1 } else { 2 });
    }

    // Inside a hole, keep the nesting of brackets so that ':' and '}' only end the hole at depth 0.
    fn track_depth(&mut self, ttype: i32) {
        let Some(frame) = self.frames.last_mut() else { return };
        if frame.part != Part::Hole {
            return;
        }
        match ttype {
            OPEN_PARENS | OPEN_BRACKET | OPEN_BRACE => frame.depth += 1,
            CLOSE_PARENS | CLOSE_BRACKET | CLOSE_BRACE => {
                if frame.depth > 0 {
                    frame.depth -= 1
                }
            }
            _ => {}
        }
    }

    // ---------------------------------------------------------------------------------------------
    // next_token: scans the text of strings, intercepts DIRECTIVE-channel tokens
    // ---------------------------------------------------------------------------------------------

    fn next_token_inner(&mut self) -> Tok<'input> {
        if let Some(t) = self.pending.pop_front() {
            return t;
        }
        if !self.frames.is_empty() {
            if let Some(t) = self.next_in_string() {
                return t;
            }
        }

        let mut tok = self.lexer.next_token();
        let ttype = tok.get_token_type();
        if ttype == RAW_STRING {
            let (start, line, column) = (tok.get_start(), tok.get_line(), tok.get_column());
            let quotes = (tok.get_stop() - start + 1) as usize;
            self.on_raw_string_start(quotes);
            tok = self.make_token(RAW_STRING, start, line, column, tok.get_channel());
        } else if ttype == INTERPOLATED_STRING_START {
            let text = tok.get_text().to_owned();
            self.on_interpolated_string_start(&text);
        }
        self.track_depth(ttype);

        if tok.get_channel() == DIRECTIVE {
            let skipped = match ttype {
                DEFINE => {
                    self.handle_define();
                    None
                }
                UNDEF => {
                    self.handle_undef();
                    None
                }
                IF => self.handle_if(),
                ELIF => self.handle_elif(),
                ELSE => self.handle_else(),
                ENDIF => {
                    self.handle_endif();
                    None
                }
                _ => None,
            };
            if let Some(s) = skipped {
                self.pending.push_back(s);
            }
        }
        tok
    }

    // ---------------------------------------------------------------------------------------------
    // Directive handlers
    // ---------------------------------------------------------------------------------------------

    fn is_active(&self) -> bool {
        self.condition.last().copied().unwrap_or(true)
    }

    fn handle_define(&mut self) {
        let line = self.collect_line();
        if let Some(sym) = symbol_from_line(&line) {
            if self.is_active() {
                self.symbols.insert(sym);
            }
        }
    }

    fn handle_undef(&mut self) {
        let line = self.collect_line();
        if let Some(sym) = symbol_from_line(&line) {
            if self.is_active() {
                self.symbols.remove(&sym);
            }
        }
    }

    fn handle_if(&mut self) -> Option<Tok<'input>> {
        let line = self.collect_line();
        let outer = self.is_active();
        let result = outer && self.evaluate(&line);
        self.condition.push(result);
        self.taken.push(result);
        if result { None } else { Some(self.skip_false_block()) }
    }

    fn handle_elif(&mut self) -> Option<Tok<'input>> {
        let line = self.collect_line();
        let already_taken = self.taken.pop().unwrap_or(false);
        self.condition.pop();
        let outer = self.is_active();
        let result = !already_taken && outer && self.evaluate(&line);
        self.condition.push(result);
        self.taken.push(already_taken || result);
        if result { None } else { Some(self.skip_false_block()) }
    }

    fn handle_else(&mut self) -> Option<Tok<'input>> {
        self.collect_line(); // consume trailing whitespace / newline; no expression
        let already_taken = self.taken.pop().unwrap_or(false);
        self.condition.pop();
        let outer = self.is_active();
        let result = !already_taken && outer;
        self.condition.push(result);
        self.taken.push(true); // #else is always the final branch at this level
        if result { None } else { Some(self.skip_false_block()) }
    }

    fn handle_endif(&mut self) {
        self.collect_line(); // consume trailing whitespace / newline
        self.condition.pop();
        self.taken.pop();
    }

    // Drains DIRECTIVE_MODE tokens up to and including DIRECTIVE_NEW_LINE, as (type, text).
    fn collect_line(&mut self) -> Vec<(i32, String)> {
        let mut tokens = Vec::new();
        loop {
            let t = self.lexer.next_token();
            let (ttype, channel) = (t.get_token_type(), t.get_channel());
            // Drop hidden-channel whitespace (DIRECTIVE_WHITESPACES) and comments
            if channel != HIDDEN && channel != COMMENTS_CHANNEL {
                tokens.push((ttype, t.get_text().to_owned()));
            }
            if ttype == DIRECTIVE_NEW_LINE || ttype == TOKEN_EOF {
                return tokens;
            }
        }
    }

    // Scans the characters of a false section and returns them as one SKIPPED_SECTION token on the hidden
    // channel. The characters are consumed through the lexer, so that the line and column of the tokens
    // after the section stay right.
    fn skip_false_block(&mut self) -> Tok<'input> {
        let mut depth = 1; // nesting depth; we start inside the false #if (depth 1)
        let mut at_line_start = true;
        let (start, start_line, start_column) = (self.index(), self.line(), self.column());
        loop {
            let c = self.la(1);
            if c == EOF {
                break;
            }
            // Newline — reset line-start flag
            if is_new_line(c) {
                let crlf = c == '\r' as i32 && self.la(2) == '\n' as i32;
                self.consume_chars(if crlf { 2 } else { 1 }); // \r\n is one newline
                at_line_start = true;
                continue;
            }
            // Leading whitespace on a fresh line — keep at_line_start true
            if at_line_start && (c == ' ' as i32 || c == '\t' as i32) {
                self.consume_chars(1);
                continue;
            }
            // Potential preprocessor directive
            if at_line_start && c == '#' as i32 {
                let kw = self.peek_keyword();
                if kw == "if" {
                    depth += 1;
                } else if kw == "endif" {
                    depth -= 1;
                    if depth == 0 {
                        break; // leave '#' in stream; handle_endif pops the stacks
                    }
                } else if (kw == "else" || kw == "elif") && depth == 1 {
                    break; // leave '#' in stream; handle_else/handle_elif will handle
                }
                // else: nested #else/#elif inside a deeper #if — consume normally
            }
            at_line_start = false;
            self.consume_chars(1);
        }
        self.make_token(SKIPPED_SECTION, start, start_line, start_column, HIDDEN)
    }

    // Peek at the directive keyword after '#' at LA(1) without consuming.
    fn peek_keyword(&mut self) -> String {
        let mut i = 2; // LA(1) is '#'
        while self.la(i) == ' ' as i32 || self.la(i) == '\t' as i32 {
            i += 1;
        }
        let mut s = String::new();
        loop {
            let c = self.la(i);
            if (c >= 'a' as i32 && c <= 'z' as i32) || (c >= 'A' as i32 && c <= 'Z' as i32) {
                s.push(char::from(c as u8));
                i += 1;
            } else {
                return s;
            }
        }
    }

    // ---------------------------------------------------------------------------------------------
    // Recursive-descent expression evaluator over the tokens of a directive line
    // ---------------------------------------------------------------------------------------------

    fn evaluate(&self, tokens: &[(i32, String)]) -> bool {
        let mut e = Evaluator { tokens, pos: 0, symbols: &self.symbols };
        e.parse_or()
    }
}

fn symbol_from_line(line: &[(i32, String)]) -> Option<String> {
    line.iter().find(|(t, _)| *t == CONDITIONAL_SYMBOL).map(|(_, s)| s.clone())
}

struct Evaluator<'a> {
    tokens: &'a [(i32, String)],
    pos: usize,
    symbols: &'a HashSet<String>,
}

impl<'a> Evaluator<'a> {
    fn peek_type(&self) -> i32 {
        if let Some((t, _)) = self.tokens.get(self.pos) {
            if *t != DIRECTIVE_NEW_LINE && *t != TOKEN_EOF {
                return *t;
            }
        }
        -1
    }

    fn consume(&mut self) -> &'a (i32, String) {
        let t = &self.tokens[self.pos];
        self.pos += 1;
        t
    }

    fn parse_or(&mut self) -> bool {
        let mut v = self.parse_and();
        while self.peek_type() == OP_OR {
            self.consume();
            v = self.parse_and() || v;
        }
        v
    }

    fn parse_and(&mut self) -> bool {
        let mut v = self.parse_eq();
        while self.peek_type() == OP_AND {
            self.consume();
            v = self.parse_eq() && v;
        }
        v
    }

    fn parse_eq(&mut self) -> bool {
        let v = self.parse_unary();
        if self.peek_type() == OP_EQ {
            self.consume();
            return v == self.parse_unary();
        }
        if self.peek_type() == OP_NE {
            self.consume();
            return v != self.parse_unary();
        }
        v
    }

    fn parse_unary(&mut self) -> bool {
        if self.peek_type() == BANG {
            self.consume();
            return !self.parse_unary();
        }
        self.parse_primary()
    }

    fn parse_primary(&mut self) -> bool {
        let t = self.peek_type();
        if t == TRUE {
            self.consume();
            return true;
        }
        if t == FALSE {
            self.consume();
            return false;
        }
        if t == CONDITIONAL_SYMBOL {
            let s = &self.consume().1;
            return self.symbols.contains(s);
        }
        if t == OPEN_PARENS {
            self.consume();
            let v = self.parse_or();
            if self.peek_type() == CLOSE_PARENS {
                self.consume();
            }
            return v;
        }
        false // malformed expression
    }
}

impl<'input, Input: CharStream<CharFrom<'input>>> TokenSource<'input> for CSharpTokenSource<'input, Input> {
    type TF = CommonTokenFactory;

    fn next_token(&mut self) -> Tok<'input> {
        self.next_token_inner()
    }

    fn get_line(&self) -> isize {
        self.lexer.get_line()
    }

    fn get_char_position_in_line(&self) -> isize {
        self.lexer.get_char_position_in_line()
    }

    fn get_input_stream(&mut self) -> Option<&mut dyn IntStream> {
        self.lexer.get_input_stream()
    }

    fn get_source_name(&self) -> String {
        self.lexer.get_source_name()
    }

    fn get_token_factory(&self) -> &'input CommonTokenFactory {
        self.lexer.get_token_factory()
    }

    fn get_dfa_string(&self) -> String {
        self.lexer.get_dfa_string()
    }
}
