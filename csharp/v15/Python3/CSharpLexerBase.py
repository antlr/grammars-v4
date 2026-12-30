# A port of CSharp/CSharpLexerBase.cs. Keep the two in step: change both, in the same way.
# The comments that explain the scanning are in the C# version.

import sys
from antlr4 import Lexer, Token
from antlr4.InputStream import InputStream

# The generated lexer imports this module, so it is imported here only when the first lexer is made.
_L = None


def _lexer_class():
    global _L
    if _L is None:
        if "." in __name__:
            from .CSharpLexer import CSharpLexer
        else:
            from CSharpLexer import CSharpLexer
        _L = CSharpLexer
    return _L


_TEXT, _HOLE, _FORMAT = 0, 1, 2
_NEW_LINES = frozenset((0x0D, 0x0A, 0x85, 0x2028, 0x2029))
_ESCAPES = frozenset(ord(c) for c in "'\"\\0abefnrtv")


def _is_new_line(c):
    return c in _NEW_LINES


def _is_hex(c):
    return 0x30 <= c <= 0x39 or 0x61 <= c <= 0x66 or 0x41 <= c <= 0x46


class _Frame:
    __slots__ = ("dollars", "verbatim", "quotes", "multi_line", "part", "depth")

    def __init__(self):
        self.dollars = 0
        self.verbatim = False
        self.quotes = 0
        self.multi_line = False
        self.part = _TEXT
        self.depth = 0

    @property
    def raw(self):
        return self.quotes > 0


class CSharpLexerBase(Lexer):

    def __init__(self, input: InputStream, output=sys.stdout):
        super().__init__(input, output)
        _lexer_class()
        self._frames = []
        # Preprocessor state
        self._pending = []
        self._symbols = set()
        self._condition = []
        self._taken = []
        self._expr = []
        self._epos = 0
        # --DSYM or --DSYM;SYM2 among the program's arguments (mirrors csc /define:)
        for arg in sys.argv:
            if arg.startswith("--D"):
                for sym in arg[3:].split(";"):
                    if sym:
                        self._symbols.add(sym)

    # ---------------------------------------------------------------------
    # Strings that rules alone cannot express (see the C# version)
    # ---------------------------------------------------------------------

    def OnInterpolatedStringStart(self):
        frame = _Frame()
        for c in self.text:
            if c == "$":
                frame.dollars += 1
            elif c == "@":
                frame.verbatim = True
            elif c == '"':
                frame.quotes += 1
        if frame.quotes < 3:
            frame.quotes = 0
        if frame.raw:
            frame.multi_line = self._rest_of_line_is_blank()
        self._frames.append(frame)

    def OnRawStringStart(self):
        quotes = len(self.text)
        multi_line = self._rest_of_line_is_blank()
        inp = self._input
        while True:
            c = inp.LA(1)
            if c == Token.EOF:
                self._error("Unterminated raw string literal.")
                return
            if not multi_line and _is_new_line(c):
                self._error("Newline in a single-line raw string literal.")
                return
            if c == 0x22:
                n = self._run(0x22)
                if n >= quotes:
                    if n > quotes:
                        self._error("The raw string literal has more closing quotes than opening quotes.")
                    self._consume(n)
                    if inp.LA(1) in (0x75, 0x55) and inp.LA(2) == 0x38:
                        self._consume(2)
                    return
                self._consume(n)
                continue
            self._consume(1)

    def _rest_of_line_is_blank(self):
        inp = self._input
        i = 1
        while True:
            c = inp.LA(i)
            if c == Token.EOF or _is_new_line(c):
                return True
            if c not in (0x20, 0x09, 0x0B, 0x0C):
                return False
            i += 1

    def _run(self, c):
        inp = self._input
        n = 0
        while inp.LA(n + 1) == c:
            n += 1
        return n

    def _consume(self, n):
        interp = self._interp
        inp = self._input
        for _ in range(n):
            interp.consume(inp)

    def _error(self, message):
        self.getErrorListenerDispatch().syntaxError(self, None, self.line, self.column, message, None)

    def _make(self, ttype, start, line, column, channel=Token.DEFAULT_CHANNEL):
        return self._factory.create(self._tokenFactorySourcePair, ttype, None, channel,
                                    start, self._input.index - 1, line, column)

    def _next_in_string(self, frame):
        L = _L
        if frame.part == _TEXT:
            return self._scan_text(frame)
        if frame.part == _FORMAT:
            return self._scan_format(frame)
        if frame.depth > 0:
            return None
        inp = self._input
        c = inp.LA(1)
        if c == 0x7D:  # }
            start, line, column = inp.index, self.line, self.column
            need = frame.dollars if frame.raw else 1
            n = self._run(0x7D)
            if n < need:
                self._error("The interpolation is closed by too few '}'.")
            self._consume(min(n, need))
            frame.part = _TEXT
            return self._make(L.INTERPOLATION_CLOSE, start, line, column)
        if c == 0x3A and inp.LA(2) != 0x3A:  # : but not ::
            start, line, column = inp.index, self.line, self.column
            self._consume(1)
            frame.part = _FORMAT
            return self._make(L.COLON, start, line, column)
        return None

    def _scan_text(self, frame):
        L = _L
        inp = self._input
        start, line, column = inp.index, self.line, self.column
        while True:
            c = inp.LA(1)
            empty = inp.index == start
            if c == Token.EOF:
                if not empty:
                    return self._make(L.INTERPOLATED_TEXT, start, line, column)
                self._error("Unterminated interpolated string.")
                self._frames.pop()
                return self._make(L.INTERPOLATED_STRING_END, start, line, column)
            if frame.raw:
                if c == 0x22:
                    n = self._run(0x22)
                    if n < frame.quotes:
                        self._consume(n)
                        continue
                    if not empty:
                        return self._make(L.INTERPOLATED_TEXT, start, line, column)
                    if n > frame.quotes:
                        self._error("The raw string literal has more closing quotes than opening quotes.")
                    self._consume(n)
                    self._frames.pop()
                    return self._make(L.INTERPOLATED_STRING_END, start, line, column)
                if c == 0x7B:
                    n = self._run(0x7B)
                    if n < frame.dollars:
                        self._consume(n)
                        continue
                    if n - frame.dollars >= frame.dollars:
                        self._error("Too many '{' for the number of '$' in the raw string literal.")
                    if n > frame.dollars:
                        self._consume(n - frame.dollars)
                        continue
                    if not empty:
                        return self._make(L.INTERPOLATED_TEXT, start, line, column)
                    self._consume(n)
                    frame.part = _HOLE
                    frame.depth = 0
                    return self._make(L.INTERPOLATION_OPEN, start, line, column)
                if c == 0x7D:
                    n = self._run(0x7D)
                    if n >= frame.dollars:
                        self._error("Too many '}' for the number of '$' in the raw string literal.")
                    self._consume(n)
                    continue
                if not frame.multi_line and _is_new_line(c):
                    self._error("Newline in a single-line raw string literal.")
                    return self._end_after_error(start, line, column)
                self._consume(1)
                continue
            if c == 0x22:
                if frame.verbatim and inp.LA(2) == 0x22:
                    self._consume(2)
                    continue
                if not empty:
                    return self._make(L.INTERPOLATED_TEXT, start, line, column)
                self._consume(1)
                self._frames.pop()
                return self._make(L.INTERPOLATED_STRING_END, start, line, column)
            if c == 0x7B:
                if inp.LA(2) == 0x7B:
                    self._consume(2)
                    continue
                if not empty:
                    return self._make(L.INTERPOLATED_TEXT, start, line, column)
                self._consume(1)
                frame.part = _HOLE
                frame.depth = 0
                return self._make(L.INTERPOLATION_OPEN, start, line, column)
            if c == 0x7D:
                if inp.LA(2) != 0x7D:
                    self._error("A '}' in an interpolated string must be doubled.")
                self._consume(2 if inp.LA(2) == 0x7D else 1)
                continue
            if not frame.verbatim and c == 0x5C:
                self._consume_escape()
                continue
            if not frame.verbatim and _is_new_line(c):
                self._error("Newline in an interpolated string.")
                return self._end_after_error(start, line, column)
            self._consume(1)

    def _end_after_error(self, start, line, column):
        L = _L
        self._frames.pop()
        ttype = L.INTERPOLATED_STRING_END if self._input.index == start else L.INTERPOLATED_TEXT
        return self._make(ttype, start, line, column)

    def _scan_format(self, frame):
        inp = self._input
        start, line, column = inp.index, self.line, self.column
        while True:
            c = inp.LA(1)
            if c == Token.EOF or c == 0x7D:
                break
            if not frame.raw and not frame.verbatim and _is_new_line(c):
                break
            if not frame.raw and c == 0x7B:
                self._error("A '{' is not allowed in the format of an interpolation.")
            if not frame.raw and c == 0x22 and not (frame.verbatim and inp.LA(2) == 0x22):
                break
            self._consume(2 if c == 0x22 and frame.verbatim and not frame.raw else 1)
        frame.part = _HOLE
        frame.depth = 0
        if inp.index == start:
            return self.nextToken()
        return self._make(_L.INTERPOLATION_FORMAT, start, line, column)

    def _consume_escape(self):
        inp = self._input
        c = inp.LA(2)
        if c in _ESCAPES:
            self._consume(2)
            return
        if c == 0x78:  # x
            self._consume(2)
            n = 0
            while n < 4 and _is_hex(inp.LA(1)):
                self._consume(1)
                n += 1
            if n == 0:
                self._error("Invalid escape sequence.")
            return
        if c in (0x75, 0x55):  # u U
            want = 4 if c == 0x75 else 8
            self._consume(2)
            for _ in range(want):
                if not _is_hex(inp.LA(1)):
                    self._error("Invalid escape sequence.")
                    return
                self._consume(1)
            return
        self._error("Invalid escape sequence.")
        self._consume(1 if c == Token.EOF else 2)

    def _track_depth(self, token):
        if not self._frames:
            return
        frame = self._frames[-1]
        if frame.part != _HOLE:
            return
        L = _L
        t = token.type
        if t == L.OPEN_PARENS or t == L.OPEN_BRACKET or t == L.OPEN_BRACE:
            frame.depth += 1
        elif t == L.CLOSE_PARENS or t == L.CLOSE_BRACKET or t == L.CLOSE_BRACE:
            if frame.depth > 0:
                frame.depth -= 1

    # ---------------------------------------------------------------------
    # Preprocessor
    # ---------------------------------------------------------------------

    def _is_active(self):
        return not self._condition or self._condition[-1]

    def nextToken(self):
        if self._pending:
            return self._pending.pop(0)

        if self._frames:
            in_string = self._next_in_string(self._frames[-1])
            if in_string is not None:
                return in_string

        tok = super().nextToken()
        self._track_depth(tok)

        L = _L
        if tok.channel == L.DIRECTIVE:
            skipped = None
            t = tok.type
            if t == L.DEFINE:
                self._handle_define()
            elif t == L.UNDEF:
                self._handle_undef()
            elif t == L.IF:
                skipped = self._handle_if()
            elif t == L.ELIF:
                skipped = self._handle_elif()
            elif t == L.ELSE:
                skipped = self._handle_else()
            elif t == L.ENDIF:
                self._handle_endif()
            if skipped is not None:
                self._pending.append(skipped)

        return tok

    def _handle_define(self):
        sym = self._symbol_from_line(self._collect_line())
        if self._is_active() and sym is not None:
            self._symbols.add(sym)

    def _handle_undef(self):
        sym = self._symbol_from_line(self._collect_line())
        if self._is_active() and sym is not None:
            self._symbols.discard(sym)

    def _handle_if(self):
        line = self._collect_line()
        result = self._is_active() and self._evaluate(line)
        self._condition.append(result)
        self._taken.append(result)
        return None if result else self._skip_false_block()

    def _handle_elif(self):
        line = self._collect_line()
        already_taken = self._taken.pop() if self._taken else False
        if self._condition:
            self._condition.pop()
        result = not already_taken and self._is_active() and self._evaluate(line)
        self._condition.append(result)
        self._taken.append(already_taken or result)
        return None if result else self._skip_false_block()

    def _handle_else(self):
        self._collect_line()
        already_taken = self._taken.pop() if self._taken else False
        if self._condition:
            self._condition.pop()
        result = not already_taken and self._is_active()
        self._condition.append(result)
        self._taken.append(True)
        return None if result else self._skip_false_block()

    def _handle_endif(self):
        self._collect_line()
        if self._condition:
            self._condition.pop()
        if self._taken:
            self._taken.pop()

    def _collect_line(self):
        L = _L
        tokens = []
        while True:
            t = super().nextToken()
            if t.channel != Token.HIDDEN_CHANNEL and t.channel != L.COMMENTS_CHANNEL:
                tokens.append(t)
            if t.type == L.DIRECTIVE_NEW_LINE or t.type == Token.EOF:
                break
        return tokens

    @staticmethod
    def _symbol_from_line(line):
        for t in line:
            if t.type == _L.CONDITIONAL_SYMBOL:
                return t.text
        return None

    def _skip_false_block(self):
        inp = self._input
        depth = 1
        at_line_start = True
        start, start_line, start_column = inp.index, self.line, self.column
        while True:
            c = inp.LA(1)
            if c == Token.EOF:
                break
            if _is_new_line(c):
                self._consume(2 if c == 0x0D and inp.LA(2) == 0x0A else 1)
                at_line_start = True
                continue
            if at_line_start and (c == 0x20 or c == 0x09):
                self._consume(1)
                continue
            if at_line_start and c == 0x23:  # #
                kw = self._peek_keyword()
                if kw == "if":
                    depth += 1
                elif kw == "endif":
                    depth -= 1
                    if depth == 0:
                        break
                elif kw in ("else", "elif") and depth == 1:
                    break
            at_line_start = False
            self._consume(1)
        return self._make(_L.SKIPPED_SECTION, start, start_line, start_column, Token.HIDDEN_CHANNEL)

    def _peek_keyword(self):
        inp = self._input
        i = 2
        while inp.LA(i) in (0x20, 0x09):
            i += 1
        chars = []
        while True:
            c = inp.LA(i)
            if not (0x61 <= c <= 0x7A or 0x41 <= c <= 0x5A):
                break
            chars.append(chr(c))
            i += 1
        return "".join(chars)

    def _evaluate(self, tokens):
        self._expr = tokens
        self._epos = 0
        return self._parse_or()

    def _peek_type(self):
        if self._epos < len(self._expr):
            t = self._expr[self._epos].type
            if t != _L.DIRECTIVE_NEW_LINE and t != Token.EOF:
                return t
        return -1

    def _econsume(self):
        t = self._expr[self._epos]
        self._epos += 1
        return t

    def _parse_or(self):
        v = self._parse_and()
        while self._peek_type() == _L.OP_OR:
            self._econsume()
            r = self._parse_and()
            v = r or v
        return v

    def _parse_and(self):
        v = self._parse_eq()
        while self._peek_type() == _L.OP_AND:
            self._econsume()
            r = self._parse_eq()
            v = r and v
        return v

    def _parse_eq(self):
        v = self._parse_unary()
        if self._peek_type() == _L.OP_EQ:
            self._econsume()
            return v == self._parse_unary()
        if self._peek_type() == _L.OP_NE:
            self._econsume()
            return v != self._parse_unary()
        return v

    def _parse_unary(self):
        if self._peek_type() == _L.BANG:
            self._econsume()
            return not self._parse_unary()
        return self._parse_primary()

    def _parse_primary(self):
        t = self._peek_type()
        if t == _L.TRUE:
            self._econsume()
            return True
        if t == _L.FALSE:
            self._econsume()
            return False
        if t == _L.CONDITIONAL_SYMBOL:
            return self._econsume().text in self._symbols
        if t == _L.OPEN_PARENS:
            self._econsume()
            v = self._parse_or()
            if self._peek_type() == _L.CLOSE_PARENS:
                self._econsume()
            return v
        return False
