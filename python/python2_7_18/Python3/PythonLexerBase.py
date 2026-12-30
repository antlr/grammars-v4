#!/usr/bin/env python3

# The MIT License (MIT)
# Copyright (c) 2021 Robert Einhorn
#
# Permission is hereby granted, free of charge, to any person obtaining a copy
# of this software and associated documentation files (the "Software"), to deal
# in the Software without restriction, including without limitation the rights
# to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
# copies of the Software, and to permit persons to whom the Software is
# furnished to do so, subject to the following conditions:
# The above copyright notice and this permission notice shall be included in
# all copies or substantial portions of the Software.
# THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
# IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
# FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
# AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
# LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
# OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
# THE SOFTWARE.

# Project      : A helper class for the ANTLR4 Python 2.7.18 lexer grammar that assists
#                with tokenizing indentation, the Python 2 print statement, and
#                encoding declarations.
#
# Developed by : Robert Einhorn

from collections import deque
from typing import TextIO
from antlr4 import InputStream, Lexer, Token
from antlr4.Token import CommonToken
import sys

class PythonLexerBase(Lexer):
    # The default encoding for Python 2 source files without an encoding declaration (PEP 263)
    DEFAULT_ENCODING: str = "ASCII"

    _TAB_LENGTH: int = 8
    _ERR_TXT: str = " ERROR: "

    def __init__(self, input_stream: InputStream, output: TextIO = sys.stdout):
        super().__init__(input_stream, output)
        self._init()

    def reset(self) -> None:
        super().reset()
        self._init()

    def _init(self) -> None:
        self._source_encoding: str = ""

        # Indentation handling
        self._indentation_length_stack: list[int] = []

        # Queued tokens waiting to be emitted to the token stream
        self._pending_token_queue: deque[CommonToken] = deque()
        self._previous_pending_token_type: int = 0
        self._last_pending_token_type_from_default_channel: int = 0

        # Parenthesis / bracket / brace counts
        self._open_paren_bracket_brace_count: int = 0

        # State flags for tracking a "from __future__ import ..." statement.
        self._is_from: bool = False
        self._is_from_future: bool = False
        self._is_from_future_import: bool = False
        self._has_from_future_import_print_function: bool = False

        # current / lookahead tokens
        self._cur_token: CommonToken = None
        self._la_token:  CommonToken = None

    def set_encoding(self, encoding: str) -> None:
        """
        Sets the encoding to emit an ENCODING token at the start of the token stream.

        Leave empty if not needed (e.g., when parsing from string).

        :param encoding: The encoding (e.g., "utf-8"), or empty string to disable ENCODING token.
        """
        self._source_encoding = encoding

    def nextToken(self) -> CommonToken:  # Reading the input stream until EOF is reached
        self._process_current_token()
        return self._pending_token_queue.popleft()  # Add the queued token to the token stream

    def _process_current_token(self) -> None:
        if self._previous_pending_token_type == Token.EOF:
            return

        self._set_current_and_look_ahead_tokens()
        if not self._indentation_length_stack:  # We're at the first token
            self._handle_start_of_input()

        match self._cur_token.type:
            case self.NEWLINE:
                self._handle_NEWLINE_token()
            case self.LPAR | self.LSQB | self.LBRACE:
                self._open_paren_bracket_brace_count += 1
                self._add_pending_token(self._cur_token)
            case self.RPAR | self.RSQB | self.RBRACE:
                self._open_paren_bracket_brace_count -= 1
                self._add_pending_token(self._cur_token)
            case self.NAME:
                if self._is_from_future_import and self._cur_token.text == "print_function":
                    self._has_from_future_import_print_function = True
                elif self._is_from and self._cur_token.text == "__future__":
                    self._is_from_future = True
                self._add_pending_token(self._cur_token)
            case self.PRINT:
                self._normalize_print_token()
            case self.FROM:
                if not self._has_from_future_import_print_function:
                    self._is_from = True
                self._add_pending_token(self._cur_token)
            case self.IMPORT:
                if self._is_from_future:
                    self._is_from_future_import = True
                self._add_pending_token(self._cur_token)
            case self.SEMI:
                self._process_end_of_from_statement()
                self._add_pending_token(self._cur_token)
            case self.ERRORTOKEN:
                self._report_lexer_error("token recognition error at: '" + self._cur_token.text + "'")
                self._add_pending_token(self._cur_token)
            case Token.EOF:
                self._handle_EOF_token()
            case _:
                self._add_pending_token(self._cur_token)

    def _set_current_and_look_ahead_tokens(self) -> None:
        self._cur_token = super().nextToken() if self._la_token is None else self._la_token
        self._la_token = self._cur_token if self._cur_token.type == Token.EOF else super().nextToken()

    # ===================== Leading‑Token Preprocessing =====================
    # Handles BOM skipping, ENCODING token insertion, suppression of leading
    # NEWLINE tokens, and validation of the first INDENT before normal token
    # processing begins.
    def _handle_start_of_input(self) -> None:
        # - initialize indent stack with a default 0 indentation length
        # - skip BOM token
        # - insert ENCODING token (if any)
        # - hide leading NEWLINE(s)
        # - insert leading INDENT if first statement is indented

        # The initial indentation length is never popped.
        self._indentation_length_stack.append(0)

        if self._cur_token.type == self.BOM:
            self._set_current_and_look_ahead_tokens()
        self._insert_ENCODING_token()

        while self._cur_token.type != Token.EOF:
            if self._cur_token.channel == Token.DEFAULT_CHANNEL:
                if self._cur_token.type == self.NEWLINE:
                    # all the NEWLINE tokens must be ignored before the first statement
                    self._hide_and_add_pending_token(self._cur_token)
                else:  # We're at the first statement
                    self._insert_leading_indent_token()
                    return  # continue the processing of the current token with __process_current_token()
            else:
                self._add_pending_token(self._cur_token) # it can be WS, EXPLICIT_LINE_JOINING or COMMENT token
            self._set_current_and_look_ahead_tokens()
        # continue the processing of the EOF token with __process_current_token()

    def _insert_ENCODING_token(self) -> None:  # https://peps.python.org/pep-0263/
        if not self._source_encoding:
            return

        encoding_token: CommonToken = self._cur_token.clone()
        encoding_token.type = self.ENCODING
        encoding_token.channel = Token.HIDDEN_CHANNEL
        encoding_token.stop = 0
        encoding_token.start = 0
        encoding_token.text = self._source_encoding
        encoding_token.line = 0
        encoding_token.column = -1
        self._add_pending_token(encoding_token)

    def _insert_leading_indent_token(self) -> None:
        if self._previous_pending_token_type == self.WS:
            prev_token: CommonToken = self._pending_token_queue[-1]  # stack peek, WS token
            if self._get_indentation_length(prev_token.text) != 0:  # there is an "indentation" before the first statement
                err_msg: str = "first statement indented"
                self._report_lexer_error(err_msg)
                # insert an INDENT token before the first statement to trigger an 'unexpected indent' error later in the parser
                self._create_and_add_pending_token(self._cur_token, self.INDENT, PythonLexerBase._ERR_TXT + err_msg)

    def _process_end_of_from_statement(self) -> None:
        if self._is_from:
            self._is_from = False
            self._is_from_future = False
            self._is_from_future_import = False

    def _normalize_print_token(self) -> None:
        if self._has_from_future_import_print_function:
            # Replace the PRINT token with a NAME token so "print" can be parsed as a function call
            self._create_and_add_pending_token(self._cur_token, self.NAME, "print")
        else:
            self._add_pending_token(self._cur_token) # the PRINT token is kept as is

    # ===================== Indentation Handling =====================
    # Processes NEWLINE tokens, computes indentation length from leading
    # whitespace, manages the INDENT/DEDENT stack, emits the appropriate
    # indentation tokens, and detects inconsistent mixing of tabs and spaces

    def _handle_NEWLINE_token(self) -> None:
        if self._open_paren_bracket_brace_count == 0:
            self._process_end_of_from_statement()
        elif self._open_paren_bracket_brace_count > 0:  # We're in an implicit line joining, ignore the current NEWLINE token
            self._hide_and_add_pending_token(self._cur_token)
            return

        nl_token: CommonToken = self._cur_token.clone()  # save the current NEWLINE token
        is_looking_ahead: bool = self._la_token.type == self.WS
        if is_looking_ahead:
            self._set_current_and_look_ahead_tokens()  # set the next two tokens

        match self._la_token.type:
            case self.NEWLINE | self.COMMENT:
                # We're before a blank line or a comment or type comment or a type ignore comment
                self._hide_and_add_pending_token(nl_token)  # ignore the NEWLINE token
                if is_looking_ahead:
                    self._add_pending_token(self._cur_token)  # WS token
            case _:
                self._add_pending_token(nl_token)
                if is_looking_ahead:  # We're on a whitespace(s) followed by a statement
                    self._add_pending_token(self._cur_token)  # WS token
                    indentation_length: int = self._get_indentation_length(self._cur_token.text)
                    self._insert_INDENT_or_DEDENT_token(indentation_length)  # may insert INDENT token or DEDENT token(s)
                else:  # We're at a newline followed by a statement (there is no whitespace before the statement)
                    self._insert_INDENT_or_DEDENT_token(0)  # may insert DEDENT token(s)

    def _insert_INDENT_or_DEDENT_token(self, indent_length: int) -> None:
        prev_indent_length: int = self._indentation_length_stack[-1]  # stack peek
        if indent_length > prev_indent_length:
            self._create_and_add_pending_token(self._la_token, self.INDENT, None)
            self._indentation_length_stack.append(indent_length)  # stack push
            return

        while indent_length < prev_indent_length:  # more than 1 DEDENT token may be inserted to the token stream
            self._indentation_length_stack.pop()
            prev_indent_length = self._indentation_length_stack[-1]  # stack peek
            if indent_length <= prev_indent_length:
                self._create_and_add_pending_token(self._la_token, self.DEDENT, None)
            else:
                self._report_error("inconsistent dedent")

    def _get_indentation_length(self, indent_text: str) -> int:  # the indent_text may contain spaces, tabs or form feeds
        length: int = 0
        if self._la_token.type != Token.EOF:
            for ch in indent_text:
                if ch == ' ':  # space
                    length += 1
                elif ch == '\t':
                    length += PythonLexerBase.TAB_LENGTH - (length % PythonLexerBase.TAB_LENGTH)
                elif ch == '\f':  # form feed
                    length = 0

        return length

    # ===================== Trailing‑Token Finalization =====================
    # Handles end-of-input cleanup, including emission of remaining DEDENT tokens,
    # final NEWLINE normalization, and generation of the EOF token to properly
    # terminate the logical token stream.

    def _insert_trailing_tokens(self) -> None:
        match self._last_pending_token_type_from_default_channel:
            case self.NEWLINE | self.DEDENT:
                pass  # no trailing NEWLINE token is needed
            case _:  # insert an extra trailing NEWLINE token that serves as the end of the last statement
                self._create_and_add_pending_token(self._la_token, self.NEWLINE, None)  # _la_token is EOF
        self._insert_INDENT_or_DEDENT_token(0)  # Now insert as much trailing DEDENT tokens as needed

    def _handle_EOF_token(self) -> None:
        if self._last_pending_token_type_from_default_channel > 0:
            # there was statement in the input (leading NEWLINE tokens are hidden)
            self._insert_trailing_tokens()
        self._add_pending_token(self._cur_token)

    # ===================== Pending‑Token Management =====================
    # Manages the queue of pending tokens, including emission of normal and hidden
    # tokens, preserving correct output order for the token stream.

    def _hide_and_add_pending_token(self, original_token: CommonToken) -> None:
        original_token.channel = Token.HIDDEN_CHANNEL
        self._add_pending_token(original_token)

    def _create_and_add_pending_token(self, original_token: CommonToken, token_type: int, token_text: list[str] | None) -> None:
        token: CommonToken = original_token.clone()
        token.type = token_type
        token.channel = Token.DEFAULT_CHANNEL
        token.stop = original_token.start - 1
        token.text = f"<{self.symbolicNames[token_type]}>" if token_text is None else token_text

        self._add_pending_token(token)

    def _add_pending_token(self, token: CommonToken) -> None:
        # save the last pending token type because the _pending_token_queue can be empty by the nextToken()
        self._previous_pending_token_type = token.type
        if token.channel == Token.DEFAULT_CHANNEL:
            self._last_pending_token_type_from_default_channel = self._previous_pending_token_type
        self._pending_token_queue.append(token)

    # ===================== Error Reporting & Diagnostics =====================
    # Provides consistent lexer-level error reporting, including generation of
    # ERRORTOKEN instances, construction of human-readable diagnostic messages,
    # and insertion of error markers into the token stream to ensure that the
    # parser receives accurate context for recovery.

    def _report_lexer_error(self, err_msg: str) -> None:
        self.getErrorListenerDispatch().syntaxError(self,
                                                    self._cur_token.type,
                                                    self._cur_token.line,
                                                    self._cur_token.column,
                                                    " LEXER" + PythonLexerBase._ERR_TXT + err_msg,
                                                    None)

    def _report_error(self, err_msg: str) -> None:
        self._report_lexer_error(err_msg)

        self._create_and_add_pending_token(self._la_token, self.ERRORTOKEN, PythonLexerBase._ERR_TXT + err_msg)
        # the ERRORTOKEN also triggers a parser error
