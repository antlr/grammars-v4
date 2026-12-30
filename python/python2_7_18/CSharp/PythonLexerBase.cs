/*
The MIT License (MIT)
Copyright (c) 2021 Robert Einhorn

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:
The above copyright notice and this permission notice shall be included in
all copies or substantial portions of the Software.
THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
THE SOFTWARE.
 */

/*
 * Project      : A helper class for an ANTLR4 Python 2 lexer grammar that assists with indentation handling and print tokenization.
 *
 * Developed by : Robert Einhorn
 */

using Antlr4.Runtime;
using System;
using System.Collections.Frozen;
using System.Collections.Generic;
using System.IO;

#nullable enable annotations
public class MyClass
{
    // ...
}

public abstract class PythonLexerBase : Lexer
{
    // The default encoding for Python 2 source files without an encoding declaration (PEP 263)
    public static readonly string DEFAULT_ENCODING = "ASCII";

    private const string ERR_TXT = " ERROR: ";
    private const int TAB_LENGTH = 8;

    private string sourceEncoding = string.Empty;

    // Indentation handling
    private Stack<int> indentationLengthStack = new();

    // Queued tokens waiting to be emitted to the token stream
    private LinkedList<IToken> pendingTokenQueue = new();

    // Last pending token types
    private int previousPendingTokenType;
    private int lastPendingTokenTypeFromDefaultChannel;

    // Parenthesis / bracket / brace counts
    private int openParenBracketBraceCount;

    // State flags for tracking a "from __future__ import ..." statement.
    private bool is_from;
    private bool is_from_future;
    private bool is_from_future_import;
    private bool has_from_future_import_print_function;

    // current / lookahead tokens
    private IToken curToken = null!;
    private IToken laToken = null!;

    protected PythonLexerBase(ICharStream input)
        : this(input, Console.Out, Console.Error) { }

    protected PythonLexerBase(ICharStream input, TextWriter output, TextWriter errorOutput)
        : base(input, output, errorOutput) { }

    public override void Reset()
    {
        base.Reset();
        this.Init();
    }

    private void Init()
    {
        this.sourceEncoding = string.Empty;
        this.indentationLengthStack.Clear();
        this.pendingTokenQueue.Clear();
        this.previousPendingTokenType = 0;
        this.lastPendingTokenTypeFromDefaultChannel = 0;
        this.openParenBracketBraceCount = 0;
        this.is_from = false;
        this.is_from_future = false;
        this.is_from_future_import = false;
        this.has_from_future_import_print_function = false;
        this.curToken = null!;
        this.laToken = null!;
    }

    /// <summary>
    /// Sets the encoding to emit an ENCODING token at the start of the token stream.
    /// Leave empty if not needed (e.g., when parsing from string).
    /// </summary>
    /// <param sourceEncoding="encoding">
    /// The encoding (e.g., "utf-8"), or empty string to disable ENCODING token.
    /// </param>
    public void SetEncoding(string encoding)
    {
        this.sourceEncoding = encoding;
    }

    public override IToken NextToken() // Reading the input stream until EOF is reached
    {
        this.ProcessCurrentToken();
        IToken firstPendingToken = this.pendingTokenQueue.First!.Value;
        this.pendingTokenQueue.RemoveFirst();
        return firstPendingToken; // Add the queued token to the token stream
    }

    private void ProcessCurrentToken()
    {
        if (this.previousPendingTokenType == TokenConstants.EOF) { return; }

        this.SetCurrentAndLookAheadTokens();
        if (this.indentationLengthStack.Count == 0) // We're at the first token
        {
            this.HandleStartOfInput();
        }

        switch (this.curToken.Type)
        {
            case PythonLexer.NEWLINE:
                this.HandleNEWLINEtoken();
                break;
            case PythonLexer.LPAR:
            case PythonLexer.LSQB:
            case PythonLexer.LBRACE:
                this.openParenBracketBraceCount++;
                this.AddPendingToken(this.curToken);
                break;
            case PythonLexer.RPAR:
            case PythonLexer.RSQB:
            case PythonLexer.RBRACE:
                this.openParenBracketBraceCount--;
                this.AddPendingToken(this.curToken);
                break;
            case PythonLexer.NAME:
                if (this.is_from_future_import && this.curToken.Text == "print_function")
                {
                    this.has_from_future_import_print_function = true;
                }
                else if (this.is_from && this.curToken.Text == "__future__")
                {
                    this.is_from_future = true;
                }
                this.AddPendingToken(this.curToken);
                break;
            case PythonLexer.PRINT:
                this.NormalizePrintToken();
                break;
            case PythonLexer.FROM:
                if (!this.has_from_future_import_print_function)
                {
                    this.is_from = true;
                }
                this.AddPendingToken(this.curToken);
                break;
            case PythonLexer.IMPORT:
                if (this.is_from_future)
                {
                    this.is_from_future_import = true;
                }
                this.AddPendingToken(this.curToken);
                break;
            case PythonLexer.SEMI:
                this.ProcessEndOfFromStatement();
                this.AddPendingToken(this.curToken);
                break;
            case PythonLexer.ERRORTOKEN:
                ReportLexerError($"token recognition error at: '{curToken.Text}'");
                this.AddPendingToken(this.curToken);
                break;
            case TokenConstants.EOF:
                this.HandleEOFtoken();
                break;
            default:
                this.AddPendingToken(this.curToken);
                break;
        }
    }

    private void SetCurrentAndLookAheadTokens()
    {
        this.curToken = this.laToken ?? base.NextToken();

        this.laToken = this.curToken.Type == TokenConstants.EOF ?
                        this.curToken :
                        base.NextToken();
    }

    // ===================== Leading‑Token Preprocessing =====================
    // Handles BOM skipping, ENCODING token insertion, suppression of leading
    // NEWLINE tokens, and validation of the first INDENT before normal token
    // processing begins.

    private void HandleStartOfInput()
    {
        // - initialize indent stack with a default 0 indentation length
        // - skip BOM token
        // - insert ENCODING token (if any)
        // - hide leading NEWLINE(s)
        // - insert leading INDENT if first statement is indented
        this.indentationLengthStack.Push(0); // this will never be popped off

        if (this.curToken.Type == PythonLexer.BOM)
        {
            this.SetCurrentAndLookAheadTokens();
        }
        this.InsertENCODINGtoken();

        while (this.curToken.Type != TokenConstants.EOF)
        {
            if (this.curToken.Channel == TokenConstants.DefaultChannel)
            {
                if (this.curToken.Type == PythonLexer.NEWLINE)
                {
                    // all the NEWLINE tokens must be ignored before the first statement
                    this.HideAndAddPendingToken(this.curToken);
                }
                else
                { // We're at the first statement
                    this.InsertLeadingIndentToken();
                    return; // continue the processing of the current token with ProcessCurrentToken()
                }
            }
            else
            {
                this.AddPendingToken(this.curToken); // it can be WS, EXPLICIT_LINE_JOINING, or COMMENT token
            }
            this.SetCurrentAndLookAheadTokens();
        } // continue the processing of the EOF token with ProcessCurrentToken()
    }

    private void InsertENCODINGtoken() // https://peps.python.org/pep-0263/
    {
        if (this.sourceEncoding == string.Empty) { return; }

        var encodingToken = new CommonToken(this.curToken);
        encodingToken.Type = PythonLexer.ENCODING;
        encodingToken.Channel = TokenConstants.HiddenChannel;
        encodingToken.StartIndex = 0;
        encodingToken.StopIndex = 0;
        encodingToken.Text = this.sourceEncoding;
        encodingToken.Line = 0;
        encodingToken.Column = -1;
        AddPendingToken(encodingToken);
    }

    private void InsertLeadingIndentToken()
    {
        if (this.previousPendingTokenType == PythonLexer.WS)
        {
            var prevToken = this.pendingTokenQueue.Last!.Value;
            if (this.GetIndentationLength(prevToken.Text) != 0) // there is an "indentation" before the first statement
            {
                const string errMsg = "first statement indented";
                this.ReportLexerError(errMsg);
                // insert an INDENT token before the first statement to trigger an 'unexpected indent' error later in the parser
                this.CreateAndAddPendingToken(this.curToken, PythonLexer.INDENT, PythonLexerBase.ERR_TXT + errMsg);
            }
        }
    }

    private void ProcessEndOfFromStatement()
    {
        if (this.is_from)
        {
            this.is_from = false;
            this.is_from_future = false;
            this.is_from_future_import = false;
        }
    }
    private void NormalizePrintToken()
    {
        if (this.has_from_future_import_print_function)
        {
            // Replace the PRINT token with a NAME token so "print" can be parsed as a function call
            this.CreateAndAddPendingToken(this.curToken, PythonLexer.NAME, "print");
        }
        else
        {
            this.AddPendingToken(this.curToken); // the PRINT token is kept as is
        }
    }

    // ===================== Indentation Handling =====================
    // Processes NEWLINE tokens, computes indentation length from leading
    // whitespace, manages the INDENT/DEDENT stack, emits the appropriate
    // indentation tokens, and detects inconsistent mixing of tabs and spaces
    private void HandleNEWLINEtoken()
    {
        if (this.openParenBracketBraceCount == 0)
        {
            this.ProcessEndOfFromStatement();
        }
        else if (this.openParenBracketBraceCount > 0)
        {
            // We're in an implicit line joining, ignore the current NEWLINE token
            this.HideAndAddPendingToken(this.curToken);
            return;
        }

        var nlToken = new CommonToken(this.curToken); // save the current NEWLINE token
        var isLookingAhead = this.laToken.Type == PythonLexer.WS;
        if (isLookingAhead)
        {
            this.SetCurrentAndLookAheadTokens(); // set the next two tokens
        }

        switch (this.laToken.Type)
        {
            case PythonLexer.NEWLINE: // We're before a blank line
            case PythonLexer.COMMENT: // We're before a comment
                this.HideAndAddPendingToken(nlToken);
                if (isLookingAhead)
                {
                    this.AddPendingToken(this.curToken); // WS token
                }
                break;
            default:
                this.AddPendingToken(nlToken);
                if (isLookingAhead) // We're on a whitespace(s) followed by a statement
                {
                    this.AddPendingToken(this.curToken);  // WS token
                    var indentationLength = this.GetIndentationLength(this.curToken.Text);
                    this.InsertIndentOrDedentToken(indentationLength); // may insert INDENT token or DEDENT token(s)
                }
                else // We're at a newline followed by a statement (there is no whitespace before the statement)
                {
                    this.InsertIndentOrDedentToken(0); // may insert DEDENT token(s)
                }
                break;
        }
    }

    private void InsertIndentOrDedentToken(int indentLength)
    {
        var prevIndentLength = this.indentationLengthStack.Peek();
        if (indentLength > prevIndentLength)
        {
            this.CreateAndAddPendingToken(this.laToken, PythonLexer.INDENT, null);
            this.indentationLengthStack.Push(indentLength);
            return;
        }

        while (indentLength < prevIndentLength)
        { // more than 1 DEDENT token may be inserted into the token stream
            this.indentationLengthStack.Pop();
            prevIndentLength = this.indentationLengthStack.Peek();
            if (indentLength <= prevIndentLength)
            {
                this.CreateAndAddPendingToken(this.laToken, PythonLexer.DEDENT, null);
            }
            else
            {
                this.ReportError("inconsistent dedent");
            }
        }
    }

    private int GetIndentationLength(string indentText) // the indentText may contain spaces, tabs or form feeds
    {
        var length = 0;
        foreach (char ch in indentText)
        {
            switch (ch)
            {
                case ' ': // sapce
                    length++;
                    break;
                case '\t': // tab
                    length += PythonLexerBase.TAB_LENGTH - (length % PythonLexerBase.TAB_LENGTH);
                    break;
                case '\f': // form feed
                    length = 0;
                    break;
            }
        }
        return length;
    }

    // ===================== Trailing‑Token Finalization =====================
    // Handles end-of-input cleanup, including emission of remaining DEDENT tokens,
    // final NEWLINE normalization, and generation of the EOF token to properly
    // terminate the logical token stream.

    private void InsertTrailingTokens()
    {
        switch (this.lastPendingTokenTypeFromDefaultChannel)
        {
            case PythonLexer.NEWLINE:
            case PythonLexer.DEDENT:
                break; // no trailing NEWLINE token is needed
            default:
                // insert an extra trailing NEWLINE token that serves as the end of the last statement
                this.CreateAndAddPendingToken(this.laToken, PythonLexer.NEWLINE, null); // laToken is EOF
                break;
        }
        this.InsertIndentOrDedentToken(0); // Now insert as many trailing DEDENT tokens as needed
    }

    private void HandleEOFtoken()
    {
        if (this.lastPendingTokenTypeFromDefaultChannel > 0)
        {  // there was a statement in the intStream (leading NEWLINE tokens are hidden)
            this.InsertTrailingTokens();
        }
        this.AddPendingToken(this.curToken);
    }

    // ===================== Pending‑Token Management =====================
    // Manages the queue of pending tokens, including emission of normal and hidden
    // tokens, preserving correct output order for the token stream.

    private void HideAndAddPendingToken(IToken originalToken)
    {
        var token = new CommonToken(originalToken);
        token.Channel = TokenConstants.HiddenChannel;
        this.AddPendingToken(token);
    }

    private void CreateAndAddPendingToken(IToken originalToken, int tokenType, string? tokenText)
    {
        var token = new CommonToken(originalToken);
        token.Type = tokenType;
        token.Channel = TokenConstants.DefaultChannel;
        token.StopIndex = originalToken.StartIndex - 1;
        token.Text = tokenText ?? $"<{this.Vocabulary.GetSymbolicName(tokenType)}>";

        this.AddPendingToken(token);
    }

    private void AddPendingToken(IToken token)
    {
        // save the last pending token type because the pendingTokenQueue can be empty by the nextToken()
        this.previousPendingTokenType = token.Type;
        if (token.Channel == TokenConstants.DefaultChannel)
        {
            this.lastPendingTokenTypeFromDefaultChannel = this.previousPendingTokenType;
        }
        this.pendingTokenQueue.AddLast(token);
    }

    // ===================== Error Reporting & Diagnostics =====================
    // Provides consistent lexer-level error reporting, including generation of
    // ERRORTOKEN instances, construction of human-readable diagnostic messages,
    // and insertion of error markers into the token stream to ensure that the
    // parser receives accurate context for recovery.

    private void ReportLexerError(string errMsg)
    {
        this.ErrorListenerDispatch.SyntaxError(this.ErrorOutput, this, this.curToken.Type, this.curToken.Line, this.curToken.Column, " LEXER" + PythonLexerBase.ERR_TXT + errMsg, null);
    }

    private void ReportError(string errMsg)
    {
        this.ReportLexerError(errMsg);
        this.CreateAndAddPendingToken(this.laToken, PythonLexer.ERRORTOKEN, PythonLexerBase.ERR_TXT + errMsg);
        // the ERRORTOKEN also triggers a parser error
    }
}
