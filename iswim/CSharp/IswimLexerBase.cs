using Antlr4.Runtime;
using System.Collections.Generic;
using System;
using System.IO;
using System.Linq;
using System.Text.RegularExpressions;

// Implements Landin's "offside rule" (Section 3 of "The Next 700
// Programming Languages"), the same way this repository's GDScript /
// Python-family grammars implement Python's layout rule (see
// gdscript/CSharp/GDScriptLexerBase.cs, which this is adapted from).
public abstract class IswimLexerBase : Lexer {
	// A queue where extra tokens are pushed on (see the NEWLINE lexer rule).
	private LinkedList<IToken> Tokens = new LinkedList<IToken>();
	// The stack that keeps track of the indentation level.
	private Stack<int> Indents = new Stack<int>();
	// The amount of opened parentheses.
	private int Opened = 0;
	// The most recently produced token.
	private IToken LastToken = null;

	public IswimLexerBase(ICharStream input)
			: base(input)
	{
	}
	public IswimLexerBase(ICharStream input, TextWriter output, TextWriter errorOutput)
			: base(input, output, errorOutput)
	{
	}

	public override void Emit(IToken token)
	{
		base.Token = token;
		Tokens.AddLast(token);
	}

	private CommonToken CommonToken(int type, string text)
	{
		int stop = CharIndex - 1;
		int start = text.Length == 0 ? stop : stop - text.Length + 1;
		return new CommonToken(Tuple.Create((ITokenSource)this, (ICharStream)InputStream), type, DefaultTokenChannel, start, stop);
	}

	private IToken CreateDedent()
	{
		var dedent = CommonToken(IswimParser.DEDENT, "");
		dedent.Line = LastToken.Line;
		return dedent;
	}

	public override IToken NextToken()
	{
		// Check if the end-of-file is ahead and there are still some DEDENTS expected.
		if (((ICharStream)InputStream).LA(1) == Eof && Indents.Count != 0)
		{
			// Remove any trailing EOF tokens from our buffer.
			for (var node = Tokens.First; node != null; )
			{
				var temp = node.Next;
				if (node.Value.Type == Eof)
				{
					Tokens.Remove(node);
				}
				node = temp;
			}

			// First emit an extra line break that serves as the end of the phrase.
			this.Emit(CommonToken(IswimParser.NEWLINE, "\n"));

			// Now emit as much DEDENT tokens as needed.
			while (Indents.Count != 0)
			{
				Emit(CreateDedent());
				Indents.Pop();
			}

			// Put the EOF back on the token stream.
			Emit(CommonToken(IswimParser.Eof, "<EOF>"));
		}

		var next = base.NextToken();
		if (next.Channel == DefaultTokenChannel)
		{
			// Keep track of the last token on the default channel.
			LastToken = next;
		}

		if (Tokens.Count == 0)
		{
			return next;
		}
		else
		{
			var x = Tokens.First.Value;
			Tokens.RemoveFirst();
			return x;
		}
	}

	// Tabs advance to the next multiple of 8; the paper never commits to
	// a fixed physical representation, so this follows the same
	// convention as this repo's other offside-rule grammars.
	static int GetIndentationCount(string spaces)
	{
		int count = 0;
		foreach (char ch in spaces.ToCharArray())
		{
			count += ch == '\t' ? 8 - (count % 8) : 1;
		}
		return count;
	}

	public bool atStartOfInput()
	{
		return Column == 0 && Line == 1;
	}

	public void openBrace(){
		Opened++;
	}

	public void closeBrace(){
		Opened--;
	}

	public void onNewLine(){
		var newLine = (new Regex("[^\r\n]+")).Replace(Text, "");
		var spaces = (new Regex("[\r\n]+")).Replace(Text, "");

		int next = ((ICharStream)InputStream).LA(1);
		if (Opened > 0 || next == '\r' || next == '\n' || next == -1)
		{
			// Inside a parenthesis, or on a blank line, or right before
			// EOF: ignore all indents, dedents and line breaks -- a
			// bracketed subsegment is explicitly exempted from the
			// offside rule by the paper.
			Skip();
		}
		else
		{
			if (LastToken != null)
			{
				Emit(CommonToken(IswimParser.NEWLINE, newLine));
			}
			int indent = GetIndentationCount(spaces);
			int previous = Indents.Count == 0 ? 0 : Indents.Peek();
			if (indent == previous)
			{
				Skip();
			}
			else if (indent > previous) {
				Indents.Push(indent);
				Emit(CommonToken(IswimParser.INDENT, spaces));
			}
			else {
				// Possibly emit more than one DEDENT token.
				while(Indents.Count != 0 && Indents.Peek() > indent)
				{
					this.Emit(CreateDedent());
					Indents.Pop();
				}
			}
		}
	}

	public override void Reset()
	{
		Tokens = new LinkedList<IToken>();
		Indents = new Stack<int>();
		Opened = 0;
		LastToken = null;
		base.Reset();
	}
}
