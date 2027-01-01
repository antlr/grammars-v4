package parser

import (
    "github.com/antlr4-go/antlr/v4"
)

// PlSqlLexerBase state
type PlSqlLexerBase struct {
    *antlr.BaseLexer

    preprocessor PlSqlPreprocessor
    preprocessed bool
    reported     bool
}

// SetPlsqlCcflags takes values for conditional compilation, "debug:true, level:2"; to be set before the first token is read.
func (l *PlSqlLexerBase) SetPlsqlCcflags(ccflags string) {
    l.preprocessor.SetCcflags(ccflags)
}

func (l *PlSqlLexerBase) SetInputStream(input antlr.CharStream) {
    l.preprocessed = false
    l.reported = false
    l.BaseLexer.SetInputStream(input)
}

func (l *PlSqlLexerBase) Reset() {
    l.reported = false
    l.BaseLexer.Reset()
}

// NextToken runs the preprocessor: SQL*Plus commands and conditional compilation go before the first token is read.
func (l *PlSqlLexerBase) NextToken() antlr.Token {
    if !l.preprocessed {
        input := l.GetInputStream()
        text := ""
        if input.Size() > 0 {
            text = input.GetText(0, input.Size()-1)
        }
        code := l.preprocessor.Process(text)
        if code != text {
            l.BaseLexer.SetInputStream(antlr.NewInputStream(code))
        }
        l.preprocessed = true
    }
    if !l.reported {
        l.reported = true
        for _, problem := range l.preprocessor.GetProblems() {
            l.GetErrorListenerDispatch().SyntaxError(l, nil, l.GetLine()+problem.Line-1, problem.Column, problem.Message, nil)
        }
    }
    return l.BaseLexer.NextToken()
}

// GetAllTokens of antlr.BaseLexer calls the NextToken of Virt, which is the BaseLexer itself until it is set.
func (l *PlSqlLexerBase) GetAllTokens() []antlr.Token {
    if l.Virt == antlr.Lexer(l.BaseLexer) {
        l.Virt = l
    }
    return l.BaseLexer.GetAllTokens()
}

func (l *PlSqlLexerBase) IsQQuoteDelimiter() bool {
    input := l.GetInputStream()
    opening := input.LA(l.TokenStartCharIndex + 2 - l.GetCharIndex())
    closing := input.LA(-2)
    switch opening {
    case '[':
        return closing == ']'
    case '{':
        return closing == '}'
    case '<':
        return closing == '>'
    case '(':
        return closing == ')'
    default:
        return closing == opening
    }
}
