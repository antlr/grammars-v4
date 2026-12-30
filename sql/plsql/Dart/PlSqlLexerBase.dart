import 'package:antlr4/antlr4.dart';
import 'dart:io';
import 'dart:convert';
import 'PlSqlPreprocessor.dart';

abstract class PlSqlLexerBase extends Lexer
{
    final PlSqlPreprocessor _preprocessor = PlSqlPreprocessor();
    /// The input stream that the preprocessor has seen.
    CharStream? _preprocessed;
    bool _reported = false;

    PlSqlLexerBase(CharStream input) : super(input)
    {
    }

    /// Values for conditional compilation, "debug:true, level:2"; to be set before the first token is read.
    void setPlsqlCcflags(String ccflags)
    {
        _preprocessor.setCcflags(ccflags);
    }

    @override
    void reset([bool resetInput = false])
    {
        _reported = false;
        super.reset(resetInput);
    }

    /// SQL*Plus commands and conditional compilation go before the first token is read.
    @override
    Token nextToken()
    {
        if (!identical(inputStream, _preprocessed)) {
            final text = inputStream.getText(Interval(0, inputStream.size - 1));
            final code = _preprocessor.process(text);
            if (code != text) {
                final oldLine = line;
                final oldColumn = charPositionInLine;
                inputStream = InputStream.fromString(code);
                line = oldLine;
                charPositionInLine = oldColumn;
            }
            _preprocessed = inputStream;
        }
        if (!_reported) {
            _reported = true;
            for (final problem in _preprocessor.getProblems()) {
                errorListenerDispatch.syntaxError(this, null, line + problem.line - 1, problem.column, problem.message, null);
            }
        }
        return super.nextToken();
    }

    bool IsQQuoteDelimiter()
    {
        final opening = inputStream.LA(tokenStartCharIndex + 2 - inputStream.index)!;
        final closing = inputStream.LA(-2)!;
        switch (opening) {
            case 91: return closing == 93;
            case 123: return closing == 125;
            case 60: return closing == 62;
            case 40: return closing == 41;
            default: return closing == opening;
        }
    }
}
