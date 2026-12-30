import sys

from antlr4 import *

if "." in __name__:
    from .PlSqlPreprocessor import PlSqlPreprocessor
else:
    from PlSqlPreprocessor import PlSqlPreprocessor

class PlSqlLexerBase(Lexer):

    def __init__(self, input: InputStream, output=sys.stdout):
        super().__init__(input, output)
        self.preprocessor = PlSqlPreprocessor()
        # The input stream that the preprocessor has seen.
        self.preprocessed = None
        self.reported = False

    def setPlsqlCcflags(self, ccflags):
        """Values for conditional compilation, "debug:true, level:2"; to be set before the first token is read."""
        self.preprocessor.setCcflags(ccflags)

    def reset(self):
        self.reported = False
        super().reset()

    def nextToken(self):
        """SQL*Plus commands and conditional compilation go before the first token is read."""
        if self._input is not self.preprocessed:
            text = self._input.getText(0, self._input.size - 1)
            code = self.preprocessor.process(text)
            if code != text:
                line, column = self.line, self.column
                input = InputStream(code)
                input.name = self._input.name
                self.inputStream = input
                self.line, self.column = line, column
            self.preprocessed = self._input
        if not self.reported:
            self.reported = True
            for problem in self.preprocessor.getProblems():
                self.getErrorListenerDispatch().syntaxError(self, None, self.line + problem.line - 1, problem.column, problem.message, None)
        return super().nextToken()

    def IsQQuoteDelimiter(self):
        opening = self._input.LA(self._tokenStartCharIndex + 2 - self._input.index)
        closing = self._input.LA(-2)
        delimiters = {91: 93, 123: 125, 60: 62, 40: 41}
        return closing == delimiters.get(opening, opening)
