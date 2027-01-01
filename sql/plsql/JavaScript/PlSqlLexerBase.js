import antlr4 from 'antlr4';
import JavaScriptLexer from './PlSqlLexer.js';
import PlSqlPreprocessor from './PlSqlPreprocessor.js';

export default class PlSqlLexerBase extends antlr4.Lexer {
  preprocessor = new PlSqlPreprocessor();
  /** The input stream that the preprocessor has seen. */
  preprocessed = null;
  reported = false;

  /** Values for conditional compilation, "debug:true, level:2"; to be set before the first token is read. */
  setPlsqlCcflags(ccflags) {
    this.preprocessor.setCcflags(ccflags);
  }

  reset() {
    this.reported = false;
    super.reset();
  }

  /** SQL*Plus commands and conditional compilation go before the first token is read. */
  nextToken() {
    if (this._input !== this.preprocessed) {
      const text = this._input.getText(0, this._input.size - 1);
      const code = this.preprocessor.process(text);
      if (code !== text) {
        const { line, column } = this;
        const input = new antlr4.CharStream(code, this._input.decodeToUnicodeCodePoints);
        input.name = this._input.name;
        this.inputStream = input;
        this.line = line;
        this.column = column;
      }
      this.preprocessed = this._input;
    }
    if (!this.reported) {
      this.reported = true;
      for (const problem of this.preprocessor.getProblems()) {
        this.getErrorListener().syntaxError(this, null, this.line + problem.line - 1, problem.column, problem.message, null);
      }
    }
    return super.nextToken();
  }

  IsQQuoteDelimiter() {
    const openingOffset = this._tokenStartCharIndex + 2 - this._input.index;
    let opening = this._input.LA(openingOffset);
    let closing = this._input.LA(-2);
    if (opening >= 0xD800 && opening <= 0xDBFF) {
      opening = (opening - 0xD800) * 0x400 + this._input.LA(openingOffset + 1) - 0xDC00 + 0x10000;
    }
    if (closing >= 0xDC00 && closing <= 0xDFFF) {
      closing = (this._input.LA(-3) - 0xD800) * 0x400 + closing - 0xDC00 + 0x10000;
    }
    switch (opening) {
      case 91: return closing == 93;
      case 123: return closing == 125;
      case 60: return closing == 62;
      case 40: return closing == 41;
      default: return closing == opening;
    }
  }
}
