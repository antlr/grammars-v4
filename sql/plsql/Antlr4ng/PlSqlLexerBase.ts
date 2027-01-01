import { CommonToken, Lexer, CharStream, Token, CommonTokenStream } from "antlr4ng";
import { PlSqlPreprocessor } from "./PlSqlPreprocessor.js";

export abstract class PlSqlLexerBase extends Lexer {
  private readonly preprocessor = new PlSqlPreprocessor();
  /** The input stream that the preprocessor has seen. */
  private preprocessed: CharStream | null = null;
  private reported = false;

  /** Values for conditional compilation, "debug:true, level:2"; to be set before the first token is read. */
  setPlsqlCcflags(ccflags: string): void {
    this.preprocessor.setCcflags(ccflags);
  }

  override reset(seekBack?: boolean): void {
    this.reported = false;
    super.reset(seekBack);
  }

  /** SQL*Plus commands and conditional compilation go before the first token is read. */
  override nextToken(): Token {
    if (this.inputStream !== this.preprocessed) {
      const text = this.inputStream.getTextFromRange(0, this.inputStream.size - 1);
      const code = this.preprocessor.process(text);
      if (code !== text) {
        const { line, column } = this;
        const input = CharStream.fromString(code);
        input.name = this.inputStream.name;
        this.inputStream = input;
        this.line = line;
        this.column = column;
      }
      this.preprocessed = this.inputStream;
    }
    if (!this.reported) {
      this.reported = true;
      for (const problem of this.preprocessor.getProblems()) {
        this.errorListenerDispatch.syntaxError(this, null, this.line + problem.line - 1, problem.column, problem.message, null);
      }
    }
    return super.nextToken();
  }

  IsQQuoteDelimiter(): boolean {
    const opening = this.inputStream.LA(this.tokenStartCharIndex + 2 - this.inputStream.index);
    const closing = this.inputStream.LA(-2);
    switch (opening) {
      case 91: return closing == 93;
      case 123: return closing == 125;
      case 60: return closing == 62;
      case 40: return closing == 41;
      default: return closing == opening;
    }
  }

}
