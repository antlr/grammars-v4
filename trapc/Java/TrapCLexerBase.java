import org.antlr.v4.runtime.CharStream;
import org.antlr.v4.runtime.Lexer;

public abstract class TrapCLexerBase extends Lexer {
    // Referenced by the shared C-grammar ErrorListener.java (copied in
    // unmodified by the trash gen pipeline, which expects these static
    // fields on whatever LexerBase it's paired with). TrapC runs no
    // preprocessor, so they're simply never populated.
    public static String yo_java;
    public static String yo_output;

    protected TrapCLexerBase(CharStream input) {
        super(input);
    }
}
