import org.antlr.v4.runtime.Parser;
import org.antlr.v4.runtime.TokenStream;

public abstract class TrapCParserBase extends Parser {
    protected TrapCParserBase(TokenStream input) {
        super(input);
    }

    protected void OutputSymbolTable() {}
    protected void LookupSymbol() {}
    protected void EnterDeclaration() {}
    protected void EnterScope() {}
    protected void ExitScope() {}

    protected boolean IsSomethingOfTypeName() { return true; }
    protected boolean IsCast() { return true; }
    protected boolean IsInitDeclaratorList() { return true; }
    protected boolean IsDeclarationSpecifier() { return true; }
    protected boolean IsNullStructDeclarationListExtension() { return false; }
    protected boolean IsTypeSpecifierQualifier() { return true; }
    protected boolean IsTypedefName() { return false; }
    protected boolean IsStatement() { return true; }
    protected boolean IsDeclaration() { return true; }
}
