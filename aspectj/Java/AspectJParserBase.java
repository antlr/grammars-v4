import org.antlr.v4.runtime.*;
import java.io.Writer;
import java.util.List;

public abstract class AspectJParserBase extends Parser {

    public AspectJParserBase(TokenStream input){
	super(input);
    }

    public boolean DoLastRecordComponent() {
	ParserRuleContext ctx = this.getContext();
	if (!(ctx instanceof AspectJParser.RecordComponentListContext)) {
	    return true; // or throw if this is an unexpected state
	}

	AspectJParser.RecordComponentListContext tctx = (AspectJParser.RecordComponentListContext) ctx;
	List<AspectJParser.RecordComponentContext> rcs = tctx.recordComponent();
	if (rcs.isEmpty()) return true;

	int count = rcs.size();
	for (int c = 0; c < count; ++c) {
	    AspectJParser.RecordComponentContext rc = rcs.get(c);
	    if (rc.ELLIPSIS() != null && c + 1 < count)
		return false;
	}
	return true;
    }

    public boolean IsNotIdentifierAssign()
    {
	var la = this._input.LA(1);
	    // If not identifier, return true because it can't be
	    // "identifier = ..."
	switch (la) {
	    case AspectJParser.IDENTIFIER:
	    case AspectJParser.MODULE:
	    case AspectJParser.OPEN:
	    case AspectJParser.REQUIRES:
	    case AspectJParser.EXPORTS:
	    case AspectJParser.OPENS:
	    case AspectJParser.TO:
	    case AspectJParser.USES:
	    case AspectJParser.PROVIDES:
	    case AspectJParser.WHEN:
	    case AspectJParser.WITH:
	    case AspectJParser.TRANSITIVE:
	    case AspectJParser.YIELD:
	    case AspectJParser.SEALED:
	    case AspectJParser.PERMITS:
	    case AspectJParser.RECORD:
	    case AspectJParser.VAR:
		break;
	    default:
		return true;
	}
	var la2 = this._input.LA(2);
	if (la2 != AspectJParser.ASSIGN) return true;
	return false;
    }
}
