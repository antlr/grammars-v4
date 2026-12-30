// A port of CSharp/CSharpParserBase.cs. Keep the two in step: change both, in the same way.
// The comments that explain each decision are in the C# version.

import org.antlr.v4.runtime.*;
import org.antlr.v4.runtime.tree.ParseTree;
import org.antlr.v4.runtime.tree.TerminalNode;
import java.util.HashSet;
import java.util.Set;

public abstract class CSharpParserBase extends Parser
{
    private static final String[] ALL_SEMANTIC_FUNCTIONS = {
        "IsLocalVariableDeclaration"
    };

    private final Set<String> noSemantics;

    protected CSharpParserBase(TokenStream input)
    {
        super(input);
        noSemantics = ParseNoSemantics(System.getProperty("sun.java.command", "").split("\\s+"));
    }

    private static Set<String> ParseNoSemantics(String[] args)
    {
        Set<String> result = new HashSet<>();
        for (String a : args)
        {
            if (a.toLowerCase().startsWith("--no-semantics"))
            {
                int eq = a.indexOf('=');
                if (eq == -1)
                {
                    for (String f : ALL_SEMANTIC_FUNCTIONS) result.add(f);
                }
                else
                {
                    for (String f : a.substring(eq + 1).split(","))
                        result.add(f.trim());
                }
            }
        }
        return result;
    }

    protected boolean IsRightArrow() { return AreAdjacent(); }
    protected boolean IsRightShift() { return AreAdjacent(); }
    protected boolean IsRightShiftAssignment() { return AreAdjacent(); }

    private boolean AreAdjacent()
    {
        Token first  = _input.LT(-2);
        Token second = _input.LT(-1);
        return first != null && second != null &&
               first.getTokenIndex() + 1 == second.getTokenIndex();
    }

    protected boolean AreAdjacent3()
    {
        Token first  = _input.LT(-3);
        Token second = _input.LT(-2);
        Token third  = _input.LT(-1);
        return first != null && second != null && third != null &&
               first.getTokenIndex() + 1 == second.getTokenIndex() && second.getTokenIndex() + 1 == third.getTokenIndex();
    }

    protected boolean IsLocalVariableDeclaration()
    {
        if (noSemantics.contains("IsLocalVariableDeclaration")) return true;
        if (!(_ctx instanceof CSharpParser.Local_variable_declarationContext)) return true;
        CSharpParser.Local_variable_declarationContext local_var_decl = (CSharpParser.Local_variable_declarationContext)_ctx;
        CSharpParser.Local_variable_typeContext local_variable_type = local_var_decl.local_variable_type();
        if (local_variable_type == null) return true;
        if (local_variable_type.getText().equals("var")) return false;
        return true;
    }

    // =========================================================================
    // Disambiguation by scanning tokens, after Roslyn's LanguageParser
    // (https://github.com/dotnet/roslyn, src/Compilers/CSharp/Portable/Parser/LanguageParser.cs, MIT License).
    // =========================================================================

    protected enum ScanTypeFlags
    {
        NotType,
        MustBeType,
        GenericTypeOrMethod,
        GenericTypeOrExpression,
        NonGenericTypeOrExpression,
        AliasQualifiedName,
        NullableType,
        PointerOrMultiplication,
        TupleType,
    }

    protected static final class Scanner
    {
        private final TokenStream _tokens;
        private int _k = 1;

        public Scanner(TokenStream tokens) { _tokens = tokens; }
        public Scanner(TokenStream tokens, int k) { _tokens = tokens; _k = k; }

        public int Kind() { return _tokens.LA(_k); }
        public int Peek(int n) { return _tokens.LA(_k + n); }
        public void Next() { _k = _k == -1 ? 1 : _k + 1; }
        public int GetPosition() { return _k; }
        public void SetPosition(int value) { _k = value; }
        public Token Token() { return _tokens.LT(_k); }
    }

    protected static boolean IsIdentifier(int kind)
    {
        switch (kind)
        {
            case CSharpLexer.IDENTIFIER: case CSharpLexer.ADD: case CSharpLexer.ALIAS: case CSharpLexer.ARGLIST:
            case CSharpLexer.ASCENDING: case CSharpLexer.ASYNC: case CSharpLexer.AWAIT: case CSharpLexer.BY:
            case CSharpLexer.DESCENDING: case CSharpLexer.DYNAMIC: case CSharpLexer.EQUALS: case CSharpLexer.FROM:
            case CSharpLexer.GET: case CSharpLexer.GROUP: case CSharpLexer.INTO: case CSharpLexer.JOIN:
            case CSharpLexer.LET: case CSharpLexer.NAMEOF: case CSharpLexer.ON: case CSharpLexer.ORDERBY:
            case CSharpLexer.PARTIAL: case CSharpLexer.REMOVE: case CSharpLexer.SELECT: case CSharpLexer.SET:
            case CSharpLexer.UNMANAGED: case CSharpLexer.VAR: case CSharpLexer.WHEN: case CSharpLexer.WHERE:
            case CSharpLexer.YIELD: case CSharpLexer.ALLOWS: case CSharpLexer.AND: case CSharpLexer.CLOSED:
            case CSharpLexer.EXTENSION: case CSharpLexer.FIELD: case CSharpLexer.FILE: case CSharpLexer.GLOBAL:
            case CSharpLexer.INIT: case CSharpLexer.MANAGED: case CSharpLexer.NOT: case CSharpLexer.NOTNULL:
            case CSharpLexer.OR: case CSharpLexer.RECORD: case CSharpLexer.REQUIRED: case CSharpLexer.SCOPED:
            case CSharpLexer.UNION: case CSharpLexer.WITH:
                return true;
            default:
                return false;
        }
    }

    private static boolean IsPredefinedType(int kind)
    {
        switch (kind)
        {
            case CSharpLexer.BOOL: case CSharpLexer.BYTE: case CSharpLexer.CHAR: case CSharpLexer.DECIMAL:
            case CSharpLexer.DOUBLE: case CSharpLexer.FLOAT: case CSharpLexer.INT: case CSharpLexer.LONG:
            case CSharpLexer.OBJECT: case CSharpLexer.SBYTE: case CSharpLexer.SHORT: case CSharpLexer.STRING:
            case CSharpLexer.UINT: case CSharpLexer.ULONG: case CSharpLexer.USHORT: case CSharpLexer.VOID:
                return true;
            default:
                return false;
        }
    }

    protected static ScanTypeFlags ScanType(Scanner s)
    {
        ScanTypeFlags result = ScanNonArrayType(s);
        if (result == ScanTypeFlags.NotType) return result;
        while (true)
        {
            switch (s.Kind())
            {
                case CSharpLexer.STAR:
                    s.Next();
                    if (result != ScanTypeFlags.MustBeType) result = ScanTypeFlags.PointerOrMultiplication;
                    continue;
                case CSharpLexer.INTERR:
                    if (!CanFollowNullableType(s.Peek(1))) return result;
                    s.Next();
                    result = ScanTypeFlags.NullableType;
                    continue;
                case CSharpLexer.OPEN_BRACKET:
                    int save = s.GetPosition();
                    s.Next();
                    while (s.Kind() == CSharpLexer.COMMA) s.Next();
                    if (s.Kind() != CSharpLexer.CLOSE_BRACKET) { s.SetPosition(save); return result; }
                    s.Next();
                    result = ScanTypeFlags.MustBeType;
                    continue;
            }
            return result;
        }
    }

    private static boolean CanFollowNullableType(int kind)
    {
        switch (kind)
        {
            case CSharpLexer.CLOSE_PARENS:
            case CSharpLexer.CLOSE_BRACKET:
            case CSharpLexer.COMMA:
            case CSharpLexer.GT:
            case CSharpLexer.OPEN_BRACKET:
            case CSharpLexer.STAR:
            case CSharpLexer.INTERR:
            case CSharpLexer.SEMICOLON:
            case CSharpLexer.ASSIGNMENT:
            case CSharpLexer.OPEN_BRACE:
            case CSharpLexer.CLOSE_BRACE:
            case Token.EOF:
                return true;
            default:
                return IsIdentifier(kind);
        }
    }

    private static ScanTypeFlags ScanNonArrayType(Scanner s)
    {
        int kind = s.Kind();
        if (kind == CSharpLexer.OPEN_PARENS) return ScanTupleType(s);
        if (IsPredefinedType(kind)) { s.Next(); return ScanTypeFlags.MustBeType; }
        if (kind == CSharpLexer.DELEGATE && s.Peek(1) == CSharpLexer.STAR) return ScanFunctionPointerType(s);
        if (!IsIdentifier(kind)) return ScanTypeFlags.NotType;

        ScanTypeFlags result;
        if (s.Peek(1) == CSharpLexer.DOUBLE_COLON)
        {
            s.Next();
            s.Next();
            if (!IsIdentifier(s.Kind())) return ScanTypeFlags.NotType;
            result = ScanNamePart(s);
            if (result == ScanTypeFlags.NotType) return result;
            if (result == ScanTypeFlags.NonGenericTypeOrExpression) result = ScanTypeFlags.AliasQualifiedName;
        }
        else
        {
            result = ScanNamePart(s);
            if (result == ScanTypeFlags.NotType) return result;
        }
        while (s.Kind() == CSharpLexer.DOT && IsIdentifier(s.Peek(1)))
        {
            s.Next();
            ScanTypeFlags part = ScanNamePart(s);
            if (part == ScanTypeFlags.NotType) return part;
            if (part != ScanTypeFlags.NonGenericTypeOrExpression) result = part;
            else if (result == ScanTypeFlags.AliasQualifiedName) result = ScanTypeFlags.AliasQualifiedName;
        }
        return result;
    }

    private static ScanTypeFlags ScanNamePart(Scanner s)
    {
        s.Next();
        if (s.Kind() != CSharpLexer.LT) return ScanTypeFlags.NonGenericTypeOrExpression;
        int save = s.GetPosition();
        ScanTypeFlags args = ScanTypeArgumentList(s);
        if (args == ScanTypeFlags.NotType) { s.SetPosition(save); return ScanTypeFlags.NonGenericTypeOrExpression; }
        return args;
    }

    private static ScanTypeFlags ScanTypeArgumentList(Scanner s)
    {
        s.Next();
        if (s.Kind() == CSharpLexer.GT || s.Kind() == CSharpLexer.COMMA)
        {
            while (s.Kind() == CSharpLexer.COMMA) s.Next();
            if (s.Kind() != CSharpLexer.GT) return ScanTypeFlags.NotType;
            s.Next();
            return ScanTypeFlags.GenericTypeOrMethod;
        }
        ScanTypeFlags result = ScanTypeFlags.GenericTypeOrExpression;
        while (true)
        {
            ScanTypeFlags arg = ScanType(s);
            if (arg == ScanTypeFlags.NotType) return arg;
            if (arg == ScanTypeFlags.MustBeType || arg == ScanTypeFlags.NullableType || arg == ScanTypeFlags.AliasQualifiedName
                || arg == ScanTypeFlags.GenericTypeOrMethod || arg == ScanTypeFlags.TupleType || arg == ScanTypeFlags.PointerOrMultiplication)
                result = ScanTypeFlags.GenericTypeOrMethod;
            if (s.Kind() == CSharpLexer.COMMA) { s.Next(); continue; }
            if (s.Kind() == CSharpLexer.GT) { s.Next(); return result; }
            return ScanTypeFlags.NotType;
        }
    }

    private static ScanTypeFlags ScanTupleType(Scanner s)
    {
        s.Next();
        int elements = 0;
        while (true)
        {
            if (ScanType(s) == ScanTypeFlags.NotType) return ScanTypeFlags.NotType;
            if (IsIdentifier(s.Kind())) s.Next();
            elements++;
            if (s.Kind() == CSharpLexer.COMMA) { s.Next(); continue; }
            if (s.Kind() != CSharpLexer.CLOSE_PARENS || elements < 2) return ScanTypeFlags.NotType;
            s.Next();
            return ScanTypeFlags.TupleType;
        }
    }

    private static ScanTypeFlags ScanFunctionPointerType(Scanner s)
    {
        s.Next();
        s.Next();
        if (s.Kind() == CSharpLexer.MANAGED) s.Next();
        else if (s.Kind() == CSharpLexer.UNMANAGED)
        {
            s.Next();
            if (s.Kind() == CSharpLexer.OPEN_BRACKET)
            {
                s.Next();
                while (IsIdentifier(s.Kind()) || s.Kind() == CSharpLexer.COMMA) s.Next();
                if (s.Kind() != CSharpLexer.CLOSE_BRACKET) return ScanTypeFlags.NotType;
                s.Next();
            }
        }
        if (s.Kind() != CSharpLexer.LT) return ScanTypeFlags.NotType;
        s.Next();
        while (true)
        {
            while (s.Kind() == CSharpLexer.REF || s.Kind() == CSharpLexer.IN || s.Kind() == CSharpLexer.OUT || s.Kind() == CSharpLexer.READONLY) s.Next();
            if (ScanType(s) == ScanTypeFlags.NotType) return ScanTypeFlags.NotType;
            if (s.Kind() == CSharpLexer.COMMA) { s.Next(); continue; }
            if (s.Kind() != CSharpLexer.GT) return ScanTypeFlags.NotType;
            s.Next();
            return ScanTypeFlags.MustBeType;
        }
    }

    protected boolean IsCastExpression() { return ScanCast(new Scanner(_input)); }

    protected boolean IsNotCast() { return !ScanCast(new Scanner(_input, -1)); }

    protected boolean IsNotCastExpression() { return !ScanCast(new Scanner(_input)); }

    private boolean ScanCast(Scanner s)
    {
        if (s.Kind() != CSharpLexer.OPEN_PARENS) return false;
        s.Next();
        ScanTypeFlags type = ScanType(s);
        if (type == ScanTypeFlags.NotType || s.Kind() != CSharpLexer.CLOSE_PARENS) return false;
        s.Next();
        switch (type)
        {
            case MustBeType:
            case PointerOrMultiplication:
            case NullableType:
            case AliasQualifiedName:
                return true;
            default:
                if (s.Kind() == CSharpLexer.OPEN_BRACKET) return type != ScanTypeFlags.NonGenericTypeOrExpression;
                return CanFollowCast(s.Kind());
        }
    }

    private static boolean CanFollowCast(int kind)
    {
        switch (kind)
        {
            case CSharpLexer.AS:
            case CSharpLexer.IS:
            case CSharpLexer.SEMICOLON:
            case CSharpLexer.CLOSE_PARENS:
            case CSharpLexer.CLOSE_BRACKET:
            case CSharpLexer.OPEN_BRACE:
            case CSharpLexer.CLOSE_BRACE:
            case CSharpLexer.COMMA:
            case CSharpLexer.ASSIGNMENT:
            case CSharpLexer.OP_ADD_ASSIGNMENT:
            case CSharpLexer.OP_SUB_ASSIGNMENT:
            case CSharpLexer.OP_MULT_ASSIGNMENT:
            case CSharpLexer.OP_DIV_ASSIGNMENT:
            case CSharpLexer.OP_MOD_ASSIGNMENT:
            case CSharpLexer.OP_AND_ASSIGNMENT:
            case CSharpLexer.OP_OR_ASSIGNMENT:
            case CSharpLexer.OP_XOR_ASSIGNMENT:
            case CSharpLexer.OP_LEFT_SHIFT_ASSIGNMENT:
            case CSharpLexer.OP_COALESCING_ASSIGNMENT:
            case CSharpLexer.INTERR:
            case CSharpLexer.COLON:
            case CSharpLexer.OP_OR:
            case CSharpLexer.OP_AND:
            case CSharpLexer.BITWISE_OR:
            case CSharpLexer.CARET:
            case CSharpLexer.AMP:
            case CSharpLexer.OP_EQ:
            case CSharpLexer.OP_NE:
            case CSharpLexer.LT:
            case CSharpLexer.OP_LE:
            case CSharpLexer.GT:
            case CSharpLexer.OP_GE:
            case CSharpLexer.OP_LEFT_SHIFT:
            case CSharpLexer.PLUS:
            case CSharpLexer.MINUS:
            case CSharpLexer.STAR:
            case CSharpLexer.DIV:
            case CSharpLexer.PERCENT:
            case CSharpLexer.OP_INC:
            case CSharpLexer.OP_DEC:
            case CSharpLexer.OPEN_BRACKET:
            case CSharpLexer.DOT:
            case CSharpLexer.OP_PTR:
            case CSharpLexer.OP_COALESCING:
            case CSharpLexer.SWITCH:
            case CSharpLexer.OP_RANGE:
            case Token.EOF:
                return false;
            default:
                return true;
        }
    }

    protected boolean IsTypeArgumentList()
    {
        Scanner s = new Scanner(_input);
        if (s.Kind() != CSharpLexer.LT) return false;
        ScanTypeFlags args = ScanTypeArgumentList(s);
        if (args == ScanTypeFlags.NotType) return false;
        if (args == ScanTypeFlags.GenericTypeOrMethod) return true;
        switch (s.Kind())
        {
            case CSharpLexer.OPEN_PARENS:
            case CSharpLexer.CLOSE_PARENS:
            case CSharpLexer.CLOSE_BRACKET:
            case CSharpLexer.CLOSE_BRACE:
            case CSharpLexer.COLON:
            case CSharpLexer.SEMICOLON:
            case CSharpLexer.COMMA:
            case CSharpLexer.DOT:
            case CSharpLexer.INTERR:
            case CSharpLexer.OP_EQ:
            case CSharpLexer.OP_NE:
            case CSharpLexer.BITWISE_OR:
            case CSharpLexer.CARET:
            case CSharpLexer.OP_AND:
            case CSharpLexer.OP_OR:
            case CSharpLexer.AMP:
            case CSharpLexer.OPEN_BRACKET:
            case Token.EOF:
                return true;
            default:
                return false;
        }
    }

    protected boolean IsTypeDeclarationStart()
    {
        Scanner s = new Scanner(_input);
        while (s.Kind() == CSharpLexer.OPEN_BRACKET)
        {
            if (!SkipBalanced(s)) return false;
        }
        while (IsTypeModifier(s.Kind(), s.Peek(1))) s.Next();
        switch (s.Kind())
        {
            case CSharpLexer.CLASS:
            case CSharpLexer.STRUCT:
            case CSharpLexer.INTERFACE:
            case CSharpLexer.ENUM:
            case CSharpLexer.NAMESPACE:
                return true;
            case CSharpLexer.DELEGATE:
                return s.Peek(1) != CSharpLexer.OPEN_PARENS && s.Peek(1) != CSharpLexer.OPEN_BRACE && s.Peek(1) != CSharpLexer.STAR;
            case CSharpLexer.RECORD:
                return IsIdentifier(s.Peek(1)) || s.Peek(1) == CSharpLexer.CLASS || s.Peek(1) == CSharpLexer.STRUCT;
            case CSharpLexer.UNION:
                return IsIdentifier(s.Peek(1));
            default:
                return false;
        }
    }

    private static boolean IsTypeModifier(int kind, int next)
    {
        switch (kind)
        {
            case CSharpLexer.NEW:
            case CSharpLexer.PUBLIC:
            case CSharpLexer.PROTECTED:
            case CSharpLexer.INTERNAL:
            case CSharpLexer.PRIVATE:
            case CSharpLexer.READONLY:
            case CSharpLexer.SEALED:
            case CSharpLexer.ABSTRACT:
            case CSharpLexer.STATIC:
            case CSharpLexer.UNSAFE:
            case CSharpLexer.REF:
                return true;
            case CSharpLexer.PARTIAL:
            case CSharpLexer.FILE:
            case CSharpLexer.CLOSED:
                return !IsIdentifierOnly(next) || next == CSharpLexer.RECORD;
            default:
                return false;
        }
    }

    private static boolean IsIdentifierOnly(int kind)
    {
        return IsIdentifier(kind) || kind == CSharpLexer.ASSIGNMENT || kind == CSharpLexer.DOT || kind == CSharpLexer.OPEN_PARENS
            || kind == CSharpLexer.SEMICOLON || kind == CSharpLexer.OPEN_BRACKET || kind == CSharpLexer.LT;
    }

    private static boolean SkipBalanced(Scanner s)
    {
        int depth = 0;
        do
        {
            switch (s.Kind())
            {
                case CSharpLexer.OPEN_BRACKET:
                case CSharpLexer.OPEN_PARENS:
                case CSharpLexer.OPEN_BRACE:
                    depth++;
                    break;
                case CSharpLexer.CLOSE_BRACKET:
                case CSharpLexer.CLOSE_PARENS:
                case CSharpLexer.CLOSE_BRACE:
                    depth--;
                    break;
                case Token.EOF:
                    return false;
            }
            s.Next();
        } while (depth > 0);
        return true;
    }

    protected boolean IsPatternDesignation() { return IsDesignationStart(_input.LA(1), _input.LA(2)); }

    private static boolean IsDesignationStart(int kind, int next)
    {
        if (kind == CSharpLexer.OPEN_PARENS) return true;
        if (!IsIdentifier(kind)) return false;
        if (kind != CSharpLexer.AND && kind != CSharpLexer.OR && kind != CSharpLexer.WHEN) return true;
        switch (next)
        {
            case CSharpLexer.CLOSE_PARENS:
            case CSharpLexer.CLOSE_BRACKET:
            case CSharpLexer.CLOSE_BRACE:
            case CSharpLexer.COMMA:
            case CSharpLexer.SEMICOLON:
            case CSharpLexer.COLON:
            case CSharpLexer.ASSIGNMENT:
            case CSharpLexer.INTERR:
            case CSharpLexer.OP_AND:
            case CSharpLexer.OP_OR:
            case CSharpLexer.OP_EQ:
            case CSharpLexer.OP_NE:
            case CSharpLexer.AMP:
            case CSharpLexer.BITWISE_OR:
            case CSharpLexer.CARET:
            case CSharpLexer.OP_COALESCING:
            case Token.EOF:
                return true;
            default:
                return false;
        }
    }

    protected boolean IsAwaitIdentifier()
    {
        for (RuleContext ctx = _ctx; ctx != null; ctx = ctx.parent)
        {
            switch (ctx.getRuleIndex())
            {
                case CSharpParser.RULE_global_statement:
                    return false;
                case CSharpParser.RULE_lambda_expression:
                    if (HasToken((ParserRuleContext)ctx, CSharpLexer.ASYNC)) return false;
                    break;
                case CSharpParser.RULE_primary_expression_start:
                    ParserRuleContext p = (ParserRuleContext)ctx;
                    if (HasToken(p, CSharpLexer.DELEGATE) && HasToken(p, CSharpLexer.ASYNC)) return false;
                    break;
                case CSharpParser.RULE_local_function_header:
                case CSharpParser.RULE_local_function_declaration:
                case CSharpParser.RULE_type_declaration:
                case CSharpParser.RULE_class_member_declaration:
                case CSharpParser.RULE_struct_member_declaration:
                case CSharpParser.RULE_interface_member_declaration:
                    return !HasModifier((ParserRuleContext)ctx, CSharpLexer.ASYNC);
            }
        }
        return true;
    }

    private static boolean HasToken(ParserRuleContext ctx, int type)
    {
        if (ctx.children == null) return false;
        for (ParseTree c : ctx.children)
            if (c instanceof TerminalNode && ((TerminalNode)c).getSymbol().getType() == type) return true;
        return false;
    }

    private static boolean HasModifier(ParserRuleContext ctx, int type)
    {
        if (ctx.children == null) return false;
        for (ParseTree c : ctx.children)
        {
            if (c instanceof TerminalNode && ((TerminalNode)c).getSymbol().getType() == type) return true;
            if (c instanceof ParserRuleContext)
            {
                ParserRuleContext r = (ParserRuleContext)c;
                int index = r.getRuleIndex();
                if ((index == CSharpParser.RULE_all_member_modifiers
                    || index == CSharpParser.RULE_all_member_modifier
                    || index == CSharpParser.RULE_local_function_modifiers
                    || index == CSharpParser.RULE_local_function_header) && HasModifier(r, type)) return true;
            }
        }
        return false;
    }

    protected boolean IsNotLessThan() { return _input.LA(1) != CSharpLexer.LT; }

    protected boolean IsDefaultLiteral() { return _input.LA(2) != CSharpLexer.OPEN_PARENS; }

    protected boolean IsNotNegatedPattern() { return _input.LA(1) != CSharpLexer.NOT; }

    protected boolean IsPredefinedTypeAccess() { return _input.LA(2) == CSharpLexer.DOT; }

    protected boolean IsNotLocalDeclaration()
    {
        Scanner s = new Scanner(_input);
        if (s.Kind() == CSharpLexer.AWAIT) return true;
        if (ScanType(s) == ScanTypeFlags.NotType || !IsIdentifier(s.Kind())) return true;
        int next = s.Peek(1);
        return next != CSharpLexer.ASSIGNMENT && next != CSharpLexer.SEMICOLON && next != CSharpLexer.COMMA;
    }

    protected boolean IsNotElse() { return _input.LA(1) != CSharpLexer.ELSE; }

    protected boolean IsNotVar()
    {
        if (_input.LA(1) != CSharpLexer.VAR) return true;
        int next = _input.LA(2);
        return !IsIdentifier(next) && next != CSharpLexer.OPEN_PARENS;
    }

    protected boolean IsAfterCoalescing() { return _input.LA(-1) == CSharpLexer.OP_COALESCING; }

    protected boolean IsNotGlobalAttribute()
    {
        if (_input.LA(1) != CSharpLexer.OPEN_BRACKET || _input.LA(3) != CSharpLexer.COLON) return true;
        String target = _input.LT(2).getText();
        return !target.equals("assembly") && !target.equals("module");
    }

    protected boolean IsNotRangeOperand()
    {
        switch (_input.LA(1))
        {
            case CSharpLexer.CARET:
            case CSharpLexer.PLUS:
            case CSharpLexer.MINUS:
            case CSharpLexer.STAR:
            case CSharpLexer.AMP:
                return false;
            default:
                return true;
        }
    }

    protected boolean IsNotSpreadOrWith()
    {
        int kind = _input.LA(1);
        return kind != CSharpLexer.OP_RANGE && (kind != CSharpLexer.WITH || _input.LA(2) != CSharpLexer.OPEN_PARENS);
    }

    protected boolean IsNotContextualModifier()
    {
        int kind = _input.LA(1);
        return kind != CSharpLexer.ASYNC && kind != CSharpLexer.PARTIAL;
    }

    protected boolean IsConstantPattern()
    {
        Scanner s = new Scanner(_input);
        if (s.Kind() == CSharpLexer.NAMEOF && s.Peek(1) == CSharpLexer.OPEN_PARENS) return true;
        if (s.Kind() == CSharpLexer.OPEN_BRACKET || !IsNotVar()) return false;
        if (s.Kind() == CSharpLexer.OPEN_PARENS)
        {
            if (!SkipBalanced(s)) return true;
        }
        else
        {
            if (ScanType(s) == ScanTypeFlags.NotType) return true;
            if (s.Kind() == CSharpLexer.OPEN_PARENS && !SkipBalanced(s)) return true;
        }
        return !EndsPattern(s.Kind());
    }

    private static boolean EndsPattern(int kind)
    {
        switch (kind)
        {
            case CSharpLexer.CLOSE_PARENS:
            case CSharpLexer.CLOSE_BRACKET:
            case CSharpLexer.CLOSE_BRACE:
            case CSharpLexer.COMMA:
            case CSharpLexer.SEMICOLON:
            case CSharpLexer.COLON:
            case CSharpLexer.ASSIGNMENT:
            case CSharpLexer.WHEN:
            case CSharpLexer.AND:
            case CSharpLexer.OR:
            case Token.EOF:
                return true;
            default:
                return false;
        }
    }

    protected boolean IsTypeInPattern()
    {
        int kind = _input.LA(1);
        if (kind == CSharpLexer.NOT || kind == CSharpLexer.OPEN_PARENS) return false;
        if (kind == CSharpLexer.NAMEOF && _input.LA(2) == CSharpLexer.OPEN_PARENS) return false;
        return IsNotVar();
    }

    protected boolean IsImplicitObjectCreation()
    {
        Scanner s = new Scanner(_input);
        if (s.Kind() != CSharpLexer.OPEN_PARENS) return false;
        if (ScanTupleType(s) == ScanTypeFlags.NotType) return true;
        int kind = s.Kind();
        return kind != CSharpLexer.INTERR && kind != CSharpLexer.OPEN_BRACKET && kind != CSharpLexer.OPEN_PARENS;
    }

    protected boolean IsDeconstructionDeclaration()
    {
        int kind = _input.LA(1);
        if (kind != CSharpLexer.VAR && !IsPredefinedType(kind)) return false;
        Scanner s = new Scanner(_input, 2);
        if (s.Kind() != CSharpLexer.OPEN_PARENS || !ScanDesignation(s, true)) return false;
        return s.Kind() == CSharpLexer.ASSIGNMENT || s.Kind() == CSharpLexer.IN;
    }

    protected boolean IsOutDeclaration()
    {
        Scanner s = new Scanner(_input);
        return ScanType(s) != ScanTypeFlags.NotType && IsIdentifier(s.Kind());
    }

    protected boolean IsDeclarationInTuple()
    {
        Scanner s = new Scanner(_input);
        int first = s.Kind();
        if (first == CSharpLexer.AWAIT || ScanType(s) == ScanTypeFlags.NotType) return false;
        boolean permitTuple = s.GetPosition() == 2 && (first == CSharpLexer.VAR || IsPredefinedType(first));
        if (!ScanDesignation(s, permitTuple)) return false;
        return s.Kind() == CSharpLexer.COMMA || s.Kind() == CSharpLexer.CLOSE_PARENS;
    }

    private static boolean ScanDesignation(Scanner s, boolean permitTuple)
    {
        if (IsIdentifier(s.Kind())) { s.Next(); return true; }
        if (s.Kind() != CSharpLexer.OPEN_PARENS || !permitTuple) return false;
        boolean sawComma = false;
        while (true)
        {
            s.Next();
            if (!ScanDesignation(s, true)) return false;
            if (s.Kind() == CSharpLexer.COMMA) { sawComma = true; continue; }
            if (s.Kind() != CSharpLexer.CLOSE_PARENS) return false;
            s.Next();
            return sawComma;
        }
    }

    protected boolean IsNotParenthesizedPattern()
    {
        Scanner s = new Scanner(_input);
        if (s.Kind() != CSharpLexer.OPEN_PARENS) return true;
        if (s.Peek(1) == CSharpLexer.CLOSE_PARENS) return true;
        if (IsIdentifier(s.Peek(1)) && s.Peek(2) == CSharpLexer.COLON) return true;
        int depth = 0;
        do
        {
            switch (s.Kind())
            {
                case CSharpLexer.OPEN_BRACKET:
                case CSharpLexer.OPEN_PARENS:
                case CSharpLexer.OPEN_BRACE:
                    depth++;
                    break;
                case CSharpLexer.CLOSE_BRACKET:
                case CSharpLexer.CLOSE_PARENS:
                case CSharpLexer.CLOSE_BRACE:
                    depth--;
                    break;
                case CSharpLexer.COMMA:
                    if (depth == 1) return true;
                    break;
                case Token.EOF:
                    return true;
            }
            s.Next();
        } while (depth > 0);
        return s.Kind() == CSharpLexer.OPEN_BRACE || IsDesignationStart(s.Kind(), s.Peek(1));
    }

    protected boolean IsNotArrayCreationRank()
    {
        if (!(_ctx instanceof CSharpParser.Type_Context)
            || !(_ctx.getParent() instanceof CSharpParser.Primary_expression_startContext)
            || ((ParserRuleContext)_ctx.getParent()).getStart().getType() != CSharpLexer.NEW)
            return true;
        Scanner s = new Scanner(_input);
        while (s.Kind() == CSharpLexer.OPEN_BRACKET)
        {
            s.Next();
            while (s.Kind() == CSharpLexer.COMMA) s.Next();
            if (s.Kind() != CSharpLexer.CLOSE_BRACKET) return true;
            s.Next();
        }
        return s.Kind() != CSharpLexer.OPEN_BRACE;
    }
}
