using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using Antlr4.Runtime;
using Antlr4.Runtime.Tree;

public abstract class CSharpParserBase : Parser
{
    private static readonly string[] ALL_SEMANTIC_FUNCTIONS = {
        "IsLocalVariableDeclaration"
    };

    private readonly HashSet<string> _noSemantics;

    protected CSharpParserBase(ITokenStream input)
        : base(input)
    {
        _noSemantics = ParseNoSemantics(Environment.GetCommandLineArgs());
    }

    protected CSharpParserBase(ITokenStream input, TextWriter output, TextWriter errorOutput)
        : base(input, output, errorOutput)
    {
        _noSemantics = ParseNoSemantics(Environment.GetCommandLineArgs());
    }

    private static HashSet<string> ParseNoSemantics(string[] args)
    {
        var result = new HashSet<string>();
        foreach (var a in args)
        {
            if (a.StartsWith("--no-semantics", StringComparison.OrdinalIgnoreCase))
            {
                int eq = a.IndexOf('=');
                if (eq == -1)
                {
                    foreach (var f in ALL_SEMANTIC_FUNCTIONS) result.Add(f);
                }
                else
                {
                    foreach (var f in a.Substring(eq + 1).Split(','))
                        result.Add(f.Trim());
                }
            }
        }
        return result;
    }

    protected bool IsRightArrow() => AreAdjacent();
    protected bool IsRightShift() => AreAdjacent();
    protected bool IsRightShiftAssignment() => AreAdjacent();

    private bool AreAdjacent()
    {
        var first  = this.TokenStream.LT(-2);
        var second = this.TokenStream.LT(-1);
        return first != null && second != null &&
               first.TokenIndex + 1 == second.TokenIndex;
    }

    // The last three tokens with nothing between them: '>' '>' '>' is >>>.
    protected bool AreAdjacent3()
    {
        var first  = this.TokenStream.LT(-3);
        var second = this.TokenStream.LT(-2);
        var third  = this.TokenStream.LT(-1);
        return first != null && second != null && third != null &&
               first.TokenIndex + 1 == second.TokenIndex && second.TokenIndex + 1 == third.TokenIndex;
    }

    protected bool IsLocalVariableDeclaration()
    {
        if (_noSemantics.Contains("IsLocalVariableDeclaration")) return true;
        var local_var_decl = this.Context as CSharpParser.Local_variable_declarationContext;
        if (local_var_decl == null) return true;
        var local_variable_type = local_var_decl.local_variable_type();
        if (local_variable_type == null) return true;
        if (local_variable_type.GetText() == "var") return false;
        return true;
    }

    // =========================================================================
    // Disambiguation by scanning tokens, after Roslyn's LanguageParser
    // (https://github.com/dotnet/roslyn, src/Compilers/CSharp/Portable/Parser/LanguageParser.cs, MIT License).
    //
    // ANTLR uses a semantic predicate in prediction only when the predicate is at the
    // left edge of the decision being predicted, so each predicate below sits at the
    // start of the alternative it guards. The predicates only look at tokens (LT/LA);
    // they never build a parser, use the parse context or catch exceptions, so that
    // prediction stays fast and the result does not depend on where prediction started.
    // =========================================================================

    protected enum ScanTypeFlags
    {
        NotType,
        MustBeType,                 // int, int[], A::B, delegate*<...>
        GenericTypeOrMethod,        // A<B> where the type argument list can only be types
        GenericTypeOrExpression,    // A<B> that could also be a comparison
        NonGenericTypeOrExpression, // A or A.B
        AliasQualifiedName,         // A::B
        NullableType,               // A?
        PointerOrMultiplication,    // A*
        TupleType,                  // (A, B)
    }

    // A forward scanner over the parser's tokens (default channel), starting at LT(1).
    protected sealed class Scanner
    {
        private readonly ITokenStream _tokens;
        private int _k = 1;

        public Scanner(ITokenStream tokens) { _tokens = tokens; }
        // Starting at LT(k); k = -1 is the token just matched. LT(0) does not exist, so -1 is followed by 1.
        public Scanner(ITokenStream tokens, int k) { _tokens = tokens; _k = k; }

        public int Kind => _tokens.LA(_k);
        public int Peek(int n) => _tokens.LA(_k + n);
        public void Next() => _k = _k == -1 ? 1 : _k + 1;
        public int Position { get => _k; set => _k = value; }
        public IToken Token => _tokens.LT(_k);
    }

    // The tokens the parser rule 'identifier' accepts. A switch rather than a static set, so that the
    // ports need no static initialization that refers to the generated lexer.
    protected static bool IsIdentifier(int kind)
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

    private static bool IsPredefinedType(int kind)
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

    // Roslyn: ScanType. Moves the scanner past a type and tells what kind of type it could be.
    protected static ScanTypeFlags ScanType(Scanner s)
    {
        var result = ScanNonArrayType(s);
        if (result == ScanTypeFlags.NotType) return result;
        while (true)
        {
            switch (s.Kind)
            {
                case CSharpLexer.STAR:
                    s.Next();
                    if (result != ScanTypeFlags.MustBeType) result = ScanTypeFlags.PointerOrMultiplication;
                    continue;
                case CSharpLexer.INTERR:
                    // A? is a nullable type unless the '?' starts a conditional expression (A ? b : c).
                    if (!CanFollowNullableType(s.Peek(1))) return result;
                    s.Next();
                    result = ScanTypeFlags.NullableType;
                    continue;
                case CSharpLexer.OPEN_BRACKET:
                    // Only a rank specifier: [] or [,,]. A[1] is an element access.
                    int save = s.Position;
                    s.Next();
                    while (s.Kind == CSharpLexer.COMMA) s.Next();
                    if (s.Kind != CSharpLexer.CLOSE_BRACKET) { s.Position = save; return result; }
                    s.Next();
                    result = ScanTypeFlags.MustBeType;
                    continue;
            }
            return result;
        }
    }

    // After 'A?', whether the '?' makes a nullable type. Roslyn decides this with the
    // tokens that can follow a type in the places a type is scanned.
    private static bool CanFollowNullableType(int kind)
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
            case TokenConstants.EOF:
                return true;
            default:
                return IsIdentifier(kind);
        }
    }

    private static ScanTypeFlags ScanNonArrayType(Scanner s)
    {
        int kind = s.Kind;
        if (kind == CSharpLexer.OPEN_PARENS) return ScanTupleType(s);
        if (IsPredefinedType(kind)) { s.Next(); return ScanTypeFlags.MustBeType; }
        if (kind == CSharpLexer.DELEGATE && s.Peek(1) == CSharpLexer.STAR) return ScanFunctionPointerType(s);
        if (!IsIdentifier(kind)) return ScanTypeFlags.NotType;

        ScanTypeFlags result;
        if (s.Peek(1) == CSharpLexer.DOUBLE_COLON)
        {
            s.Next();
            s.Next();
            if (!IsIdentifier(s.Kind)) return ScanTypeFlags.NotType;
            result = ScanNamePart(s);
            if (result == ScanTypeFlags.NotType) return result;
            if (result == ScanTypeFlags.NonGenericTypeOrExpression) result = ScanTypeFlags.AliasQualifiedName;
        }
        else
        {
            result = ScanNamePart(s);
            if (result == ScanTypeFlags.NotType) return result;
        }
        while (s.Kind == CSharpLexer.DOT && IsIdentifier(s.Peek(1)))
        {
            s.Next();
            var part = ScanNamePart(s);
            if (part == ScanTypeFlags.NotType) return part;
            // A qualified name is a type or an expression; a generic part keeps the stronger result.
            if (part != ScanTypeFlags.NonGenericTypeOrExpression) result = part;
            else if (result == ScanTypeFlags.AliasQualifiedName) result = ScanTypeFlags.AliasQualifiedName;
        }
        return result;
    }

    // identifier type_argument_list?
    private static ScanTypeFlags ScanNamePart(Scanner s)
    {
        s.Next();
        if (s.Kind != CSharpLexer.LT) return ScanTypeFlags.NonGenericTypeOrExpression;
        int save = s.Position;
        var args = ScanTypeArgumentList(s);
        if (args == ScanTypeFlags.NotType) { s.Position = save; return ScanTypeFlags.NonGenericTypeOrExpression; }
        return args;
    }

    // '<' type (',' type)* '>' or an unbound list '<' ','* '>'.
    // Returns GenericTypeOrMethod when an argument can only be a type, GenericTypeOrExpression otherwise.
    private static ScanTypeFlags ScanTypeArgumentList(Scanner s)
    {
        s.Next(); // '<'
        if (s.Kind == CSharpLexer.GT || s.Kind == CSharpLexer.COMMA)
        {
            while (s.Kind == CSharpLexer.COMMA) s.Next();
            if (s.Kind != CSharpLexer.GT) return ScanTypeFlags.NotType;
            s.Next();
            return ScanTypeFlags.GenericTypeOrMethod;
        }
        var result = ScanTypeFlags.GenericTypeOrExpression;
        while (true)
        {
            var arg = ScanType(s);
            if (arg == ScanTypeFlags.NotType) return arg;
            if (arg == ScanTypeFlags.MustBeType || arg == ScanTypeFlags.NullableType || arg == ScanTypeFlags.AliasQualifiedName
                || arg == ScanTypeFlags.GenericTypeOrMethod || arg == ScanTypeFlags.TupleType || arg == ScanTypeFlags.PointerOrMultiplication)
                result = ScanTypeFlags.GenericTypeOrMethod;
            if (s.Kind == CSharpLexer.COMMA) { s.Next(); continue; }
            if (s.Kind == CSharpLexer.GT) { s.Next(); return result; }
            return ScanTypeFlags.NotType;
        }
    }

    // '(' type identifier? (',' type identifier?)+ ')'
    private static ScanTypeFlags ScanTupleType(Scanner s)
    {
        s.Next();
        int elements = 0;
        while (true)
        {
            if (ScanType(s) == ScanTypeFlags.NotType) return ScanTypeFlags.NotType;
            if (IsIdentifier(s.Kind)) s.Next();
            elements++;
            if (s.Kind == CSharpLexer.COMMA) { s.Next(); continue; }
            if (s.Kind != CSharpLexer.CLOSE_PARENS || elements < 2) return ScanTypeFlags.NotType;
            s.Next();
            return ScanTypeFlags.TupleType;
        }
    }

    // delegate* (managed | unmanaged ('[' identifier (',' identifier)* ']')?)? '<' type (',' type)* '>'
    private static ScanTypeFlags ScanFunctionPointerType(Scanner s)
    {
        s.Next();
        s.Next();
        if (s.Kind == CSharpLexer.MANAGED) s.Next();
        else if (s.Kind == CSharpLexer.UNMANAGED)
        {
            s.Next();
            if (s.Kind == CSharpLexer.OPEN_BRACKET)
            {
                s.Next();
                while (IsIdentifier(s.Kind) || s.Kind == CSharpLexer.COMMA) s.Next();
                if (s.Kind != CSharpLexer.CLOSE_BRACKET) return ScanTypeFlags.NotType;
                s.Next();
            }
        }
        if (s.Kind != CSharpLexer.LT) return ScanTypeFlags.NotType;
        s.Next();
        while (true)
        {
            while (s.Kind == CSharpLexer.REF || s.Kind == CSharpLexer.IN || s.Kind == CSharpLexer.OUT || s.Kind == CSharpLexer.READONLY) s.Next();
            if (ScanType(s) == ScanTypeFlags.NotType) return ScanTypeFlags.NotType;
            if (s.Kind == CSharpLexer.COMMA) { s.Next(); continue; }
            if (s.Kind != CSharpLexer.GT) return ScanTypeFlags.NotType;
            s.Next();
            return ScanTypeFlags.MustBeType;
        }
    }

    // Roslyn: ScanCast. At '(' in unary_expression: whether '(' type ')' starts a cast.
    protected bool IsCastExpression() => ScanCast(new Scanner(TokenStream));

    // Placed after the '(' of a parenthesized expression, where prediction does not use it: Roslyn
    // commits to a cast when ScanCast says so, so '(A) !)' and '(A) with { }' are errors, not a
    // parenthesized A. (At the left edge, the predicate made prediction exponential in nested parentheses.)
    protected bool IsNotCast() => !ScanCast(new Scanner(TokenStream, -1));

    // The same decision at the left edge of the primary expression in unary_expression. When both a cast and a
    // parenthesized expression can be read, it settles the conflict without LL prediction.
    protected bool IsNotCastExpression() => !ScanCast(new Scanner(TokenStream));

    private bool ScanCast(Scanner s)
    {
        if (s.Kind != CSharpLexer.OPEN_PARENS) return false;
        s.Next();
        var type = ScanType(s);
        if (type == ScanTypeFlags.NotType || s.Kind != CSharpLexer.CLOSE_PARENS) return false;
        s.Next();
        switch (type)
        {
            // Unambiguously a type: (int)x, (A*)x, (A?)x, (A[])x, (A::B)x.
            case ScanTypeFlags.MustBeType:
            case ScanTypeFlags.PointerOrMultiplication:
            case ScanTypeFlags.NullableType:
            case ScanTypeFlags.AliasQualifiedName:
                return true;
            // (A)b is a cast, (A)+b is not: decided by the token after ')'.
            // Before '[', only a plain name is an expression: (A)[1] and (A.B)[1] index,
            // (A<B>)[1] and ((int, int))[1] cast a collection expression (C# 12).
            default:
                if (s.Kind == CSharpLexer.OPEN_BRACKET) return type != ScanTypeFlags.NonGenericTypeOrExpression;
                return CanFollowCast(s.Kind);
        }
    }

    // Roslyn: CanFollowCast. The tokens after '(' A ')' that make it a parenthesized expression.
    private static bool CanFollowCast(int kind)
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
            case TokenConstants.EOF:
                return false;
            default:
                return true;
        }
    }

    // Roslyn: ScanTypeArgumentList in an expression. At '<' after a name in an expression:
    // whether '<' ... '>' is a type argument list (F<A>(x)) rather than comparisons (a < b, c > d).
    // C# spec: the list is kept if the token after '>' is one of ( ) ] } : ; , . ? == != | ^ && || & [
    // or if an argument can only be a type (F<int>, F<A[]>).
    protected bool IsTypeArgumentList()
    {
        var s = new Scanner(TokenStream);
        if (s.Kind != CSharpLexer.LT) return false;
        var args = ScanTypeArgumentList(s);
        if (args == ScanTypeFlags.NotType) return false;
        if (args == ScanTypeFlags.GenericTypeOrMethod) return true;
        switch (s.Kind)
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
            case TokenConstants.EOF:
                return true;
            default:
                return false;
        }
    }

    // At the start of a compilation unit member: whether attributes and modifiers are followed by
    // a type or namespace declaration (class, struct, interface, enum, delegate, record, namespace).
    // Anything else there is a top-level statement (C# 9), local functions included: static void F() {}.
    protected bool IsTypeDeclarationStart()
    {
        var s = new Scanner(TokenStream);
        while (s.Kind == CSharpLexer.OPEN_BRACKET)
        {
            if (!SkipBalanced(s)) return false;
        }
        while (IsTypeModifier(s.Kind, s.Peek(1))) s.Next();
        switch (s.Kind)
        {
            case CSharpLexer.CLASS:
            case CSharpLexer.STRUCT:
            case CSharpLexer.INTERFACE:
            case CSharpLexer.ENUM:
            case CSharpLexer.NAMESPACE:
                return true;
            case CSharpLexer.DELEGATE:
                // delegate (int x) { } and delegate { } are anonymous methods; delegate* is a type.
                return s.Peek(1) != CSharpLexer.OPEN_PARENS && s.Peek(1) != CSharpLexer.OPEN_BRACE && s.Peek(1) != CSharpLexer.STAR;
            case CSharpLexer.RECORD:
                // record R, record class R, record struct R; not record = 1 or record.M().
                return IsIdentifier(s.Peek(1)) || s.Peek(1) == CSharpLexer.CLASS || s.Peek(1) == CSharpLexer.STRUCT;
            case CSharpLexer.UNION:
                // union U(A, B); not union = 1.
                return IsIdentifier(s.Peek(1));
            default:
                return false;
        }
    }

    // Modifiers that can come before a type declaration. A contextual one counts only when
    // another modifier or a type keyword follows (partial class C, not partial = 1).
    private static bool IsTypeModifier(int kind, int next)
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

    // A token that can only be read as a name or an operator after a contextual modifier
    // (partial = 1, file.Open(), closed;), as opposed to a keyword that continues the declaration.
    private static bool IsIdentifierOnly(int kind) =>
        IsIdentifier(kind) || kind == CSharpLexer.ASSIGNMENT || kind == CSharpLexer.DOT || kind == CSharpLexer.OPEN_PARENS
        || kind == CSharpLexer.SEMICOLON || kind == CSharpLexer.OPEN_BRACKET || kind == CSharpLexer.LT;

    // Skips '[' ... ']' with nested brackets, parentheses and braces. False if the tokens end first.
    private static bool SkipBalanced(Scanner s)
    {
        int depth = 0;
        do
        {
            switch (s.Kind)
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
                case TokenConstants.EOF:
                    return false;
            }
            s.Next();
        } while (depth > 0);
        return true;
    }

    // Roslyn: in ParsePattern, 'and', 'or' and 'when' after a type are a designation only when
    // nothing that continues a pattern, a guard or an expression follows them.
    //   x is int and > 0      'and' is the combinator
    //   x is int and          'and' names the variable
    //   case int n when n > 0 'when' starts the guard
    protected bool IsPatternDesignation() => IsDesignationStart(TokenStream.LA(1), TokenStream.LA(2));

    private static bool IsDesignationStart(int kind, int next)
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
            case CSharpLexer.ASSIGNMENT: // => of a switch arm
            case CSharpLexer.INTERR:
            case CSharpLexer.OP_AND:
            case CSharpLexer.OP_OR:
            case CSharpLexer.OP_EQ:
            case CSharpLexer.OP_NE:
            case CSharpLexer.AMP:
            case CSharpLexer.BITWISE_OR:
            case CSharpLexer.CARET:
            case CSharpLexer.OP_COALESCING:
            case TokenConstants.EOF:
                return true;
            default:
                return false;
        }
    }

    // A predefined type is an expression only as the left side of a member access (int.MaxValue).
    // Casts, typeof, default, sizeof and patterns have their own rules.
    // Roslyn: IsInAsync. 'await' is a keyword, not a name, inside an async method, local function,
    // lambda or anonymous method, and in top-level statements. A lambda that is not async keeps the
    // async context around it; a local function or member that is not async ends it.
    // Unlike the other predicates this one reads the parse context: a decision that starts at 'await'
    // starts inside the function, so the enclosing function is among the ancestors of the context.
    protected bool IsAwaitIdentifier()
    {
        for (RuleContext ctx = Context; ctx != null; ctx = ctx.Parent)
        {
            switch (ctx.RuleIndex)
            {
                case CSharpParser.RULE_global_statement:
                    return false;
                case CSharpParser.RULE_lambda_expression:
                    if (HasToken((ParserRuleContext)ctx, CSharpLexer.ASYNC)) return false;
                    break;
                case CSharpParser.RULE_primary_expression_start: // async delegate { }
                    var p = (ParserRuleContext)ctx;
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

    private static bool HasToken(ParserRuleContext ctx, int type)
    {
        if (ctx.children == null) return false;
        foreach (var c in ctx.children)
            if (c is ITerminalNode t && t.Symbol.Type == type) return true;
        return false;
    }

    // A modifier among the direct children or in a modifier list child (all_member_modifiers,
    // local_function_modifiers) of a declaration, or of the header of a local function.
    private static bool HasModifier(ParserRuleContext ctx, int type)
    {
        if (ctx.children == null) return false;
        foreach (var c in ctx.children)
        {
            if (c is ITerminalNode t && t.Symbol.Type == type) return true;
            if (c is ParserRuleContext r && (r.RuleIndex == CSharpParser.RULE_all_member_modifiers
                || r.RuleIndex == CSharpParser.RULE_all_member_modifier
                || r.RuleIndex == CSharpParser.RULE_local_function_modifiers
                || r.RuleIndex == CSharpParser.RULE_local_function_header) && HasModifier(r, type)) return true;
        }
        return false;
    }

    // After 'as T' (not at the left edge, so a failure is an error): like Roslyn, '<' after the type
    // is not a comparison.
    protected bool IsNotLessThan() => TokenStream.LA(1) != CSharpLexer.LT;

    // At 'default': 'default(' is always default(T); otherwise it is the literal (C# 7.1).
    protected bool IsDefaultLiteral() => TokenStream.LA(2) != CSharpLexer.OPEN_PARENS;

    // A constant or type pattern does not start with 'not' ('x is not' is incomplete, not a constant named not).
    protected bool IsNotNegatedPattern() => TokenStream.LA(1) != CSharpLexer.NOT;

    protected bool IsPredefinedTypeAccess() => TokenStream.LA(2) == CSharpLexer.DOT;

    // Roslyn: IsPossibleLocalDeclarationStatement. At the start of a statement, a type followed by a name and
    // '=', ';' or ',' declares a local, so 'A<B> c = d;' is not the expression '(A < B) > c = d'.
    // The grammar accepts both, and without this predicate LL prediction reads to the end of the statement
    // (through any lambda in it) before it picks the declaration. The predicate only answers for that shape;
    // for anything else it leaves both alternatives open.
    protected bool IsNotLocalDeclaration()
    {
        var s = new Scanner(TokenStream);
        if (s.Kind == CSharpLexer.AWAIT) return true; // 'await x;' is an expression in async code
        if (ScanType(s) == ScanTypeFlags.NotType || !IsIdentifier(s.Kind)) return true;
        int next = s.Peek(1);
        return next != CSharpLexer.ASSIGNMENT && next != CSharpLexer.SEMICOLON && next != CSharpLexer.COMMA;
    }

    // The two predicates below only speed up LL prediction; they choose what the grammar's alternative order
    // already chooses. Without them, SLL prediction sees a conflict there (the outer context is unknown to it),
    // and LL prediction resolves it from the whole rule stack each time.

    // An 'else' belongs to the nearest 'if': the empty alternative after an if body is taken only without 'else'.
    protected bool IsNotElse() => TokenStream.LA(1) != CSharpLexer.ELSE;

    // 'var x' and 'var (a, b)' declare; 'var' is read as a type name (or a method name) only in other shapes
    // (var[] x). Used for locals, out arguments, tuple elements and foreach (var (k, v) in ...).
    protected bool IsNotVar()
    {
        if (TokenStream.LA(1) != CSharpLexer.VAR) return true;
        int next = TokenStream.LA(2);
        return !IsIdentifier(next) && next != CSharpLexer.OPEN_PARENS;
    }

    // The predicates below each settle a choice that the grammar leaves open, the way Roslyn settles it. The
    // grammar's alternative order already makes the same choice; without them, LL prediction reports an
    // ambiguity there (the CI ambiguity check) after reading ahead to find both alternatives viable.

    // 'throw' is an operand only right after '??' (a ?? throw e); in other places it starts a throw_expression
    // or a throw statement. Roslyn reports a throw expression in another place in binding (CS8115).
    protected bool IsAfterCoalescing() => TokenStream.LA(-1) == CSharpLexer.OP_COALESCING;

    // [assembly: ...] and [module: ...] are global attributes, not the attributes of the type declaration or the
    // local function that follows them.
    protected bool IsNotGlobalAttribute()
    {
        if (TokenStream.LA(1) != CSharpLexer.OPEN_BRACKET || TokenStream.LA(3) != CSharpLexer.COLON) return true;
        string target = TokenStream.LT(2).Text;
        return target != "assembly" && target != "module";
    }

    // After '..', a token that can start an operand starts one: a..^1 is a range to ^1, not (a..) ^ 1, and
    // a..-1 is a range to -1. The empty operand is taken only before other tokens.
    protected bool IsNotRangeOperand()
    {
        switch (TokenStream.LA(1))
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

    // In a collection expression, '..' starts a spread element and 'with(' a with element (C# 15), not an
    // expression (a range, a call of a method named with).
    protected bool IsNotSpreadOrWith()
    {
        int kind = TokenStream.LA(1);
        return kind != CSharpLexer.OP_RANGE && (kind != CSharpLexer.WITH || TokenStream.LA(2) != CSharpLexer.OPEN_PARENS);
    }

    // 'async' before the parameters of a lambda and 'partial' before a member are modifiers, not the name of a
    // return type: async () => x, partial C(int x) { } (a partial constructor, C# 14).
    protected bool IsNotContextualModifier()
    {
        int kind = TokenStream.LA(1);
        return kind != CSharpLexer.ASYNC && kind != CSharpLexer.PARTIAL;
    }

    // Roslyn: ParsePrimaryPattern. Whether a constant pattern can start here. Not where a pattern of another kind
    // reads the same tokens to the end of the pattern: a type (x is A;, case A.B:), a type with a positional
    // clause (case Point(0, 0):), parentheses (case (1, 2):, x is (1)), a list pattern ([_]) or a var pattern
    // (var (a, b)). Both read the same tokens, and binding tells a type from a constant. A constant that goes on
    // after the parentheses or the type is still a constant: case (int)Kind.A:, case A.B + 1:. nameof(x) is a
    // constant (LooksLikeTypeOfPattern), not a recursive pattern of a type named nameof.
    protected bool IsConstantPattern()
    {
        var s = new Scanner(TokenStream);
        if (s.Kind == CSharpLexer.NAMEOF && s.Peek(1) == CSharpLexer.OPEN_PARENS) return true;
        if (s.Kind == CSharpLexer.OPEN_BRACKET || !IsNotVar()) return false;
        if (s.Kind == CSharpLexer.OPEN_PARENS)
        {
            if (!SkipBalanced(s)) return true;
        }
        else
        {
            if (ScanType(s) == ScanTypeFlags.NotType) return true;
            if (s.Kind == CSharpLexer.OPEN_PARENS && !SkipBalanced(s)) return true;
        }
        return !EndsPattern(s.Kind);
    }

    private static bool EndsPattern(int kind)
    {
        switch (kind)
        {
            case CSharpLexer.CLOSE_PARENS:
            case CSharpLexer.CLOSE_BRACKET:
            case CSharpLexer.CLOSE_BRACE:
            case CSharpLexer.COMMA:
            case CSharpLexer.SEMICOLON:
            case CSharpLexer.COLON:
            case CSharpLexer.ASSIGNMENT: // => of a switch arm
            case CSharpLexer.WHEN:
            case CSharpLexer.AND:
            case CSharpLexer.OR:
            case TokenConstants.EOF:
                return true;
            default:
                return false;
        }
    }

    // Roslyn: ParsePrimaryPattern. A type pattern does not start with 'not', '(' or the keyword 'var':
    // (int, int) p is a positional pattern, var x and var (a, b) are var patterns. Nor with 'nameof(':
    // case nameof(A): is a constant pattern (LooksLikeTypeOfPattern).
    protected bool IsTypeInPattern()
    {
        int kind = TokenStream.LA(1);
        if (kind == CSharpLexer.NOT || kind == CSharpLexer.OPEN_PARENS) return false;
        if (kind == CSharpLexer.NAMEOF && TokenStream.LA(2) == CSharpLexer.OPEN_PARENS) return false;
        return IsNotVar();
    }

    // Roslyn: IsImplicitObjectCreation. At '(' after 'new': new (A, B) creates a tuple type only before '?', '['
    // or '(' (new (int, int)[2], new (A, B)()); otherwise the parentheses are the arguments of a target-typed
    // new, also when they look like a tuple type: new(a.B, c.D) { X = 1 }.
    protected bool IsImplicitObjectCreation()
    {
        var s = new Scanner(TokenStream);
        if (s.Kind != CSharpLexer.OPEN_PARENS) return false;
        if (ScanTupleType(s) == ScanTypeFlags.NotType) return true;
        int kind = s.Kind;
        return kind != CSharpLexer.INTERR && kind != CSharpLexer.OPEN_BRACKET && kind != CSharpLexer.OPEN_PARENS;
    }

    // Roslyn: IsPossibleDeconstructionLeft. 'var' or a predefined type followed by a parenthesized designation and
    // '=' declares the variables of a deconstruction: var (a, b) = t;, not an assignment to a call of 'var'.
    // Also before 'in' in foreach (int (a, b) in pairs). A type other than var is an error in binding (CS8136).
    protected bool IsDeconstructionDeclaration()
    {
        int kind = TokenStream.LA(1);
        if (kind != CSharpLexer.VAR && !IsPredefinedType(kind)) return false;
        var s = new Scanner(TokenStream, 2);
        if (s.Kind != CSharpLexer.OPEN_PARENS || !ScanDesignation(s, true)) return false;
        return s.Kind == CSharpLexer.ASSIGNMENT || s.Kind == CSharpLexer.IN;
    }

    // Roslyn: ParseArgumentExpression, IsPossibleDeclarationExpression. After 'out', a type and a name declare a
    // variable: out var x, out int y. A parenthesized designation is not permitted there, so out F(a, b) is a call
    // (of a method that returns by reference).
    protected bool IsOutDeclaration()
    {
        var s = new Scanner(TokenStream);
        return ScanType(s) != ScanTypeFlags.NotType && IsIdentifier(s.Kind);
    }

    // Roslyn: IsPossibleDeclarationExpression, for a tuple element. A type and a designation followed by ',' or
    // ')' declare: (A<B, C> d, e), (var (a, b), c). A parenthesized designation follows only 'var' or a
    // predefined type, so (F(a, b), c) holds a call.
    protected bool IsDeclarationInTuple()
    {
        var s = new Scanner(TokenStream);
        int first = s.Kind;
        if (first == CSharpLexer.AWAIT || ScanType(s) == ScanTypeFlags.NotType) return false;
        bool permitTuple = s.Position == 2 && (first == CSharpLexer.VAR || IsPredefinedType(first));
        if (!ScanDesignation(s, permitTuple)) return false;
        return s.Kind == CSharpLexer.COMMA || s.Kind == CSharpLexer.CLOSE_PARENS;
    }

    // Roslyn: ScanDesignation. identifier | '(' designation (',' designation)+ ')'
    private static bool ScanDesignation(Scanner s, bool permitTuple)
    {
        if (IsIdentifier(s.Kind)) { s.Next(); return true; }
        if (s.Kind != CSharpLexer.OPEN_PARENS || !permitTuple) return false;
        bool sawComma = false;
        while (true)
        {
            s.Next();
            if (!ScanDesignation(s, true)) return false;
            if (s.Kind == CSharpLexer.COMMA) { sawComma = true; continue; }
            if (s.Kind != CSharpLexer.CLOSE_PARENS) return false;
            s.Next();
            return sawComma;
        }
    }

    // Roslyn: ParsePrimaryPattern. '(' p ')' with one unnamed pattern and nothing after it that belongs to a
    // recursive pattern (a property pattern or a designation) is a parenthesized pattern (C# 9), not a
    // positional pattern with one element.
    protected bool IsNotParenthesizedPattern()
    {
        var s = new Scanner(TokenStream);
        if (s.Kind != CSharpLexer.OPEN_PARENS) return true;
        if (s.Peek(1) == CSharpLexer.CLOSE_PARENS) return true; // ()
        if (IsIdentifier(s.Peek(1)) && s.Peek(2) == CSharpLexer.COLON) return true; // (name: p)
        int depth = 0;
        do
        {
            switch (s.Kind)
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
                case TokenConstants.EOF:
                    return true;
            }
            s.Next();
        } while (depth > 0);
        return s.Kind == CSharpLexer.OPEN_BRACE || IsDesignationStart(s.Kind, s.Peek(1));
    }

    // In 'new T[] { ... }' the rank specifiers before the initializer belong to the array creation, which then
    // has an array_initializer, as in Roslyn (an ArrayType and an ArrayInitializerExpression). Without this, the
    // type takes them and only a two-level initializer can follow; LL prediction then reads the whole
    // initializer to find out. Reads the parse context: the decision is inside the type of the 'new'.
    protected bool IsNotArrayCreationRank()
    {
        if (!(Context is CSharpParser.Type_Context type)
            || !(type.Parent is CSharpParser.Primary_expression_startContext creation)
            || creation.Start.Type != CSharpLexer.NEW)
            return true;
        var s = new Scanner(TokenStream);
        while (s.Kind == CSharpLexer.OPEN_BRACKET)
        {
            s.Next();
            while (s.Kind == CSharpLexer.COMMA) s.Next();
            if (s.Kind != CSharpLexer.CLOSE_BRACKET) return true;
            s.Next();
        }
        return s.Kind != CSharpLexer.OPEN_BRACE;
    }
}
