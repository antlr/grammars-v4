// A port of CSharp/CSharpParserBase.cs. Keep the two in step: change both, in the same way.
// The comments that explain each decision are in the C# version.
// Go has no inheritance: rule contexts are told apart by rule index, not by type, because a labeled
// alternative has its own context type.

package parser

import (
	"os"
	"strings"

	"github.com/antlr4-go/antlr/v4"
)

var csAllSemanticFunctions = []string{"IsLocalVariableDeclaration"}

type CSharpParserBase struct {
	*antlr.BaseParser
	noSemantics map[string]bool
	initialized bool
}

func (p *CSharpParserBase) initSemantics() {
	if p.initialized {
		return
	}
	p.initialized = true
	p.noSemantics = make(map[string]bool)
	for _, arg := range os.Args {
		if strings.HasPrefix(strings.ToLower(arg), "--no-semantics") {
			eq := strings.Index(arg, "=")
			if eq == -1 {
				for _, f := range csAllSemanticFunctions {
					p.noSemantics[f] = true
				}
			} else {
				for _, f := range strings.Split(arg[eq+1:], ",") {
					p.noSemantics[strings.TrimSpace(f)] = true
				}
			}
		}
	}
}

func (p *CSharpParserBase) la(k int) int { return p.GetTokenStream().LA(k) }

func (p *CSharpParserBase) IsRightArrow() bool           { return p.areAdjacent() }
func (p *CSharpParserBase) IsRightShift() bool           { return p.areAdjacent() }
func (p *CSharpParserBase) IsRightShiftAssignment() bool { return p.areAdjacent() }

func (p *CSharpParserBase) areAdjacent() bool {
	stream := p.GetTokenStream()
	first := stream.LT(-2)
	second := stream.LT(-1)
	return first != nil && second != nil && first.GetTokenIndex()+1 == second.GetTokenIndex()
}

func (p *CSharpParserBase) AreAdjacent3() bool {
	stream := p.GetTokenStream()
	first := stream.LT(-3)
	second := stream.LT(-2)
	third := stream.LT(-1)
	return first != nil && second != nil && third != nil &&
		first.GetTokenIndex()+1 == second.GetTokenIndex() && second.GetTokenIndex()+1 == third.GetTokenIndex()
}

func (p *CSharpParserBase) IsLocalVariableDeclaration() bool {
	p.initSemantics()
	if p.noSemantics["IsLocalVariableDeclaration"] {
		return true
	}
	localVarDecl, ok := p.GetParserRuleContext().(*Local_variable_declarationContext)
	if !ok || localVarDecl == nil {
		return true
	}
	localVariableType := localVarDecl.Local_variable_type()
	if localVariableType == nil {
		return true
	}
	return localVariableType.GetText() != "var"
}

// =========================================================================
// Disambiguation by scanning tokens, after Roslyn's LanguageParser
// (https://github.com/dotnet/roslyn, src/Compilers/CSharp/Portable/Parser/LanguageParser.cs, MIT License).
// =========================================================================

type csScanTypeFlags int

const (
	csNotType csScanTypeFlags = iota
	csMustBeType
	csGenericTypeOrMethod
	csGenericTypeOrExpression
	csNonGenericTypeOrExpression
	csAliasQualifiedName
	csNullableType
	csPointerOrMultiplication
	csTupleType
)

type csScanner struct {
	tokens antlr.TokenStream
	k      int
}

func newCsScanner(tokens antlr.TokenStream, k int) *csScanner { return &csScanner{tokens, k} }

func (s *csScanner) kind() int      { return s.tokens.LA(s.k) }
func (s *csScanner) peek(n int) int { return s.tokens.LA(s.k + n) }
func (s *csScanner) next() {
	if s.k == -1 {
		s.k = 1
	} else {
		s.k++
	}
}

func csIsIdentifier(kind int) bool {
	switch kind {
	case CSharpLexerIDENTIFIER, CSharpLexerADD, CSharpLexerALIAS, CSharpLexerARGLIST,
		CSharpLexerASCENDING, CSharpLexerASYNC, CSharpLexerAWAIT, CSharpLexerBY,
		CSharpLexerDESCENDING, CSharpLexerDYNAMIC, CSharpLexerEQUALS, CSharpLexerFROM,
		CSharpLexerGET, CSharpLexerGROUP, CSharpLexerINTO, CSharpLexerJOIN,
		CSharpLexerLET, CSharpLexerNAMEOF, CSharpLexerON, CSharpLexerORDERBY,
		CSharpLexerPARTIAL, CSharpLexerREMOVE, CSharpLexerSELECT, CSharpLexerSET,
		CSharpLexerUNMANAGED, CSharpLexerVAR, CSharpLexerWHEN, CSharpLexerWHERE,
		CSharpLexerYIELD, CSharpLexerALLOWS, CSharpLexerAND, CSharpLexerCLOSED,
		CSharpLexerEXTENSION, CSharpLexerFIELD, CSharpLexerFILE, CSharpLexerGLOBAL,
		CSharpLexerINIT, CSharpLexerMANAGED, CSharpLexerNOT, CSharpLexerNOTNULL,
		CSharpLexerOR, CSharpLexerRECORD, CSharpLexerREQUIRED, CSharpLexerSCOPED,
		CSharpLexerUNION, CSharpLexerWITH:
		return true
	}
	return false
}

func csIsPredefinedType(kind int) bool {
	switch kind {
	case CSharpLexerBOOL, CSharpLexerBYTE, CSharpLexerCHAR, CSharpLexerDECIMAL,
		CSharpLexerDOUBLE, CSharpLexerFLOAT, CSharpLexerINT, CSharpLexerLONG,
		CSharpLexerOBJECT, CSharpLexerSBYTE, CSharpLexerSHORT, CSharpLexerSTRING,
		CSharpLexerUINT, CSharpLexerULONG, CSharpLexerUSHORT, CSharpLexerVOID:
		return true
	}
	return false
}

func csScanType(s *csScanner) csScanTypeFlags {
	result := csScanNonArrayType(s)
	if result == csNotType {
		return result
	}
	for {
		switch s.kind() {
		case CSharpLexerSTAR:
			s.next()
			if result != csMustBeType {
				result = csPointerOrMultiplication
			}
			continue
		case CSharpLexerINTERR:
			if !csCanFollowNullableType(s.peek(1)) {
				return result
			}
			s.next()
			result = csNullableType
			continue
		case CSharpLexerOPEN_BRACKET:
			save := s.k
			s.next()
			for s.kind() == CSharpLexerCOMMA {
				s.next()
			}
			if s.kind() != CSharpLexerCLOSE_BRACKET {
				s.k = save
				return result
			}
			s.next()
			result = csMustBeType
			continue
		}
		return result
	}
}

func csCanFollowNullableType(kind int) bool {
	switch kind {
	case CSharpLexerCLOSE_PARENS, CSharpLexerCLOSE_BRACKET, CSharpLexerCOMMA, CSharpLexerGT,
		CSharpLexerOPEN_BRACKET, CSharpLexerSTAR, CSharpLexerINTERR, CSharpLexerSEMICOLON,
		CSharpLexerASSIGNMENT, CSharpLexerOPEN_BRACE, CSharpLexerCLOSE_BRACE, antlr.TokenEOF:
		return true
	}
	return csIsIdentifier(kind)
}

func csScanNonArrayType(s *csScanner) csScanTypeFlags {
	kind := s.kind()
	if kind == CSharpLexerOPEN_PARENS {
		return csScanTupleType(s)
	}
	if csIsPredefinedType(kind) {
		s.next()
		return csMustBeType
	}
	if kind == CSharpLexerDELEGATE && s.peek(1) == CSharpLexerSTAR {
		return csScanFunctionPointerType(s)
	}
	if !csIsIdentifier(kind) {
		return csNotType
	}

	var result csScanTypeFlags
	if s.peek(1) == CSharpLexerDOUBLE_COLON {
		s.next()
		s.next()
		if !csIsIdentifier(s.kind()) {
			return csNotType
		}
		result = csScanNamePart(s)
		if result == csNotType {
			return result
		}
		if result == csNonGenericTypeOrExpression {
			result = csAliasQualifiedName
		}
	} else {
		result = csScanNamePart(s)
		if result == csNotType {
			return result
		}
	}
	for s.kind() == CSharpLexerDOT && csIsIdentifier(s.peek(1)) {
		s.next()
		part := csScanNamePart(s)
		if part == csNotType {
			return part
		}
		if part != csNonGenericTypeOrExpression {
			result = part
		} else if result == csAliasQualifiedName {
			result = csAliasQualifiedName
		}
	}
	return result
}

func csScanNamePart(s *csScanner) csScanTypeFlags {
	s.next()
	if s.kind() != CSharpLexerLT {
		return csNonGenericTypeOrExpression
	}
	save := s.k
	args := csScanTypeArgumentList(s)
	if args == csNotType {
		s.k = save
		return csNonGenericTypeOrExpression
	}
	return args
}

func csScanTypeArgumentList(s *csScanner) csScanTypeFlags {
	s.next()
	if s.kind() == CSharpLexerGT || s.kind() == CSharpLexerCOMMA {
		for s.kind() == CSharpLexerCOMMA {
			s.next()
		}
		if s.kind() != CSharpLexerGT {
			return csNotType
		}
		s.next()
		return csGenericTypeOrMethod
	}
	result := csGenericTypeOrExpression
	for {
		arg := csScanType(s)
		if arg == csNotType {
			return arg
		}
		if arg == csMustBeType || arg == csNullableType || arg == csAliasQualifiedName ||
			arg == csGenericTypeOrMethod || arg == csTupleType || arg == csPointerOrMultiplication {
			result = csGenericTypeOrMethod
		}
		if s.kind() == CSharpLexerCOMMA {
			s.next()
			continue
		}
		if s.kind() == CSharpLexerGT {
			s.next()
			return result
		}
		return csNotType
	}
}

func csScanDesignation(s *csScanner, permitTuple bool) bool {
	if csIsIdentifier(s.kind()) {
		s.next()
		return true
	}
	if s.kind() != CSharpLexerOPEN_PARENS || !permitTuple {
		return false
	}
	sawComma := false
	for {
		s.next()
		if !csScanDesignation(s, true) {
			return false
		}
		if s.kind() == CSharpLexerCOMMA {
			sawComma = true
			continue
		}
		if s.kind() != CSharpLexerCLOSE_PARENS {
			return false
		}
		s.next()
		return sawComma
	}
}

func csScanTupleType(s *csScanner) csScanTypeFlags {
	s.next()
	elements := 0
	for {
		if csScanType(s) == csNotType {
			return csNotType
		}
		if csIsIdentifier(s.kind()) {
			s.next()
		}
		elements++
		if s.kind() == CSharpLexerCOMMA {
			s.next()
			continue
		}
		if s.kind() != CSharpLexerCLOSE_PARENS || elements < 2 {
			return csNotType
		}
		s.next()
		return csTupleType
	}
}

func csScanFunctionPointerType(s *csScanner) csScanTypeFlags {
	s.next()
	s.next()
	if s.kind() == CSharpLexerMANAGED {
		s.next()
	} else if s.kind() == CSharpLexerUNMANAGED {
		s.next()
		if s.kind() == CSharpLexerOPEN_BRACKET {
			s.next()
			for csIsIdentifier(s.kind()) || s.kind() == CSharpLexerCOMMA {
				s.next()
			}
			if s.kind() != CSharpLexerCLOSE_BRACKET {
				return csNotType
			}
			s.next()
		}
	}
	if s.kind() != CSharpLexerLT {
		return csNotType
	}
	s.next()
	for {
		for s.kind() == CSharpLexerREF || s.kind() == CSharpLexerIN || s.kind() == CSharpLexerOUT || s.kind() == CSharpLexerREADONLY {
			s.next()
		}
		if csScanType(s) == csNotType {
			return csNotType
		}
		if s.kind() == CSharpLexerCOMMA {
			s.next()
			continue
		}
		if s.kind() != CSharpLexerGT {
			return csNotType
		}
		s.next()
		return csMustBeType
	}
}

func (p *CSharpParserBase) IsCastExpression() bool {
	return csScanCast(newCsScanner(p.GetTokenStream(), 1))
}

func (p *CSharpParserBase) IsNotCast() bool {
	return !csScanCast(newCsScanner(p.GetTokenStream(), -1))
}

func (p *CSharpParserBase) IsNotCastExpression() bool {
	return !csScanCast(newCsScanner(p.GetTokenStream(), 1))
}

func csScanCast(s *csScanner) bool {
	if s.kind() != CSharpLexerOPEN_PARENS {
		return false
	}
	s.next()
	t := csScanType(s)
	if t == csNotType || s.kind() != CSharpLexerCLOSE_PARENS {
		return false
	}
	s.next()
	switch t {
	case csMustBeType, csPointerOrMultiplication, csNullableType, csAliasQualifiedName:
		return true
	}
	if s.kind() == CSharpLexerOPEN_BRACKET {
		return t != csNonGenericTypeOrExpression
	}
	return csCanFollowCast(s.kind())
}

func csCanFollowCast(kind int) bool {
	switch kind {
	case CSharpLexerAS, CSharpLexerIS, CSharpLexerSEMICOLON, CSharpLexerCLOSE_PARENS,
		CSharpLexerCLOSE_BRACKET, CSharpLexerOPEN_BRACE, CSharpLexerCLOSE_BRACE, CSharpLexerCOMMA,
		CSharpLexerASSIGNMENT, CSharpLexerOP_ADD_ASSIGNMENT, CSharpLexerOP_SUB_ASSIGNMENT,
		CSharpLexerOP_MULT_ASSIGNMENT, CSharpLexerOP_DIV_ASSIGNMENT, CSharpLexerOP_MOD_ASSIGNMENT,
		CSharpLexerOP_AND_ASSIGNMENT, CSharpLexerOP_OR_ASSIGNMENT, CSharpLexerOP_XOR_ASSIGNMENT,
		CSharpLexerOP_LEFT_SHIFT_ASSIGNMENT, CSharpLexerOP_COALESCING_ASSIGNMENT, CSharpLexerINTERR,
		CSharpLexerCOLON, CSharpLexerOP_OR, CSharpLexerOP_AND, CSharpLexerBITWISE_OR, CSharpLexerCARET,
		CSharpLexerAMP, CSharpLexerOP_EQ, CSharpLexerOP_NE, CSharpLexerLT, CSharpLexerOP_LE,
		CSharpLexerGT, CSharpLexerOP_GE, CSharpLexerOP_LEFT_SHIFT, CSharpLexerPLUS, CSharpLexerMINUS,
		CSharpLexerSTAR, CSharpLexerDIV, CSharpLexerPERCENT, CSharpLexerOP_INC, CSharpLexerOP_DEC,
		CSharpLexerOPEN_BRACKET, CSharpLexerDOT, CSharpLexerOP_PTR, CSharpLexerOP_COALESCING,
		CSharpLexerSWITCH, CSharpLexerOP_RANGE, antlr.TokenEOF:
		return false
	}
	return true
}

func (p *CSharpParserBase) IsTypeArgumentList() bool {
	s := newCsScanner(p.GetTokenStream(), 1)
	if s.kind() != CSharpLexerLT {
		return false
	}
	args := csScanTypeArgumentList(s)
	if args == csNotType {
		return false
	}
	if args == csGenericTypeOrMethod {
		return true
	}
	switch s.kind() {
	case CSharpLexerOPEN_PARENS, CSharpLexerCLOSE_PARENS, CSharpLexerCLOSE_BRACKET, CSharpLexerCLOSE_BRACE,
		CSharpLexerCOLON, CSharpLexerSEMICOLON, CSharpLexerCOMMA, CSharpLexerDOT, CSharpLexerINTERR,
		CSharpLexerOP_EQ, CSharpLexerOP_NE, CSharpLexerBITWISE_OR, CSharpLexerCARET, CSharpLexerOP_AND,
		CSharpLexerOP_OR, CSharpLexerAMP, CSharpLexerOPEN_BRACKET, antlr.TokenEOF:
		return true
	}
	return false
}

func (p *CSharpParserBase) IsTypeDeclarationStart() bool {
	s := newCsScanner(p.GetTokenStream(), 1)
	for s.kind() == CSharpLexerOPEN_BRACKET {
		if !csSkipBalanced(s) {
			return false
		}
	}
	for csIsTypeModifier(s.kind(), s.peek(1)) {
		s.next()
	}
	switch s.kind() {
	case CSharpLexerCLASS, CSharpLexerSTRUCT, CSharpLexerINTERFACE, CSharpLexerENUM, CSharpLexerNAMESPACE:
		return true
	case CSharpLexerDELEGATE:
		return s.peek(1) != CSharpLexerOPEN_PARENS && s.peek(1) != CSharpLexerOPEN_BRACE && s.peek(1) != CSharpLexerSTAR
	case CSharpLexerRECORD:
		return csIsIdentifier(s.peek(1)) || s.peek(1) == CSharpLexerCLASS || s.peek(1) == CSharpLexerSTRUCT
	case CSharpLexerUNION:
		return csIsIdentifier(s.peek(1))
	}
	return false
}

func csIsTypeModifier(kind, next int) bool {
	switch kind {
	case CSharpLexerNEW, CSharpLexerPUBLIC, CSharpLexerPROTECTED, CSharpLexerINTERNAL, CSharpLexerPRIVATE,
		CSharpLexerREADONLY, CSharpLexerSEALED, CSharpLexerABSTRACT, CSharpLexerSTATIC, CSharpLexerUNSAFE,
		CSharpLexerREF:
		return true
	case CSharpLexerPARTIAL, CSharpLexerFILE, CSharpLexerCLOSED:
		return !csIsIdentifierOnly(next) || next == CSharpLexerRECORD
	}
	return false
}

func csIsIdentifierOnly(kind int) bool {
	return csIsIdentifier(kind) || kind == CSharpLexerASSIGNMENT || kind == CSharpLexerDOT || kind == CSharpLexerOPEN_PARENS ||
		kind == CSharpLexerSEMICOLON || kind == CSharpLexerOPEN_BRACKET || kind == CSharpLexerLT
}

func csSkipBalanced(s *csScanner) bool {
	depth := 0
	for {
		switch s.kind() {
		case CSharpLexerOPEN_BRACKET, CSharpLexerOPEN_PARENS, CSharpLexerOPEN_BRACE:
			depth++
		case CSharpLexerCLOSE_BRACKET, CSharpLexerCLOSE_PARENS, CSharpLexerCLOSE_BRACE:
			depth--
		case antlr.TokenEOF:
			return false
		}
		s.next()
		if depth <= 0 {
			return true
		}
	}
}

func (p *CSharpParserBase) IsPatternDesignation() bool { return csIsDesignationStart(p.la(1), p.la(2)) }

func csIsDesignationStart(kind, next int) bool {
	if kind == CSharpLexerOPEN_PARENS {
		return true
	}
	if !csIsIdentifier(kind) {
		return false
	}
	if kind != CSharpLexerAND && kind != CSharpLexerOR && kind != CSharpLexerWHEN {
		return true
	}
	switch next {
	case CSharpLexerCLOSE_PARENS, CSharpLexerCLOSE_BRACKET, CSharpLexerCLOSE_BRACE, CSharpLexerCOMMA,
		CSharpLexerSEMICOLON, CSharpLexerCOLON, CSharpLexerASSIGNMENT, CSharpLexerINTERR, CSharpLexerOP_AND,
		CSharpLexerOP_OR, CSharpLexerOP_EQ, CSharpLexerOP_NE, CSharpLexerAMP, CSharpLexerBITWISE_OR,
		CSharpLexerCARET, CSharpLexerOP_COALESCING, antlr.TokenEOF:
		return true
	}
	return false
}

func (p *CSharpParserBase) IsAwaitIdentifier() bool {
	var ctx antlr.RuleContext = p.GetParserRuleContext()
	for ctx != nil {
		switch ctx.GetRuleIndex() {
		case CSharpParserRULE_global_statement:
			return false
		case CSharpParserRULE_lambda_expression:
			if csHasToken(ctx, CSharpLexerASYNC) {
				return false
			}
		case CSharpParserRULE_primary_expression_start:
			if csHasToken(ctx, CSharpLexerDELEGATE) && csHasToken(ctx, CSharpLexerASYNC) {
				return false
			}
		case CSharpParserRULE_local_function_header, CSharpParserRULE_local_function_declaration,
			CSharpParserRULE_type_declaration, CSharpParserRULE_class_member_declaration,
			CSharpParserRULE_struct_member_declaration, CSharpParserRULE_interface_member_declaration:
			return !csHasModifier(ctx, CSharpLexerASYNC)
		}
		parent, ok := ctx.GetParent().(antlr.RuleContext)
		if !ok {
			break
		}
		ctx = parent
	}
	return true
}

func csHasToken(ctx antlr.RuleContext, ttype int) bool {
	for _, c := range ctx.GetChildren() {
		if t, ok := c.(antlr.TerminalNode); ok && t.GetSymbol().GetTokenType() == ttype {
			return true
		}
	}
	return false
}

func csHasModifier(ctx antlr.RuleContext, ttype int) bool {
	for _, c := range ctx.GetChildren() {
		if t, ok := c.(antlr.TerminalNode); ok && t.GetSymbol().GetTokenType() == ttype {
			return true
		}
		if r, ok := c.(antlr.RuleContext); ok {
			switch r.GetRuleIndex() {
			case CSharpParserRULE_all_member_modifiers, CSharpParserRULE_all_member_modifier,
				CSharpParserRULE_local_function_modifiers, CSharpParserRULE_local_function_header:
				if csHasModifier(r, ttype) {
					return true
				}
			}
		}
	}
	return false
}

func (p *CSharpParserBase) IsNotLessThan() bool       { return p.la(1) != CSharpLexerLT }
func (p *CSharpParserBase) IsDefaultLiteral() bool    { return p.la(2) != CSharpLexerOPEN_PARENS }
func (p *CSharpParserBase) IsNotNegatedPattern() bool { return p.la(1) != CSharpLexerNOT }
func (p *CSharpParserBase) IsPredefinedTypeAccess() bool {
	return p.la(2) == CSharpLexerDOT
}

func (p *CSharpParserBase) IsNotLocalDeclaration() bool {
	s := newCsScanner(p.GetTokenStream(), 1)
	if s.kind() == CSharpLexerAWAIT {
		return true
	}
	if csScanType(s) == csNotType || !csIsIdentifier(s.kind()) {
		return true
	}
	next := s.peek(1)
	return next != CSharpLexerASSIGNMENT && next != CSharpLexerSEMICOLON && next != CSharpLexerCOMMA
}

func (p *CSharpParserBase) IsNotElse() bool { return p.la(1) != CSharpLexerELSE }

func (p *CSharpParserBase) IsNotVar() bool {
	if p.la(1) != CSharpLexerVAR {
		return true
	}
	next := p.la(2)
	return !csIsIdentifier(next) && next != CSharpLexerOPEN_PARENS
}

func (p *CSharpParserBase) IsAfterCoalescing() bool { return p.la(-1) == CSharpLexerOP_COALESCING }

func (p *CSharpParserBase) IsNotGlobalAttribute() bool {
	if p.la(1) != CSharpLexerOPEN_BRACKET || p.la(3) != CSharpLexerCOLON {
		return true
	}
	target := p.GetTokenStream().LT(2).GetText()
	return target != "assembly" && target != "module"
}

func (p *CSharpParserBase) IsNotRangeOperand() bool {
	switch p.la(1) {
	case CSharpLexerCARET, CSharpLexerPLUS, CSharpLexerMINUS, CSharpLexerSTAR, CSharpLexerAMP:
		return false
	}
	return true
}

func (p *CSharpParserBase) IsNotSpreadOrWith() bool {
	kind := p.la(1)
	return kind != CSharpLexerOP_RANGE && (kind != CSharpLexerWITH || p.la(2) != CSharpLexerOPEN_PARENS)
}

func (p *CSharpParserBase) IsNotContextualModifier() bool {
	kind := p.la(1)
	return kind != CSharpLexerASYNC && kind != CSharpLexerPARTIAL
}

func (p *CSharpParserBase) IsConstantPattern() bool {
	s := newCsScanner(p.GetTokenStream(), 1)
	if s.kind() == CSharpLexerNAMEOF && s.peek(1) == CSharpLexerOPEN_PARENS {
		return true
	}
	if s.kind() == CSharpLexerOPEN_BRACKET || !p.IsNotVar() {
		return false
	}
	if s.kind() == CSharpLexerOPEN_PARENS {
		if !csSkipBalanced(s) {
			return true
		}
	} else {
		if csScanType(s) == csNotType {
			return true
		}
		if s.kind() == CSharpLexerOPEN_PARENS && !csSkipBalanced(s) {
			return true
		}
	}
	return !csEndsPattern(s.kind())
}

func csEndsPattern(kind int) bool {
	switch kind {
	case CSharpLexerCLOSE_PARENS, CSharpLexerCLOSE_BRACKET, CSharpLexerCLOSE_BRACE, CSharpLexerCOMMA,
		CSharpLexerSEMICOLON, CSharpLexerCOLON, CSharpLexerASSIGNMENT, CSharpLexerWHEN, CSharpLexerAND,
		CSharpLexerOR, antlr.TokenEOF:
		return true
	}
	return false
}

func (p *CSharpParserBase) IsTypeInPattern() bool {
	kind := p.la(1)
	if kind == CSharpLexerNOT || kind == CSharpLexerOPEN_PARENS {
		return false
	}
	if kind == CSharpLexerNAMEOF && p.la(2) == CSharpLexerOPEN_PARENS {
		return false
	}
	return p.IsNotVar()
}

func (p *CSharpParserBase) IsImplicitObjectCreation() bool {
	s := newCsScanner(p.GetTokenStream(), 1)
	if s.kind() != CSharpLexerOPEN_PARENS {
		return false
	}
	if csScanTupleType(s) == csNotType {
		return true
	}
	kind := s.kind()
	return kind != CSharpLexerINTERR && kind != CSharpLexerOPEN_BRACKET && kind != CSharpLexerOPEN_PARENS
}

func (p *CSharpParserBase) IsDeconstructionDeclaration() bool {
	kind := p.la(1)
	if kind != CSharpLexerVAR && !csIsPredefinedType(kind) {
		return false
	}
	s := newCsScanner(p.GetTokenStream(), 2)
	if s.kind() != CSharpLexerOPEN_PARENS || !csScanDesignation(s, true) {
		return false
	}
	return s.kind() == CSharpLexerASSIGNMENT || s.kind() == CSharpLexerIN
}

func (p *CSharpParserBase) IsOutDeclaration() bool {
	s := newCsScanner(p.GetTokenStream(), 1)
	return csScanType(s) != csNotType && csIsIdentifier(s.kind())
}

func (p *CSharpParserBase) IsDeclarationInTuple() bool {
	s := newCsScanner(p.GetTokenStream(), 1)
	first := s.kind()
	if first == CSharpLexerAWAIT || csScanType(s) == csNotType {
		return false
	}
	permitTuple := s.k == 2 && (first == CSharpLexerVAR || csIsPredefinedType(first))
	if !csScanDesignation(s, permitTuple) {
		return false
	}
	return s.kind() == CSharpLexerCOMMA || s.kind() == CSharpLexerCLOSE_PARENS
}

func (p *CSharpParserBase) IsNotParenthesizedPattern() bool {
	s := newCsScanner(p.GetTokenStream(), 1)
	if s.kind() != CSharpLexerOPEN_PARENS || s.peek(1) == CSharpLexerCLOSE_PARENS {
		return true
	}
	if csIsIdentifier(s.peek(1)) && s.peek(2) == CSharpLexerCOLON {
		return true
	}
	depth := 0
	for {
		switch s.kind() {
		case CSharpLexerOPEN_BRACKET, CSharpLexerOPEN_PARENS, CSharpLexerOPEN_BRACE:
			depth++
		case CSharpLexerCLOSE_BRACKET, CSharpLexerCLOSE_PARENS, CSharpLexerCLOSE_BRACE:
			depth--
		case CSharpLexerCOMMA:
			if depth == 1 {
				return true
			}
		case antlr.TokenEOF:
			return true
		}
		s.next()
		if depth <= 0 {
			break
		}
	}
	return s.kind() == CSharpLexerOPEN_BRACE || csIsDesignationStart(s.kind(), s.peek(1))
}

func (p *CSharpParserBase) IsNotArrayCreationRank() bool {
	ctx := p.GetParserRuleContext()
	if ctx == nil || ctx.GetRuleIndex() != CSharpParserRULE_type_ {
		return true
	}
	creation, ok := ctx.GetParent().(antlr.ParserRuleContext)
	if !ok || creation.GetRuleIndex() != CSharpParserRULE_primary_expression_start ||
		creation.GetStart().GetTokenType() != CSharpLexerNEW {
		return true
	}
	s := newCsScanner(p.GetTokenStream(), 1)
	for s.kind() == CSharpLexerOPEN_BRACKET {
		s.next()
		for s.kind() == CSharpLexerCOMMA {
			s.next()
		}
		if s.kind() != CSharpLexerCLOSE_BRACKET {
			return true
		}
		s.next()
	}
	return s.kind() != CSharpLexerOPEN_BRACE
}
