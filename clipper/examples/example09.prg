// example09.prg -- date literal, logical literals, and macro substitution
FUNCTION BuildFilter( cFieldName )
   LOCAL dStart, lActive, cExpr, xValue

   dStart := {^2026-01-01}
   lActive := .T.

   cExpr := cFieldName
   xValue := &cExpr

   IF lActive .AND. dStart <= {^2026-12-29}
      ? "active as of", {^2026-12-29}
   ENDIF

   RETURN xValue
