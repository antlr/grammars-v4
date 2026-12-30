// example11.prg -- several PROCEDUREs/FUNCTIONs in one module, no-paren calls
PROCEDURE Start
   LOCAL lOk

   lOk := Validate( 42 )

   IF lOk
      ShowMessage( "valid" )
   ELSE
      ShowMessage( "invalid" )
   ENDIF

   RETURN

FUNCTION Validate( nValue )
   RETURN nValue > 0 .AND. nValue < 100

PROCEDURE ShowMessage( cText )
   ? cText
   RETURN
