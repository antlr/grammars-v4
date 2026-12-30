// example12.prg -- increment/decrement, relational ops, and object messages
FUNCTION Process( oReport )
   LOCAL nCount, nErrors

   nCount := 0
   nErrors := 0

   DO WHILE nCount <> 10
      nCount++

      IF nCount % 2 == 0
         oReport:AddLine( "even: " + Str( nCount ) )
      ELSE
         nErrors--
      ENDIF
   ENDDO

   oReport:Close()

   RETURN nErrors
