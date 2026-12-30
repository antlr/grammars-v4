// example07.prg -- database commands: USE, GO, SEEK, SKIP, CLOSE
FUNCTION FindCustomer( cCode )
   LOCAL lFound

   USE Customer INDEX CustCode NEW
   GO TOP

   SEEK cCode

   lFound := .F.
   IF .NOT. Eof()
      lFound := .T.
      SKIP 1
   ENDIF

   CLOSE Customer

   RETURN lFound
