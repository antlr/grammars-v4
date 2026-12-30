// example04.prg -- DO WHILE / ENDDO, EXIT and LOOP
FUNCTION SumTo( nLimit )
   LOCAL nSum, nI

   nSum := 0
   nI := 1

   DO WHILE nI <= nLimit
      IF nI == 13
         nI := nI + 1
         LOOP
      ENDIF

      IF nI > 1000
         EXIT
      ENDIF

      nSum := nSum + nI
      nI := nI + 1
   ENDDO

   RETURN nSum
