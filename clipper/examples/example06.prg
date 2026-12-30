// example06.prg -- DO CASE / CASE / OTHERWISE / ENDCASE
FUNCTION DayName( nDay )
   LOCAL cName

   DO CASE
      CASE nDay == 1
         cName := "Monday"
      CASE nDay == 2
         cName := "Tuesday"
      CASE nDay == 3
         cName := "Wednesday"
      OTHERWISE
         cName := "Unknown"
   ENDCASE

   RETURN cName
