// example03.prg -- IF / ELSEIF / ELSE / ENDIF
* this whole line is a classic dBase-style comment
FUNCTION Grade( nScore )
   LOCAL cGrade

   IF nScore >= 90
      cGrade := "A"
   ELSEIF nScore >= 80
      cGrade := "B"
   ELSEIF nScore >= 70
      cGrade := "C"
   ELSE
      cGrade := "F"
   ENDIF

   RETURN cGrade
