// example02.prg -- PROCEDURE, variable scope keywords, string/logical literals
PROCEDURE Main()
   LOCAL cName
   STATIC nCallCount
   PRIVATE cStatus
   PUBLIC lDone

   cName := "Clipper"
   nCallCount := 1
   cStatus := 'running'
   lDone := .F.

   ? "Hello, " + cName

   RETURN
