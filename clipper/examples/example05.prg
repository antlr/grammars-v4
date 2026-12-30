// example05.prg -- FOR / NEXT with STEP, and the ? print command
FUNCTION PrintCountdown( nStart )
   LOCAL nI

   FOR nI := nStart TO 1 STEP -1
      ? "counting down:", nI
   NEXT

   ?? " liftoff!"

   RETURN NIL
