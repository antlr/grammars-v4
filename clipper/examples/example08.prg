// example08.prg -- APPEND BLANK and REPLACE ... WITH
FUNCTION AddCustomer( cCode, cName, dJoined )
   USE Customer SHARED

   APPEND BLANK
   REPLACE Code WITH cCode, Name WITH cName, Joined WITH dJoined

   CLOSE ALL

   RETURN NIL
