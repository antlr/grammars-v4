// example10.prg -- array literals, code blocks, and &&/* comments mixed in
FUNCTION SumArray()
   LOCAL aValues, bAdder, nTotal, nI

   aValues := { 1, 2, 3, 4, 5 }   && five sample values
   bAdder  := { |x, y| x + y }

   nTotal := 0
   FOR nI := 1 TO 5
      nTotal := Eval( bAdder, nTotal, aValues[ nI ] )
   NEXT
   * nTotal now holds the sum of all five elements

   RETURN nTotal
