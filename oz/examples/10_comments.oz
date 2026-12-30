% This whole example is about the two comment styles.
/* A block comment
   spanning several
   lines */
local X in % trailing percent comment
   X = 1 /* inline block comment */ + 2
   {Browse X} % another trailing comment
end
