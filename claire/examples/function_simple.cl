// A simple arithmetic function definition using the "->" arrow.
square(x:integer) : integer -> x * x

// A function using the "=>" arrow, composing two other functions.
compose(f:function, g:function, x:any) : any => f(g(x))
