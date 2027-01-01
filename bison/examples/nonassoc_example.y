%token NUM
%nonassoc '<' '>'
%left '+' '-'
%%
stmt
    : exp
    ;

exp
    : exp '<' exp { $$ = $1 < $3; }
    | exp '>' exp { $$ = $1 > $3; }
    | exp '+' exp { $$ = $1 + $3; }
    | exp '-' exp { $$ = $1 - $3; }
    | NUM
    ;
%%
