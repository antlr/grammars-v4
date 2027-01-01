%union {
    int ival;
    double dval;
    char *sval;
}

%token <ival> INT
%token <dval> FLOAT
%token <sval> STR
%type <dval> value

%%
start
    : value { printf("%f\n", $1); }
    ;

value
    : INT   { $$ = (double)$1; }
    | FLOAT { $$ = $1; }
    | STR   { $$ = 0.0; }
    ;
%%
