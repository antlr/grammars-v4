%token ID NUM
%nterm expr stmt
%%
stmt
    : expr ';'
    ;

expr
    : ID
    | NUM
    | expr '+' expr
    ;
%%
