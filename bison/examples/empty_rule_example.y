%token ITEM
%%
list
    : %empty
    | list ITEM
    ;
%%
