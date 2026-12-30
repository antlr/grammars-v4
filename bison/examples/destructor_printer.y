%token <str> NAME
%type <str> name_list
%destructor { free($$); } <str>
%printer { fprintf(yyo, "%s", $$); } <str>
%%
start
    : name_list
    ;

name_list
    : NAME             { $$ = $1; }
    | name_list NAME   { $$ = $2; }
    ;
%%
