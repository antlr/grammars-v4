%token NUM
%%
sum[result]
    : NUM[a] '+' NUM[b] { $result = $a + $b; }
    ;
%%
