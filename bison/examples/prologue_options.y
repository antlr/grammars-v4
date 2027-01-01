%define parse.error verbose
%define api.pure full
%locations
%expect 0
%require "3.0"

%token NUM

%%
start
    : NUM
    ;
%%
