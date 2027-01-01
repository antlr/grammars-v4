-- The last END needs a semicolon, and '/' needs a line of its own.
begin
  null;
end
/
create or replace procedure p is
begin
  null;
end p -- a comment is no semicolon
/
select 1 from dual
/ select 2 from dual
/
create table t (a number); /
begin null; /* 😀 */ end; /
