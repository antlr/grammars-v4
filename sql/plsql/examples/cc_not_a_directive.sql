-- Strings, comments and names hide directives.
create or replace procedure cc_not_a_directive is
  "$if" number := 1;
  l_text varchar2(100) := '$if $$debug $then';
  l_quoted varchar2(100) := q'[it's $else]';
begin
  -- $end of a comment
  /* $if $$debug $then */
  select v$end.sid, '$error ''x'' $end' into l_text, l_quoted from v$end;
  log($$plsql_unit || ':' || $$plsql_line || ' ' || $$flag1);
end;
/
