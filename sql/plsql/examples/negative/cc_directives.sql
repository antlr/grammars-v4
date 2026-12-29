-- Directives that miss a partner or have one too many. The code between them is correct.
create or replace procedure cc_directives is
begin
  $end
  $then
  $else
  $elsif
  /* an emoji is one character: 😀 */ $end
  $if $$debug null; $else null; $end
  $if true $then null; $else null; $else null; $end
  $if $debug $then null; $else null; $end
  $error 'without an end'
  $if true $then
    null;
    $if $$debug $then
    null;
end;
/
