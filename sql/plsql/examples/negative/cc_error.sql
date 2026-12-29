-- $error in an active branch is an error, in an inactive one it is not.
create or replace procedure cc_error is
begin
  $if $$mode is null $then
    $error 'Set the flag "mode" for ' || $$plsql_unit $end
  $end
  $if false $then
    $if true $then $error 'never' $end $end
  $end
  null;
end;
/
