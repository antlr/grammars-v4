-- Directives among the declarations of a package specification.
create or replace package cc_api as

$if $$debug_api $then
  procedure trace(p_text in varchar2);
$end

  $if dbms_db_version.version >= 21 $then
  type t_names is table of varchar2(128) index by pls_integer;
  $elsif dbms_db_version.ver_le_11 $then
  type t_names is table of varchar2(30) index by pls_integer;
  $else
  type t_names is table of varchar2(128) index by binary_integer;
  $end

  c_limit constant pls_integer := $if $$small $then 10 $else 1000$end;

  function names(p_owner in varchar2) return t_names $if $$cached $then result_cache $end;
end cc_api;
/
