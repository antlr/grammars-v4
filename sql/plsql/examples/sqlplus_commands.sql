-- Commands around statements. The apostrophes would open strings in the lexer of the main grammar.
set serveroutput on size unlimited
set define '&' verify off -
    feedback off
rem don't read this as a string
rem A hyphen at the end of the line -
    continues this comment, so it isn't code
prompt It's time to install: tables, "views
prompt (this may take a while)
define app_owner = scott
accept app_password char prompt 'Password: ' hide
column table_name format a30 heading 'Table|name'
break on deptno skip 1
compute sum of sal on deptno
ttitle left 'Report' skip 2
variable n number
spool install.log append
connect scott/tiger@db
host mkdir -p /tmp/log
! rm -f /tmp/log/*
$ dir
whenever sqlerror exit failure rollback
whenever oserror continue
@@tables.sql
@?/rdbms/admin/utlrp.sql

select deptno, sal from emp;
/
  show errors package body app_api

begin
  null;
end;
.
run

declare
  n number := 1;
begin
  n := n + 1;
end;
  .
create table t (id number)
/
print n
describe t
prompt -----------

insert into t values (1);
insert into product_descriptions values (1726 -
, 'us', 'a hyphen joins two lines, here it is no minus');
archive log list
spool off
undef app_owner
exit success
