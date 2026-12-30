-- &name, &&name and &1 stand for any text; a dot ends the name.
create user &&owner identified by &1 default tablespace &ts;
grant execute on &owner..app_api to &2;
create table &owner..&prefix.log (id number);
select '&owner', q'[it's &owner]' from &&owner..t_&suffix where id = &id;
create or replace package body &&owner..app_api as
  procedure x is
  begin
    &owner..log(&level, 'level &level');
  end;
end;
/
