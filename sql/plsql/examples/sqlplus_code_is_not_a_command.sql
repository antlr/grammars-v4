-- Code that begins like a command. It must stay as it is.
create or replace editionable package body app_api as
  run    number;
  save   number;
  list   varchar2(10);

  procedure get(p_name in varchar2) is
  begin
    save := 1;
    loop
      run := run + 1;
      exit when run > 10;
      exit;
    end loop;
    get(list);
    show.errors(
      list
    );
  exception
    when others then
      list := 'none';
  end get;
end app_api;
/
create or replace
  package body app_api2 as
  n number;
  run number;
  procedure start_it is
  begin
    n := 1;
    run := 1;
  end;
end app_api2;
/
declare
  n number;
begin
  loop
    n := 1;
    exit;
  end loop;
end;
/
update t
set a = 1,
  b = 2
where c = q'[it's; a]';
set transaction read only;
set constraints all deferred;
create or replace view v as
with
  function f return number is
    n number;
    run number;
  begin
    n := 1;
    run := 2;
    return n + run;
  end;
select f from dual
/
