-- A directive may cut a construct in two.
create or replace package body cc_api as

  procedure load(p_id in number $if $$with_name $then , p_name in varchar2 $end) is
    cursor c_all is select id from t order by id;
    cursor c_new is select id from t where created > sysdate - 1;
    type t_row is record (
      id number
      $if $$with_name $then
      , name varchar2(30)
      $end
    );
    l_row t_row;
  begin
    select id $if $$with_name $then , name $end
      into l_row.id $if $$with_name $then , l_row.name $end
      from t
     where id = p_id
       $if $$skip_locked $then and status <> 'LOCKED' $end;

    insert into t_log (id $if $$with_name $then , name $end)
    values (p_id $if $$with_name $then , p_name $end);

    $if $$only_new $then
    for r in c_new loop
    $else
    for r in c_all loop
    $end
      process(r.id);
    end loop;

    if p_id > 0 $if $$strict $then and p_id < 100 $end then
      process(p_id);
    $if $$strict $then
    else
      raise_application_error(-20001, 'wrong id');
    $end
    end if;
  exception
    $if $$strict $then
    when no_data_found then
      raise;
    $end
    when others then
      process(null);
  end load;

$if $$old_name $then
  procedure clean is
$else
  procedure clear is
$end
  begin
    $if $$trace $then
      $if $$verbose $then log('clear, all rows'); $else log('clear'); $end
    $end
    delete from t;
$if $$old_name $then
  end clean;
$else
  end clear;
$end
end cc_api;
/
