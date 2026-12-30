-- The semicolon is optional and rarely written.
exec app_api.start_it
exec app_api.log('one')
prompt logged
execute dbms_stats.gather_schema_stats( -
  ownname => 'SCOTT', -
  cascade => true)
exec :n := 1
exec if (:n > 0) then app_api.stop_it; end if;
exec app_api.log('with a semicolon');
exec app_api.log -
  ('three')
exec begin app_api.log('four'); end;
exec app_api.stop_it

select 1 from dual;

exec app_api.log('five')
exec app_api.log('there is no place for the missing semicolon, so this call goes')
commit;
