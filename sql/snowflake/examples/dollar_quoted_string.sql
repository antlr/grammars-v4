select $$it's$$ as s from t;

select a from t where b = $$x$$ and c like $$%y%$$;

select concat($$a$$, 'b'), $$multi
line$$ from t;

insert into t values ($$it's$$, 1);

create table t (a int) comment = $$it's a table$$;

create function f() returns int language sql as $$ select 1 $$;

execute immediate $$ select 1 $$;
