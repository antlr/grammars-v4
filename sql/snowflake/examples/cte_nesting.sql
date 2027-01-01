with t as (select 1 a) select a from t;

with recursive t (n) as (select 1 union all select n + 1 from t where n < 3) select n from t;

with t as (select 1 a), u as (select a from t) select a from u;

select * from (with t as (select 1 a) select a from t) s;

select * from t where a in (with u as (select 1 a) select a from u);

with a as (with b as (select 1 c) select c from b) select c from a;

(with t as (select 1 a) select a from t) union all (select 2);
