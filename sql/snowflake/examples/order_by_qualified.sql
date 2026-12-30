select a from t order by t.a;

select o.id from orders o where o.status = 'open' order by o.id desc, 2;

select a from t order by t.a + 1 nulls last;

select a, b from t order by a asc nulls first, b;

select a from db.sch.t order by db.sch.t.a;

select sum(x) over (partition by g order by t.d) from t;
