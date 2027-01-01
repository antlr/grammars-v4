select 1 from t where a = 1 and b is null;

select 1 from t where oldt.id is null or newt.id is null;

select 1 from t where a in (1, 2) or b like 'x%';

select 1 from t where a is not distinct from b + 1 and c = 1;

select 1 from t where b like 'x%' and c = 1;

select 1 from t where b not ilike 'x!%' escape '!' or c = 1;

select 1 from t where a like any ('a!%', 'b%') escape '!' and b = 1;

select 1 from t where a not in (select c from u) and d rlike '^x';

select 1 from t where not a is null and b between 1 and 5;

select a is null or b like 'x' as flag from t;
