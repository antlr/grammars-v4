select * from t left join u on t.id = u.id;

select * from t right join u on t.id = u.id;

select * from t x left join u y on x.id = y.id;

select * from (select 1 a) s left join u on s.a = u.id;

select * from table(flatten(input => parse_json('[1]'))) f right join u on f.value = u.id;

select left, right, left(s, 1) from t;
