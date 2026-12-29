select sum(a) over (order by b rows between unbounded preceding and current row) from t;

select sum(a) over (partition by c order by b rows between current row and unbounded following) from t;

select sum(a) over (order by b rows between unbounded preceding and unbounded following) from t;

select avg(a) over (order by b rows between 2 preceding and 2 following) from t;

select avg(a) over (order by b rows between unbounded preceding and 1 preceding) from t;

select avg(a) over (order by b rows between 1 following and unbounded following) from t;

select sum(a) over (order by b rows unbounded preceding) from t;

select sum(a) over (order by b rows 3 preceding) from t;

select sum(a) over (order by b range current row) from t;

select sum(a) over (order by b range between unbounded preceding and current row) from t;

select sum(a) over (order by b range between 10 preceding and 10 following) from t;

select count(*) over (order by ts range between interval '1 day' preceding and current row) from t;

select first_value(a) over (partition by c order by b rows between unbounded preceding and unbounded following) from t;

create table frame_words (range int, preceding int, unbounded int);

select range, preceding, unbounded from frame_words;
