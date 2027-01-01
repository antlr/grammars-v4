values (1, 2, 3);
values 1, 2, 3;
select c1 from t1 order by c1 offset 5 rows fetch next 10 rows only;
select c1 from t1 fetch first 1 row only;
insert into t1 (c1, c2) select c1, c2 from t2 where c2 > 0;
insert into t1 values (1, 2), (3, 4), (5, 6);
