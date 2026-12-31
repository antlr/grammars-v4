create temporary table t5 (c1, c2) partition by (c1) as select * from t1;
