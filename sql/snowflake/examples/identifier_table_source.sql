select * from identifier('my_table') t where a = 1;

select * from identifier($tbl) as t;

select * from identifier(:tbl);

select a from t join identifier('db.sch.u') u on t.id = u.id;

select * from identifier('t') at (offset => -60);

select * from table(identifier('t'));
