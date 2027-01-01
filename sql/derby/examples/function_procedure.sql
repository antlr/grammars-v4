create function f1 (p1 integer, p2 varchar(20)) returns integer language java parameter style java no sql external name 'foo.bar.F.f1';
create function f2 (integer) returns integer deterministic external name 'foo.bar.F.f2' language java;
create procedure p1 (in p1 integer, out p2 varchar(20)) language java parameter style java modifies sql data external name 'foo.bar.P.p1';
create procedure p2 (inout p1 integer) dynamic result sets 1 language java contains sql external name 'foo.bar.P.p2';
call p1(1, 'abc');
call p2(2);
