/* CREATE / DROP FUNCTION */
CREATE FUNCTION f (integer) RETURNS integer AS 'org.apache.Dummy';
CREATE TEMPORARY FUNCTION f2 (integer, bigint) RETURNS bigint AS 'org.apache.Dummy2' USING JAR 'dummy.jar';
DROP FUNCTION f;
DROP FUNCTION IF EXISTS f2;

/* FUNCTION USE / CAST / ARRAY */
SELECT CAST(c AS integer) FROM t;
SELECT ARRAY[1,2,3] FROM t;
SELECT f(a,b) FROM t WHERE f(a,b) > 1;
EXPLAIN SELECT * FROM t WHERE c = 1;
