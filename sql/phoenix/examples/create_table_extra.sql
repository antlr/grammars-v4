/* CREATE TABLE with arrays, constraint with ROW_TIMESTAMP, table options */
CREATE TABLE t (i integer NOT NULL PRIMARY KEY, c varchar ARRAY, d integer ARRAY[10]);
CREATE TABLE t (id bigint NOT NULL, ts timestamp NOT NULL, v double CONSTRAINT pk PRIMARY KEY (id, ts ROW_TIMESTAMP)) SALT_BUCKETS=4;
CREATE TABLE IF NOT EXISTS t (u unsigned_int, v unsigned_long DEFAULT 0);
CREATE TABLE t (b binary(10), vb varbinary(20), amt decimal);
