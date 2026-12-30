CREATE TABLE documents (id NUMBER, embedding VECTOR(3));
CREATE TABLE products (id NUMBER, name VARCHAR2(100), embedding VECTOR(768, FLOAT32));
CREATE TABLE images (id NUMBER, features VECTOR(*, *));
CREATE TABLE reviews (id NUMBER, keywords VECTOR(10000, FLOAT32, SPARSE));
ALTER TABLE employees ADD profile VECTOR(256, INT8);
ALTER TABLE employees ADD (skills VECTOR(*, FLOAT64), notes VARCHAR2(200));
ALTER TABLE products MODIFY embedding VECTOR(*, *);
