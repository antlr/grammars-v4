ALTER TABLE employees ADD (salary NUMBER(8,2), CONSTRAINT employees_salary_ck CHECK (salary > 0));
ALTER TABLE orders ADD (CONSTRAINT orders_quantity_ck CHECK (quantity > 0), quantity NUMBER);
