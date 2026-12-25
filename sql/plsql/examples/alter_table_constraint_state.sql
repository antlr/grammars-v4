ALTER TABLE orders ADD CONSTRAINT orders_amount_ck CHECK (amount > 0) EXCEPTIONS INTO exceptions;
ALTER TABLE orders ADD CONSTRAINT orders_customer_fk FOREIGN KEY (customer_id) REFERENCES customers (customer_id) EXCEPTIONS INTO exceptions;
ALTER TABLE employees ADD (badge_id NUMBER CONSTRAINT employees_badge_uk UNIQUE EXCEPTIONS INTO exceptions);
ALTER TABLE orders MODIFY CONSTRAINT orders_status_ck ENABLE VALIDATE EXCEPTIONS INTO exceptions;
ALTER TABLE customers ADD CONSTRAINT customers_name_uk UNIQUE (last_name, first_name) DISABLE KEEP INDEX;
ALTER TABLE orders MODIFY CONSTRAINT orders_number_uk DISABLE DROP INDEX;
ALTER TABLE customers MODIFY PRIMARY KEY DISABLE CASCADE DROP INDEX;
ALTER TABLE employees MODIFY UNIQUE (email) DISABLE KEEP INDEX;
