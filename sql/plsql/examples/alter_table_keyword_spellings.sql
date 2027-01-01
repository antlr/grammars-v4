ALTER TABLE orders DROP CONSTRAINTS orders_status_ck;
ALTER TABLE orders DROP CONSTRAINTS orders_code_uk KEEP INDEX;
ALTER TABLE orders ADD CONSTRAINT orders_customer_fk FOREIGN KEY (customer_id) REFERENCING customers (customer_id);
ALTER TABLE employees ADD (manager_id NUMBER REFERENCING employees (employee_id) ON DELETE SET NULL);
CREATE TABLE order_items (order_id NUMBER REFERENCING orders (order_id) ON DELETE CASCADE, line_no NUMBER);
ALTER TABLE orders DROP COLUMN discount CASCADE CONSTRAINT;
ALTER TABLE employees SET UNUSED (bonus, commission) CASCADE CONSTRAINT;
ALTER TABLE employees DROP UNUSED COLUMN CHECKPOINT 100;
