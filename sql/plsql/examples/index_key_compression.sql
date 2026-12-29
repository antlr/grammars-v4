ALTER TABLE orders ADD CONSTRAINT orders_customer_date_uk UNIQUE (customer_id, order_date) USING INDEX COMPRESS;
ALTER TABLE customers ADD CONSTRAINT customers_name_uk UNIQUE (last_name, first_name) USING INDEX COMPRESS TABLESPACE users;
CREATE INDEX orders_customer_status_ix ON orders (customer_id, status) COMPRESS;
ALTER INDEX employees_dept_job_ix REBUILD COMPRESS;
CREATE INDEX orders_status_date_ix ON orders (status, order_date) COMPRESS ADVANCED LOW;
ALTER INDEX orders_customer_status_ix REBUILD COMPRESS ADVANCED HIGH;
