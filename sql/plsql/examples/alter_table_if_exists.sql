ALTER TABLE IF EXISTS employees ADD commission NUMBER(5,2);
ALTER TABLE IF EXISTS orders ADD (shipped_date DATE, status VARCHAR2(20));
ALTER TABLE IF EXISTS customers DROP COLUMN fax;
ALTER TABLE IF EXISTS employees RENAME COLUMN phone TO phone_number;
ALTER TABLE IF EXISTS orders ADD CONSTRAINT orders_amount_ck CHECK (amount > 0);
ALTER TABLE IF EXISTS hr.employees ADD hire_date DATE;
