ALTER TABLE employee ADD COLUMN bonus DECIMAL(8,2);

ALTER TABLE employee DROP COLUMN bonus;

ALTER TABLE employee RENAME emp_name TO full_name;

ALTER TABLE employee ADD CONSTRAINT fk_dept FOREIGN KEY (dept_id) REFERENCES department (dept_id);
