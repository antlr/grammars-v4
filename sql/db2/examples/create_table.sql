CREATE TABLE employee
    emp_id INTEGER NOT NULL,
    emp_name VARCHAR(50) NOT NULL,
    salary DECIMAL(10,2),
    hire_date DATE,
    CONSTRAINT pk_employee PRIMARY KEY (emp_id)
    NOT LOGGED INITIALLY;

CREATE TABLE department
    dept_id INTEGER NOT NULL,
    dept_name VARCHAR(30) NOT NULL,
    CONSTRAINT pk_department PRIMARY KEY (dept_id)
    COMPRESS YES;
