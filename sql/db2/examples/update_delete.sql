UPDATE employee
SET salary = salary * 1.1
WHERE dept_id = 10;

DELETE FROM employee
WHERE hire_date < '2000-01-01';
