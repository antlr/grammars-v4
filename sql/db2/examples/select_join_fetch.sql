SELECT e.emp_id, e.emp_name, d.dept_name
FROM employee AS e
INNER JOIN department AS d ON e.dept_id = d.dept_id
WHERE e.salary > 50000
FETCH NEXT 5 ROWS ONLY;

SELECT emp_name
FROM employee
WHERE dept_id IN (SELECT dept_id FROM department WHERE dept_name = 'Engineering')
OFFSET 2 ROWS
FETCH NEXT 10 ROWS ONLY;
