WITH high_earners (emp_id, emp_name, salary) AS (
    SELECT emp_id, emp_name, salary
    FROM employee
    WHERE salary > 60000
)
SELECT emp_id, emp_name, salary
FROM high_earners
WHERE salary > 0;

SELECT emp_name FROM employee WHERE dept_id = 10
UNION ALL
SELECT dept_name FROM department WHERE dept_id = 20;
