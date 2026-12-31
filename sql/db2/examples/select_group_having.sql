SELECT d.dept_name, SUM(e.salary) AS total_salary, AVG(e.salary) AS avg_salary
FROM employee AS e
INNER JOIN department AS d ON e.dept_id = d.dept_id
GROUP BY d.dept_name;
