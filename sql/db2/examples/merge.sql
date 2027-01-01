MERGE INTO employee AS tgt
USING department AS src
ON tgt.dept_id = src.dept_id
WHEN MATCHED THEN
    UPDATE SET salary = salary * 1.05
WHEN NOT MATCHED THEN
    INSERT (emp_id, emp_name, dept_id) VALUES (99, 'New Hire', src.dept_id);
