ALTER TABLE employees MODIFY annual_salary AS (salary * 13);
ALTER TABLE employees MODIFY (full_name AS (last_name || ' ' || first_name));
ALTER TABLE employees MODIFY annual_salary NUMBER(10, 2) AS (salary * 12);
ALTER TABLE employees MODIFY full_name GENERATED ALWAYS AS (UPPER(first_name || ' ' || last_name)) VIRTUAL;
ALTER TABLE employees MODIFY (commission_pct DEFAULT 0, annual_salary AS (salary * 12 + 1000));
