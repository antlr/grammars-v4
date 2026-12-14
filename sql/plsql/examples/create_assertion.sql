CREATE ASSERTION IF NOT EXISTS company_must_have_a_president
CHECK (
    EXISTS (
        SELECT 'a president'
        FROM employees
        WHERE job_id = 'AD_PRES'
    )
);

CREATE ASSERTION hr.salary_within_job_limit
CHECK (
    ALL (
        SELECT job_id, salary
        FROM hr.employees
    ) emp
    SATISFY (
        EXISTS (
            SELECT 'salary within pay band'
            FROM hr.jobs job
            WHERE emp.job_id = job.job_id
            AND emp.salary BETWEEN job.min_salary AND job.max_salary
        )
    )
)
DEFERRABLE INITIALLY DEFERRED ENABLE VALIDATE;
