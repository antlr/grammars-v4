WITH defaults AS (
    SELECT 1 AS starting_balance
)
INSERT INTO accounts (id, name, balance)
VALUES (1, 'Alice', 100), (2, 'Bob', 200)
RETURNING id;
