WITH recent AS (
    SELECT id, amount FROM sales WHERE dt > '2026-01-01'
)
SELECT r.id, r.amount
FROM recent r
WHERE r.amount > (SELECT AVG(amount) FROM sales)
