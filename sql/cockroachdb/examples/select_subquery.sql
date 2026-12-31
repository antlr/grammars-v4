SELECT id, name
FROM accounts
WHERE id IN (
    SELECT account_id
    FROM transactions
    WHERE amount > 1000
);
