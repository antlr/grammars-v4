UPDATE accounts
SET balance = balance + 50, name = 'Alice Smith'
WHERE id = 1
RETURNING id, balance;
