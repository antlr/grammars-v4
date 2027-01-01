UPSERT INTO accounts (id, name, balance)
VALUES (1, 'Alice', 500)
RETURNING id, balance;
