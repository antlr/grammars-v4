SELECT id, name, amount
FROM accounts AS a
INNER JOIN transactions AS b ON id = account_id
LEFT OUTER JOIN notes AS n USING (account_id)
WHERE amount > 100
ORDER BY amount DESC
LIMIT 20;
