SELECT a.id, a.name, b.amount, t.col1
FROM orders a
LATERAL VIEW explode(a.items) t AS col1
JOIN customers b ON a.cust_id = b.id
LEFT OUTER JOIN returns r ON a.id = r.order_id
WHERE b.region = 'US'
GROUP BY a.id, a.name, b.amount, t.col1
HAVING count(*) > 1
ORDER BY a.id DESC
LIMIT 10
