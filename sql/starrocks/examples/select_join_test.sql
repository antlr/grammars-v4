SELECT o.order_id, o.amount, c.customer_name
FROM example_db.sales_orders AS o
INNER JOIN example_db.customers AS c
    ON o.customer_id = c.customer_id
WHERE o.amount > (
    SELECT AVG(amount) FROM example_db.sales_orders
)
ORDER BY o.amount DESC
LIMIT 10;
