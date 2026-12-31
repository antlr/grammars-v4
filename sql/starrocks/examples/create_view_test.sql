CREATE OR REPLACE VIEW example_db.high_value_orders (order_id, amount)
COMMENT 'orders above threshold'
AS
SELECT order_id, amount
FROM example_db.sales_orders
WHERE amount > 1000;
