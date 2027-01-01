ALTER TABLE example_db.sales_orders
ADD COLUMN discount DECIMAL(10, 2) DEFAULT '0.00',
MODIFY COLUMN amount DECIMAL(12, 2),
RENAME sales_orders_new;
