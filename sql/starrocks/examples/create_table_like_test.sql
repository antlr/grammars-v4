CREATE TABLE example_db.sales_orders_backup
DISTRIBUTED BY HASH(order_id) BUCKETS 10
LIKE example_db.sales_orders;
