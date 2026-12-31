CREATE TABLE IF NOT EXISTS example_db.sales_orders
(
    order_id BIGINT NOT NULL,
    customer_id BIGINT NOT NULL,
    order_date DATE NOT NULL,
    amount DECIMAL(10, 2) DEFAULT '0.00',
    region VARCHAR(64) NOT NULL
)
ENGINE=olap
DUPLICATE KEY(order_id, customer_id)
COMMENT 'sales orders fact table'
PARTITION BY RANGE(order_date) (
    PARTITION p202301 VALUES LESS THAN ('2023-02-01'),
    PARTITION p202302 VALUES LESS THAN ('2023-03-01')
)
DISTRIBUTED BY HASH(order_id) BUCKETS 10
PROPERTIES (
    'replication_num' = '3',
    'storage_medium' = 'SSD'
);
