CREATE MATERIALIZED VIEW IF NOT EXISTS example_db.sales_by_region
COMMENT 'aggregated sales by region'
PARTITION BY region
DISTRIBUTED BY HASH(region) BUCKETS 4
REFRESH ASYNC EVERY (INTERVAL 1 DAY)
PROPERTIES (
    'replication_num' = '3'
)
AS
SELECT region, SUM(amount) AS total_amount
FROM example_db.sales_orders
GROUP BY region;
