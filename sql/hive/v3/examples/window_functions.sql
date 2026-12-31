SELECT
  id,
  region,
  amount,
  SUM(amount) OVER (PARTITION BY region ORDER BY id ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS running_total,
  RANK() OVER (PARTITION BY region ORDER BY amount DESC) AS region_rank
FROM sales
