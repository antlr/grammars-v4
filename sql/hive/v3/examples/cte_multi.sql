WITH regional_totals AS (
  SELECT region, SUM(amount) AS total_amount FROM sales GROUP BY region
),
top_regions AS (
  SELECT region FROM regional_totals WHERE total_amount > 1000
)
SELECT s.id, s.region, s.amount
FROM sales s
JOIN top_regions t ON s.region = t.region
