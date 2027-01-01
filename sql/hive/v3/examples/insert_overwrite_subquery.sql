INSERT OVERWRITE TABLE sales_summary PARTITION (year=2024)
SELECT region, SUM(amount) AS total_amount
FROM sales
WHERE year = 2024
GROUP BY region
HAVING SUM(amount) > 500
