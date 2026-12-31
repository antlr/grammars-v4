INSERT OVERWRITE TABLE sales_summary
SELECT region, SUM(amount) FROM sales GROUP BY region
