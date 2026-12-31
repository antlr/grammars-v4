CREATE VIEW IF NOT EXISTS high_value_sales (id, region, amount) COMMENT 'sales over 1000'
AS SELECT id, region, amount FROM sales WHERE amount > 1000
