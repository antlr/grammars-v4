LOAD DATA LOCAL INPATH '/tmp/data/sales.csv' OVERWRITE INTO TABLE sales PARTITION (year=2024, month=12)
