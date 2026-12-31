create table if not exists sales (id int, amount dec, region string) partitioned by (dt string, country string) clustered by (id) into 4 buckets stored as orc location '/warehouse/sales'
