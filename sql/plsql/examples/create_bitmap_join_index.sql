-- Table names without aliases in the FROM clause
CREATE BITMAP INDEX sales_cust_gender_bjix
   ON sales(customers.cust_gender)
   FROM sales, customers
   WHERE sales.cust_id = customers.cust_id;

-- Table aliases
CREATE BITMAP INDEX sales_cust_region_bjix
   ON sales(c.cust_region)
   FROM sales s, customers c
   WHERE s.cust_id = c.cust_id
   LOCAL NOLOGGING COMPUTE STATISTICS;

-- Schema-qualified tables and columns, several sorted columns, only some tables with an alias
CREATE BITMAP INDEX sh.sales_cust_prod_bjix
   ON sh.sales(sh.customers.cust_gender ASC, p.prod_category DESC, cust_city)
   FROM sh.sales, sh.customers, sh.products p
   WHERE sh.sales.cust_id = sh.customers.cust_id
     AND sh.sales.prod_id = p.prod_id
   TABLESPACE users;
