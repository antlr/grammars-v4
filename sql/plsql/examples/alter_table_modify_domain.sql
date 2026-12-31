ALTER TABLE customers MODIFY (email) ADD DOMAIN email_address;
ALTER TABLE customers MODIFY (city, country) ADD DOMAIN city_country;
ALTER TABLE employees MODIFY (email) ADD DOMAIN hr.email_address;
ALTER TABLE employees MODIFY (email) DROP DOMAIN;
ALTER TABLE customers MODIFY (email) DROP DOMAIN PRESERVE CONSTRAINTS;
ALTER TABLE customers MODIFY (city, country) DROP DOMAIN;
ALTER TABLE customers MODIFY (email VARCHAR2(200)) ADD DOMAIN email_address;
