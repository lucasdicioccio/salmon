-- migrate.after: 010-orders.sql
-- migrate.after: 011-seed.sql
CREATE OR REPLACE VIEW big_orders AS SELECT * FROM orders WHERE amount > 10;
INSERT INTO applied(name) VALUES ('tip');
