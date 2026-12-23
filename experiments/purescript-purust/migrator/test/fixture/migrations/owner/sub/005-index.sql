-- migrate.after: 001-base.sql
CREATE UNIQUE INDEX IF NOT EXISTS customers_name ON customers(name);
INSERT INTO applied(name) VALUES ('index');
