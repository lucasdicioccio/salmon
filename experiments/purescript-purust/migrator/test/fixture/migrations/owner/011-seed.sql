-- migrate.after: 001-base.sql
-- migrate.after: sub/005-index.sql
INSERT INTO customers(name) VALUES ('zoé') ON CONFLICT DO NOTHING;
INSERT INTO applied(name) VALUES ('seed');
