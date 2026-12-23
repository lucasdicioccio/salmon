-- migrate.after: 001-ext.sql
CREATE SCHEMA IF NOT EXISTS audit;
GRANT ALL ON SCHEMA audit TO PUBLIC;
