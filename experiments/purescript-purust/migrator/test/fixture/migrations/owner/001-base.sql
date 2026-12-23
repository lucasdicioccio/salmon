CREATE TABLE IF NOT EXISTS customers (id serial primary key, name text not null);
CREATE TABLE IF NOT EXISTS applied (n serial primary key, name text);
GRANT SELECT ON customers TO reader;
INSERT INTO applied(name) VALUES ('base');
