-- migrate.after: 001-base.sql
CREATE TABLE IF NOT EXISTS orders (id serial primary key, customer int references customers(id), amount numeric not null default 0);
INSERT INTO applied(name) VALUES ('orders');
