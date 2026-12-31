CREATE TABLE IF NOT EXISTS accounts (
    id INT PRIMARY KEY WITH (fillfactor = 90),
    name STRING NOT NULL,
    balance DECIMAL DEFAULT 0,
    doubled_balance DECIMAL AS (balance * 2) STORED,
    created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
    CONSTRAINT balance_non_negative CHECK (balance >= 0) NOT VALID,
    FAMILY f1 (id, name),
    FAMILY f2 (balance, doubled_balance, created_at),
    UNIQUE (name) NOT VALID
);
