CREATE INVERTED INDEX IF NOT EXISTS idx_accounts_jsonb
    ON accounts (name)
    STORING (balance)
    WHERE balance > 0;

CREATE UNIQUE VECTOR INDEX idx_accounts_vec ON accounts (name);
