CREATE TABLE IF NOT EXISTS events
(
    event_date Date,
    event_id UInt64,
    user_id UInt64,
    message String
)
ENGINE = ReplacingMergeTree()
PARTITION BY toYYYYMM(event_date)
ORDER BY (event_date, event_id)
