ALTER TABLE events
    ADD COLUMN IF NOT EXISTS region String AFTER user_id,
    DROP COLUMN IF EXISTS message,
    MODIFY ORDER BY (event_date, user_id)
