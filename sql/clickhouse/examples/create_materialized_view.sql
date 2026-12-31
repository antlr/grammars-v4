CREATE MATERIALIZED VIEW IF NOT EXISTS events_mv
TO events_summary
AS SELECT event_date, count() AS cnt
FROM events
GROUP BY event_date
