INSERT INTO events_summary (event_date, cnt)
SELECT event_date, count()
FROM events
GROUP BY event_date
