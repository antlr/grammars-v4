WITH top_users AS (
    SELECT user_id
    FROM events
    GROUP BY user_id
    ORDER BY count() DESC
    LIMIT 5
)
SELECT e.user_id, e.event_date, u.region
FROM events AS e
LEFT JOIN top_users AS u ON e.user_id = u.user_id
WHERE e.event_date >= toDate('2024-01-01')
ORDER BY e.event_date DESC
