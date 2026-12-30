SELECT user_id, tag
FROM user_tags
LEFT ARRAY JOIN tags AS tag
WHERE tag != ''
ORDER BY user_id
LIMIT 10
