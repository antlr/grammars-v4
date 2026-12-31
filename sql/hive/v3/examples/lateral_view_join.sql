SELECT a.id, a.name, b.tag
FROM people a
LATERAL VIEW explode(a.hobbies) hobbyTable AS hobby
LEFT OUTER JOIN tags b ON a.id = b.person_id
WHERE a.active = TRUE
ORDER BY a.id
LIMIT 50
