-- Keywords that Snowflake doesn't reserve are names wherever a name can go.
select first, last, end, desc, format, history, metadata from t;

select a from metadata;

select h.a from history h;

select a header from t;

select a from t where a = :end;

-- The same words keep their meaning where the syntax uses them.
select a from t order by first desc nulls last;

select top 5 first from t;

select first from t limit 10;

select case when a then first else last end from t;
