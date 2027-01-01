select * from t where c1 = ?;

select * from t where c1 = ? and c2 > ?;

insert into t (a, b) values (?, ?);

insert into t (a, b) values (:1, :2);

select * from t where id = :item_id;

update items set price = :item_price * 2 where id = :item_id;

insert into items (id, name, price) values (:item_id, :item_name, :item_price);

select count(*) into :row_count from items where price > :item_price;

select iff(:flag, 'y', 'n') f, {'k': :v} obj from t;

select v:foo, v:foo.bar, x::int from t;

drop stage identifier(:stage_name);

drop stage identifier('my_stage');
