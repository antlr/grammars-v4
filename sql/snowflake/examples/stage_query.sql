select $1, $2 from @mystage;

select t.$1, t.$2 from @mystage t;

select $1 from @mystage/path/ (file_format => 'myformat', pattern => '.*[.]csv') as t;

select $1 from @db.sch.mystage/data/2024/ (pattern => '.*');

select $1, metadata$filename from @~/staged/;

select $1 from @%orders;

select $1:a::string from @mystage/a.json t join u on t.$1:id = u.id;

copy into t from @mystage/a.csv;

copy into t from @mystage/dir/data.json.gz;

list @mystage/data/2024/01/;

put file:///tmp/a.csv @s/dir/ parallel=4 auto_compress=true;

copy into t from @s/dir/ pattern='.*' file_format=(type=csv) on_error=continue;
