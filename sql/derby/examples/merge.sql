merge into t1 as tgt using t2 as src on tgt.c1 = src.c1 when matched then update set c2 = src.c2 when not matched and src.c1 > 0 then insert (c1, c2) values (src.c1, src.c2);
merge into t1 using t2 on t1.c1 = t2.c1 when matched then delete;
