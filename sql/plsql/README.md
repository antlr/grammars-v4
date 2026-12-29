# PL/SQL grammar

This grammar is for recognizing the latest version of PL/SQL.

## Authors

Various

## Reference

Oracle� Database; Database PL/SQL Language Reference [html](https://docs.oracle.com/en/database/oracle/oracle-database/26/lnpls/index.html) [pdf](https://docs.oracle.com/en/database/oracle/oracle-database/26/lnpls/database-pl-sql-language-reference.pdf)

SQL Language Reference [html](https://docs.oracle.com/en/database/oracle/oracle-database/26/sqlrf/index.html)

Oracle's SQL*Plus�
User's Guide and Reference [html](https://docs.oracle.com/en/database/oracle/oracle-database/26/sqpug/index.html#SQL*Plus%C2%AE)

[wikipedia](https://en.wikipedia.org/wiki/PL/SQL)

* [pldb](http://pldb.io/concepts/pl-sql)

## Conditional compilation and SQL*Plus
Oracle handles SQL*Plus commands (`SET`, `PROMPT`, `EXEC`, `&name`) and conditional compilation (`$IF`, `$ERROR`) before the
compiler sees the code. The grammar does the same: the lexer base class runs `PlSqlPreprocessor` before the first token.
The removed text becomes spaces, so positions do not change.

`$$debug` in a condition is a flag. Its value comes from `PLSQL_CCFLAGS` in Oracle and from the lexer here. Without a value it is
`NULL`, so `$IF $$debug` takes the `$ELSE` branch. `DBMS_DB_VERSION` is version 23. To change that, before the lexer is used:
`lexer.setPlsqlCcflags("debug:true, dbms_db_version.version:19")`.

## Issues
* The grammar is ambiguous, but generally performs well.

## Performance
<img src="./times.svg">
<a href="/sql/plsql/data.zip">data.zip</a>
<a href="/sql/plsql/te.sh">te.sh</a>
<a href="/sql/plsql/gr.sh">gr.sh</a>
