DECLARE
  ids sys.odcinumberlist := sys.odcinumberlist(1);
BEGIN
  FORALL i IN 1 .. 1 SAVE EXCEPTIONS
    DELETE FROM plan_table WHERE plan_id = ids(i);
  DBMS_OUTPUT.PUT_LINE(SQL%BULK_EXCEPTIONS.COUNT());
END;
/
