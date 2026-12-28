-- The forms of a condition; no flag has a value, the database version is 23. The inactive branches are no PL/SQL,
-- so a wrong choice is a syntax error.
create or replace procedure cc_conditions is
begin
  $if true                                     $then null; $else this is not active $end
  $IF NOT FALSE                                $THEN null; $ELSE this is not active $END
  $if $$no_such_flag is null                   $then null; $else this is not active $end
  $if $$no_op is null or not $$no_op           $then null; $else this is not active $end
  $if not ($$debug and false)                  $then null; $else this is not active $end
  $if 10 > 9 and 2 >= 2 and 2 <= 2 and -1 < 0  $then null; $else this is not active $end
  $if 1 <> 2 and 1 != 2 and 1 ^= 2 and 1 ~= 2  $then null; $else this is not active $end
  $if 1 = 1 and 1 is not null and -0 = 0       $then null; $else this is not active $end
  $if dbms_db_version.version >= 12            $then null; $else this is not active $end
  $if sys.dbms_db_version.version = 23         $then null; $else this is not active $end
  $if not dbms_db_version.ver_le_10_2          $then null; $else this is not active $end
  $if /* a comment */ true -- and one more
  $then null; $else this is not active $end

  $if false                                    $then this is not active $else null; $end
  $if $$debug                                  $then this is not active $else null; $end
  $if not $$debug                              $then this is not active $else null; $end
  $if not ($$debug and true)                   $then this is not active $else null; $end
  $if not ($$debug or false)                   $then this is not active $else null; $end
  $if 2 < 2 or 2 > 2 or 1 >= 2 or 2 <= 1       $then this is not active $else null; $end
  $if $$debug is not null                      $then this is not active $else null; $end
  $if $$level >= 2                             $then this is not active $else null; $end
  $if $$level = null                           $then this is not active $else null; $end
  $if sys.dbms_db_version.ver_le_11            $then this is not active $else null; $end

  $if $$debug $then this is not active $elsif 1 = 1 $then null; $elsif true $then neither is this $else nor this $end
end;
/
