MODULE Dispatch;

IMPORT Thread;

TYPE
  Animal = OBJECT END;
  Dog = Animal OBJECT END;
  Cat = Animal OBJECT END;

VAR
  a: Animal;
  mu: Thread.Mutex;
  msg: TEXT;

BEGIN
  a := NEW(Dog);

  TYPECASE a OF
  | Dog (d) => msg := "dog";
  | Cat (c) => msg := "cat";
  ELSE
    msg := "unknown";
  END;

  LOCK mu DO
    msg := msg & "!";
  END;

  WITH b = a DO
    EVAL b;
  END;
END Dispatch.
