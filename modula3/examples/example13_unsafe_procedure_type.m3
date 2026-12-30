UNSAFE MODULE LowLevel;

TYPE
  Callback = PROCEDURE (x: INTEGER): INTEGER RAISES {ANY};
  Mask = BITS 8 FOR [0 .. 255];
  Ptr = UNTRACED REF INTEGER;

VAR
  cb: Callback;
  m: Mask;
  p: Ptr;

PROCEDURE Identity(x: INTEGER): INTEGER =
  BEGIN
    RETURN x;
  END Identity;

BEGIN
  cb := Identity;
  m := 0;
  EVAL cb(1);
END LowLevel.
