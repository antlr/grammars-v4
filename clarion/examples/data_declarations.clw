! Exercises data declarations with picture-style types and attributes.
PROGRAM

MAP
END

CustomerName    STRING(40)
CustomerId      LONG
UnitPrice       DECIMAL(9,2)
Quantity        SHORT
IsActive        BYTE
Notes           CSTRING(256)
OrderDate       DATE
OrderTime       TIME
FormattedPrice  STRING(20)
MaxItems        EQUATE(100)
Flags           BYTE,DIM(MaxItems)

    CODE

    CustomerId = 1001
    UnitPrice = 19.95
    Quantity = 3
    IsActive = TRUE
    FormattedPrice = FORMAT(UnitPrice, @N-12.2)

    RETURN
