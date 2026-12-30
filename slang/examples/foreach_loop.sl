% foreach over an array, with and without a "using" clause.
variable arr = [1, 2, 3, 4, 5];

foreach arr
{
   variable value = $1;
}

variable assoc = Assoc_Type[Integer_Type];
foreach assoc using ("keys", "values")
{
   variable k = $1;
   variable v = $2;
}
