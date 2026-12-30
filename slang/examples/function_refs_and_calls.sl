% Function references with '@', nested calls, and ternary expressions.
define apply(f, x)
{
   return (@f)(x);
}

define double_it(x)
{
   return x * 2;
}

variable result = apply(&double_it, 21);
variable max_val = (result > 40) ? result : 40;
variable msg = strcat("result=", string(result));
