% Classic C-style for loop, including break and continue.
variable total = 0;
for (variable i = 0; i < 100; i++)
{
   if (i == 50)
      break;

   if ((i mod 2) == 0)
      continue;

   total += i;
}
