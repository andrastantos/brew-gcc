/* A multiply shortly before a taken branch lets fetch go idle, so the
   branch costs less (brew_stall_to_branch): the pointer increments move
   above the multiply, leaving only the accumulation between it and the
   loop's branch.  */
/* { dg-do compile } */
/* { dg-options "-O2 -mmul -mshift" } */

int
dot (const short *x, const short *y, int n)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    s += x[i] * y[i];
  return s;
}

/* { dg-final { scan-assembler {\$[a-z0-9]+ \* \$[a-z0-9]+\n\t\$[a-z0-9]+ <- \$[a-z0-9]+ \+ \$[a-z0-9]+\n\tif } } } */
