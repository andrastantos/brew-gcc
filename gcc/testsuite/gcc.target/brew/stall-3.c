/* Without the second scheduler the stall placement pass doesn't run.  */
/* { dg-do compile } */
/* { dg-options "-O2 -mmul -mshift -fno-schedule-insns2" } */

int
dot (const short *x, const short *y, int n)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    s += x[i] * y[i];
  return s;
}

/* { dg-final { scan-assembler-not {\$[a-z0-9]+ \* \$[a-z0-9]+\n\t\$[a-z0-9]+ <- \$[a-z0-9]+ \+ \$[a-z0-9]+\n\tif } } } */
