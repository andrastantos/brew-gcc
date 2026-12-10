/* A store just before a taken branch shares the fetch restart with it
   (brew_stall_to_branch): the independent instructions after the store
   move above it, leaving one 16-bit instruction between the store and the
   loop's branch.  */
/* { dg-do compile } */
/* { dg-options "-O2" } */

int
fill (int *p, int n, int k)
{
  int s = 0, t = 0;
  for (int i = 0; i < n; i++)
    {
      p[i] = k;
      s += i;
      t ^= s;
    }
  return s + t;
}

/* { dg-final { scan-assembler {\tmem\[\$[a-z0-9]+\] <- \$[a-z0-9]+[^\n]*\n\t\$[a-z0-9]+ <- tiny \$[a-z0-9]+ \+ 4\n\tif } } } */
