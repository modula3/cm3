#ifdef __cplusplus
extern "C"
#endif
int p507_sum (int (*f)(int), int a, int b, int c, int n)
{
  int i, s = 0;
  for (i = 0; i < n; ++i)
    s += f (i) + a + 2 * b + 3 * c;
  return s;
}
