/* C side of p470: integers narrower than a register across the C
   boundary.  Each function trusts the convention: an argument the caller
   must extend (to 32 bits on x86-64 and Apple arm64, to 64 bits on s390x)
   is used as it arrives, and so is a result the callee must extend. */
#ifdef __cplusplus
extern "C" {
#endif
long long XN_sc(signed char x) { return x; }
long long XN_uc(unsigned char x) { return x; }
long long XN_ss(short x) { return x; }
long long XN_us(unsigned short x) { return x; }
long long XN_si(int x) { return x; }
long long XN_ui(unsigned x) { return x; }
long long XN_bo(unsigned char x) { return x; }
long long XN_ch(unsigned char x) { return x; }
long long XN_csc(signed char (*f)(void)) { return f(); }
long long XN_cuc(unsigned char (*f)(void)) { return f(); }
long long XN_css(short (*f)(void)) { return f(); }
long long XN_cus(unsigned short (*f)(void)) { return f(); }
long long XN_csi(int (*f)(void)) { return f(); }
long long XN_cui(unsigned (*f)(void)) { return f(); }
long long XN_cbo(unsigned char (*f)(void)) { return f(); }
long long XN_cch(unsigned char (*f)(void)) { return f(); }
long long XN_args(long (*f)(signed char, unsigned char, short, unsigned short,
                       int, unsigned, unsigned char, unsigned char))
{
  return f(-4, 252, -400, 65000, -70000, 4000000000u, 1, 'q');
}
int XN_rsi(long x) { return (int) x; }
signed char XN_rsc(long x) { return (signed char) x; }
#ifdef __cplusplus
}
#endif
