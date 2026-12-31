#include "m3core.h"
#ifdef __cplusplus
extern "C" {
#endif

M3_NO_INLINE INTEGER GCC_ATTRIBUTE_NO_OPT UnwindTest_NoOpt (ADDRESS a) CLANG_ATTRIBUTE_NO_OPT
{
  return *(volatile unsigned char*)&a;
}

struct TAE2AE58E;
typedef struct TAE2AE58E *Main__State;

/* This proved too difficult to write in Modula-3 due to clang optimizations. */
M3_NO_INLINE void GCC_ATTRIBUTE_NO_OPT UnwindTest_Rec(Main__State s, INTEGER volatile * n, INTEGER volatile*volatile* local, INTEGER Depth, void (*walk)(Main__State)) CLANG_ATTRIBUTE_NO_OPT
{
  INTEGER volatile here = *n;
  local[*n] = &here;
  here = here + 1;
  if (here == Depth+1) walk(s);
  else UnwindTest_Rec(s, &here, local, Depth, walk);
}

#define PROC(x) {(ADDRESS)x, #x},

RT0__Proc UnwindTest_ProcInfo[] = {
  PROC (UnwindTest_Rec)
  {0,0}
};

#undef PROC

RT0__Module UnwindTest_ModuleInfo = {
  0, /* file */
  0, /* type_cells */
  0, /* type_cell_ptrs */
  0, /* full_rev */
  0, /* partial_rev */
  UnwindTest_ProcInfo, /* proc_info */
  0, /* try_scopes RTExStack.Scope */
  0, /* var_map RTTypeMap.T */
  0, /* gc_map reduced RTTypeMap.T */
  0, /* imports */
  0, /* link_state 0=unlinked 1=linking 2=linked */
  0, /* binder */
  3, /* gc_flags 0=none 1=gen 2=inc 3=both */
};

/* returns ADDRESS, as every binder does in C (m3core.h, RT0__Binder) */
ADDRESS UnwindTest_Binder(GCC_ATTRIBUTE_UNUSED INTEGER mode)
{
  return (ADDRESS)&UnwindTest_ModuleInfo;
}

/* for RTProcedureSRC.FromPC
* We should do this for all extern functions. */
void UnwindTest_Init(void)
{
  RTLinker__AddUnit((RT0__Binder)UnwindTest_Binder);
}

#ifdef __cplusplus
}
#endif
