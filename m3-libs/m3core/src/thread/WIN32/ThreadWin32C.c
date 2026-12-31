/* Copyright (C) 1994, Digital Equipment Corporation               */
/* All rights reserved.                                            */
/* See the file COPYRIGHT for a full description.                  */
/*                                                                 */
/* Portions Copyright 1996-2000, Critical Mass, Inc.               */
/* See file COPYRIGHT-CMASS for details.                           */

#include "m3core.h"

#ifdef _MSC_VER
#ifdef __cplusplus
#pragma warning(disable:4611) /* setjmp interaction with destructors is not portable */
#endif
#endif

#include <assert.h>
#include <malloc.h>
#include <setjmp.h>
#include <stddef.h>
#include <stdlib.h>
#include <string.h>
#include <windows.h>

/* Even in year 2026 these are not always defined (I386_MINGW). */
#ifdef _X86_
#ifndef CONTEXT_EXCEPTION_ACTIVE
#define CONTEXT_EXCEPTION_ACTIVE    0x08000000
#endif
#ifndef CONTEXT_EXCEPTION_REQUEST
#define CONTEXT_EXCEPTION_REQUEST   0x40000000
#endif
#ifndef CONTEXT_EXCEPTION_REPORTING
#define CONTEXT_EXCEPTION_REPORTING 0x80000000
#endif
#endif
M3_STATIC_ASSERT (CONTEXT_EXCEPTION_ACTIVE    == 0x08000000);
M3_STATIC_ASSERT (CONTEXT_EXCEPTION_REQUEST   == 0x40000000);
M3_STATIC_ASSERT (CONTEXT_EXCEPTION_REPORTING == 0x80000000);

#if 0
//#include <stdio.h>
#include <stdlib.h>
#undef assert
#define assert(expr) ((expr) || (ThreadWin32_AssertFailed(__FILE__, __LINE__, #expr), 0))
void ThreadWin32_AssertFailed(const char* file, unsigned long line, const char* expr)
{
	char buffer[1024] = { 0 };
	DWORD length = (DWORD)wsprintfA(buffer,  "assert failed:%s(%lu) %s\n", __FILE__, __LINE__, expr);
	WriteFile(GetStdHandle(STD_ERROR_HANDLE), buffer, length, &length, 0);
	OutputDebugStringA(buffer);
	if (IsDebuggerPresent()) DebugBreak();
	abort();
}
#endif

/* const is extern const in C, but static const in C++,
 * but gcc gives a warning for the correct portable form "extern const" */
#if defined(__cplusplus) || !defined(__GNUC__)
#define EXTERN_CONST extern const
#else
#define EXTERN_CONST const
#endif

#ifdef __cplusplus
extern "C" {
#endif

/*-------------------------------------------------------------------------*/
/* context */

#if defined(_ARM_) || defined(_ARM64_)
#define STACK_REGISTER Sp
#define PC_REGISTER Pc
#elif defined(_AMD64_) || defined(_ARM64EC_)
#define STACK_REGISTER Rsp
#define PC_REGISTER Rip
#elif defined(_X86_)
#define STACK_REGISTER Esp
#define PC_REGISTER Eip
#elif defined(_IA64_)
#define STACK_REGISTER Rsp
#define PC_REGISTER StIIP
#else
#error unknown architecture
#endif

void* ThreadWin32__StackPointerFromContext(CONTEXT* context)
{
  assert(context);
  assert(context->STACK_REGISTER);
  return (void*)context->STACK_REGISTER;
}

/* The collector looks for references in all the registers of a stopped thread
   that may hold one.  Those include the vector registers: memmove copies
   through them, so a thread stopped while it copies an array of references
   may have some there and nowhere else.

   CONTEXT has the 16-byte ones.  The rest of YMM and ZMM is beyond CONTEXT,
   where only InitializeContext can make room for it.  That and the functions
   it goes with came with Windows 7 SP1, so they are looked up. */

#ifdef _X86_
#ifndef CONTEXT_EXTENDED_REGISTERS
#define CONTEXT_EXTENDED_REGISTERS 0x00010020
#endif
#define M3_CONTEXT_FLAGS (CONTEXT_CONTROL | CONTEXT_INTEGER | CONTEXT_EXTENDED_REGISTERS)
#define M3_CONTEXT_XSTATE 0x00010040
#elif defined(_AMD64_)
#define M3_CONTEXT_FLAGS (CONTEXT_CONTROL | CONTEXT_INTEGER | CONTEXT_FLOATING_POINT)
#define M3_CONTEXT_XSTATE 0x00100040
#else
#define M3_CONTEXT_FLAGS (CONTEXT_CONTROL | CONTEXT_INTEGER | CONTEXT_FLOATING_POINT)
#endif

#ifdef M3_CONTEXT_XSTATE

/* bits of the feature mask: the high halves of YMM0-15, the high halves of
   ZMM0-15, and ZMM16-31 */
#define M3_XSTATE_FIRST 2
#define M3_XSTATE_LAST  7
#define M3_XSTATE_MASK  ((1 << 2) | (1 << 6) | (1 << 7))

typedef DWORD64 (WINAPI * PFN_GetEnabledXStateFeatures)(void);
typedef BOOL (WINAPI * PFN_InitializeContext)(void*, DWORD, PCONTEXT*, DWORD*);
typedef BOOL (WINAPI * PFN_SetXStateFeaturesMask)(PCONTEXT, DWORD64);
typedef BOOL (WINAPI * PFN_GetXStateFeaturesMask)(PCONTEXT, DWORD64*);
typedef void* (WINAPI * PFN_LocateXStateFeature)(PCONTEXT, DWORD, DWORD*);

static PFN_InitializeContext     pInitializeContext;
static PFN_SetXStateFeaturesMask pSetXStateFeaturesMask;
static PFN_GetXStateFeaturesMask pGetXStateFeaturesMask;
static PFN_LocateXStateFeature   pLocateXStateFeature;
static DWORD64 xstateFeatures; /* those to ask for; 0 if none */

/* Called for the first thread, before there is another, and not while threads
   are stopped: one of them might hold the loader's lock. */
static void ThreadWin32__InitXState(void)
{
    static BOOL done;
    HMODULE kernel32;
    PFN_GetEnabledXStateFeatures getEnabled;

    if (done)
        return;
    done = TRUE;
    kernel32 = GetModuleHandleA("kernel32.dll");
    if (!kernel32)
        return;
    getEnabled = (PFN_GetEnabledXStateFeatures)GetProcAddress(kernel32, "GetEnabledXStateFeatures");
    pInitializeContext = (PFN_InitializeContext)GetProcAddress(kernel32, "InitializeContext");
    pSetXStateFeaturesMask = (PFN_SetXStateFeaturesMask)GetProcAddress(kernel32, "SetXStateFeaturesMask");
    pGetXStateFeaturesMask = (PFN_GetXStateFeaturesMask)GetProcAddress(kernel32, "GetXStateFeaturesMask");
    pLocateXStateFeature = (PFN_LocateXStateFeature)GetProcAddress(kernel32, "LocateXStateFeature");
    if (getEnabled && pInitializeContext && pSetXStateFeaturesMask
            && pGetXStateFeaturesMask && pLocateXStateFeature)
        xstateFeatures = getEnabled() & M3_XSTATE_MASK;
}

#endif /* M3_CONTEXT_XSTATE */

/* The block that holds a context starts with its own address just before the
   context, for DeleteContext: InitializeContext aligns the context, so it
   may not be at the start of what it is given. */
#define M3_CONTEXT_HEADER 64

PCONTEXT ThreadWin32__NewContext(void)
{
    /* 0x300 to workaround Windows 7 pre-SP1 bug
       GetThreadContext fails when using pageheap due to buffer overrun */
    typedef union {
        CONTEXT a;
        unsigned char b[0x300];
    } CONTEXT300;
    DWORD size = sizeof(CONTEXT300);
    PCONTEXT context;
    char* block;

#ifdef M3_CONTEXT_XSTATE
    ThreadWin32__InitXState();
    if (xstateFeatures)
    {
        /* fails, and gives the size */
        DWORD xsize = 0;
        pInitializeContext(NULL, M3_CONTEXT_FLAGS | M3_CONTEXT_XSTATE, NULL, &xsize);
        if (xsize > size)
            size = xsize;
    }
#endif
    block = (char*)HeapAlloc(GetProcessHeap(), HEAP_ZERO_MEMORY, M3_CONTEXT_HEADER + size);
    if (!block)
        return NULL;
    context = (PCONTEXT)(block + M3_CONTEXT_HEADER);
#ifdef M3_CONTEXT_XSTATE
    if (xstateFeatures
            && !pInitializeContext(block + M3_CONTEXT_HEADER, M3_CONTEXT_FLAGS | M3_CONTEXT_XSTATE,
                                   &context, &size))
    {
        HeapFree(GetProcessHeap(), 0, block);
        return NULL;
    }
#endif
    ((char**)context)[-1] = block;
    context->ContextFlags = M3_CONTEXT_FLAGS;
    return context;
}

/* The registers of a suspended thread, for the collector (#1742).

   A 32-bit thread under WOW64 can be stopped while it runs WOW64's 64-bit
   code, for instance on its way into a system call after it has left
   32-bit code but before its 32-bit registers have been saved.
   GetThreadContext then returns the 32-bit registers saved the previous
   time: a traced reference that the thread holds only in EBX, ESI, EDI or
   EBP is missed, and the collector moves or frees its referent.

   With CONTEXT_EXCEPTION_REQUEST, Windows says whether the context can be
   trusted: it sets CONTEXT_EXCEPTION_REPORTING, and also
   CONTEXT_EXCEPTION_ACTIVE when the thread was stopped in such a place.
   In 1.77 million suspensions of a thread calling SetEvent in a loop
   (Windows 11, x64), 23,076 contexts were stale, and every one came with
   CONTEXT_EXCEPTION_ACTIVE; with CONTEXT_SERVICE_ACTIVE alone (in a
   system call, including a thread blocked in one indefinitely) or no flag
   (in 32-bit code) the registers were current.  So the collector resumes
   a thread stopped with CONTEXT_EXCEPTION_ACTIVE and tries again, as it
   does for one that is allocating (SuspendOthers).  The stale registers
   are not on the thread's 32-bit stack either, so scanning more of the
   stack would not find them.

   ContextFlags is set for every call: GetThreadContext writes it back. */

BOOL ThreadWin32__GetContext(HANDLE thread, CONTEXT* context)
{
    /* Only WOW64 gives stale registers, so the flag is asked for only on
       Win32.  Elsewhere it would add a retry that nothing needs, and a
       thread that stayed in exception dispatch (under a debugger, say)
       could keep the collector retrying. */
    context->ContextFlags = (M3_CONTEXT_FLAGS
#ifndef _WIN64
                             | CONTEXT_EXCEPTION_REQUEST
#endif
                             );
#ifdef M3_CONTEXT_XSTATE
    /* GetThreadContext writes the mask back too */
    if (xstateFeatures)
    {
        context->ContextFlags |= M3_CONTEXT_XSTATE;
        if (!pSetXStateFeaturesMask(context, xstateFeatures))
            return FALSE;
    }
#endif
    return GetThreadContext(thread, context);
}

/* Whether the registers from ThreadWin32__GetContext are the thread's
   current ones (see above). */

BOOL ThreadWin32__ContextIsCurrent(CONTEXT* context)
{
    const DWORD stale = CONTEXT_EXCEPTION_REPORTING | CONTEXT_EXCEPTION_ACTIVE;
    return (context->ContextFlags & stale) != stale;
}

void ThreadWin32__DeleteContext(void** p)
{
	void* q = *p;
	*p = 0;
    if (q)
        HeapFree(GetProcessHeap(), 0, ((char**)q)[-1]);
}

/*-------------------------------------------------------------------------*/
/* process stopped and live stack and registers (garbage collection) */

/* p, the collector's callback, is a Modula-3 PROCEDURE (start, limit:
   ADDRESS), and ADDRESS is char* in C: p is declared and called with that
   type, the one the callee is defined with. */

/* A thread can be stopped while its stack is growing: its stack pointer
   has already moved into the guard page below the committed stack, but it
   has not yet touched that page.  Reading the page from the collector would
   raise the guard-page exception in the collector's thread, and would also
   disarm the guard, so the stopped thread's stack could no longer grow
   (#1287).  An armed guard page has never been written, so it holds nothing
   to scan: start above it.

   Return the first address at or above top that is not in a guard page. */

static char* ThreadWin32__SkipGuardPages(char* top, char* stackEnd)
{
  MEMORY_BASIC_INFORMATION info = { 0 };

  while (top < stackEnd)
  {
    ZeroMemory(&info, sizeof(info));
    if (VirtualQuery(top, &info, sizeof(info)) == 0
        || info.State != MEM_COMMIT
        || (info.Protect & PAGE_GUARD) == 0)
      break;
    top = (char*)info.BaseAddress + info.RegionSize;
  }
  return (top < stackEnd) ? top : stackEnd;
}

/* Check that a stopped thread's stack, from where the scan starts up to
   stackEnd, is committed memory of that thread's stack.  If not, describe
   what was found and abort, instead of faulting inside NoteStackLocations
   with no clue why. */

static void ThreadWin32__PutText(char** out, const char* s)
{
  while (*s)
    *(*out)++ = *s++;
}

static void ThreadWin32__PutHex(char** out, UINT_PTR v)
{
  int i = { 0 };
  ThreadWin32__PutText(out, "0x");
  for (i = (int)sizeof(v) * 8 - 4; i >= 0; i -= 4)
    *(*out)++ = "0123456789abcdef"[(v >> i) & 15];
}

static void ThreadWin32__PutField(char** out, const char* name, UINT_PTR v)
{
  ThreadWin32__PutText(out, name);
  ThreadWin32__PutHex(out, v);
}

static void ThreadWin32__CheckStackRange(
    char* stackStart,
    char* stackEnd,
    char* top,
    CONTEXT* context)
{
  const char* problem = { 0 };
  char* a = top;
  MEMORY_BASIC_INFORMATION info = { 0 };
  char buffer[1024] = { 0 };
  char* out = buffer;
  DWORD length = { 0 };

  if (top < stackStart || top > stackEnd)
    problem = "stack pointer is outside the thread's stack";
  else
  {
    while (a < stackEnd)
    {
      ZeroMemory(&info, sizeof(info));
      if (VirtualQuery(a, &info, sizeof(info)) == 0)
      {
        problem = "VirtualQuery failed";
        break;
      }
      if (info.State != MEM_COMMIT)
      {
        problem = "range includes uncommitted memory";
        break;
      }
      if (info.Protect & (PAGE_GUARD | PAGE_NOACCESS))
      {
        problem = "range includes a guard or no-access page";
        break;
      }
      a = (char*)info.BaseAddress + info.RegionSize;
    }
  }
  if (!problem)
    return;

  ThreadWin32__PutText(&out, "\n*** ThreadWin32: bad stack range for a stopped thread: ");
  ThreadWin32__PutText(&out, problem);
  ThreadWin32__PutField(&out, "\n***   sp ", (UINT_PTR)context->STACK_REGISTER);
  ThreadWin32__PutField(&out, " scan from ", (UINT_PTR)top);
  ThreadWin32__PutField(&out, " pc ", (UINT_PTR)context->PC_REGISTER);
  ThreadWin32__PutField(&out, " ContextFlags ", (UINT_PTR)context->ContextFlags);
  ThreadWin32__PutField(&out, "\n***   stackStart ", (UINT_PTR)stackStart);
  ThreadWin32__PutField(&out, " stackEnd ", (UINT_PTR)stackEnd);
  ThreadWin32__PutField(&out, " collector thread ", (UINT_PTR)GetCurrentThreadId());
  if (top >= stackStart && top <= stackEnd)
  {
    ThreadWin32__PutField(&out, "\n***   region at ", (UINT_PTR)a);
    ThreadWin32__PutField(&out, ": base ", (UINT_PTR)info.BaseAddress);
    ThreadWin32__PutField(&out, " size ", (UINT_PTR)info.RegionSize);
    ThreadWin32__PutField(&out, " allocation ", (UINT_PTR)info.AllocationBase);
    ThreadWin32__PutField(&out, " state ", (UINT_PTR)info.State);
    ThreadWin32__PutField(&out, " protect ", (UINT_PTR)info.Protect);
  }
  else
  {
    ZeroMemory(&info, sizeof(info));
    VirtualQuery(top, &info, sizeof(info));
    ThreadWin32__PutField(&out, "\n***   region at sp: base ", (UINT_PTR)info.BaseAddress);
    ThreadWin32__PutField(&out, " size ", (UINT_PTR)info.RegionSize);
    ThreadWin32__PutField(&out, " allocation ", (UINT_PTR)info.AllocationBase);
    ThreadWin32__PutField(&out, " state ", (UINT_PTR)info.State);
    ThreadWin32__PutField(&out, " protect ", (UINT_PTR)info.Protect);
  }
  ThreadWin32__PutText(&out, "\n");
  WriteFile(GetStdHandle(STD_ERROR_HANDLE), buffer, (DWORD)(out - buffer), &length, 0);
  abort();
}

void ThreadWin32__ProcessStopped(
    char* stackStart,
    char* stackEnd,
    CONTEXT* context,
    void (*p)(char* start, char* limit))
{
  volatile char assertReadable = { 0 };
  char* top = { 0 };

  /* stack bounds are not yet set or have been cleared;
     therefore the thread either doesn't yet have any traced
     references or no longer has any */

  if (!stackStart || !stackEnd)
      return;

  /* process stack */

  assert(context);
  assert(stackStart < stackEnd);
  /* assert(stack_grows_down); */
  top = (char*)context->STACK_REGISTER;
  assert(top <= stackEnd);
  assert(top);
  if (top >= stackStart)
    top = ThreadWin32__SkipGuardPages(top, stackEnd);
  ThreadWin32__CheckStackRange(stackStart, stackEnd, top, context);
  assertReadable = *(volatile char*)(stackEnd - 1);
  p(top, stackEnd);

 /* process registers */

#ifdef _X86_
  p((char*)&context->Edi, (char*)&context->Eip); /* carefully pick out just a few registers */
  p((char*)context->ExtendedRegisters, (char*)context->ExtendedRegisters + sizeof(context->ExtendedRegisters));
#else
  p((char*)context, (char*)(context + 1)); /* just do the whole thing */
#endif

#ifdef M3_CONTEXT_XSTATE
  if (xstateFeatures)
  {
    DWORD64 present = 0;
    if (pGetXStateFeaturesMask(context, &present)) /* the others are all zero */
    {
      DWORD i;
      for (i = M3_XSTATE_FIRST; i <= M3_XSTATE_LAST; ++i)
      {
        DWORD length = 0;
        char* start;
        if (!((present & xstateFeatures) >> i & 1))
          continue;
        start = (char*)pLocateXStateFeature(context, i, &length);
        if (start)
          p(start, start + length);
      }
    }
  }
#endif

    /* ?? handle register stack; don't know if this is correct ?? */

#ifdef _IA64_
  top = (char*)context->RsBSP;
  assert(stackEnd <= top);
  p(stackEnd, top);
#endif
}

void ThreadWin32__ProcessLive(char *bottom, void (*p)(char *start, char *limit))
{
  // Wrap in struct to avoid warning about taking address of array.
  struct {
    jmp_buf jb;
  } s;

  if (setjmp(s.jb) == 0) /* save registers to stack */
#ifdef _IA64_
    longjmp(s.jb, 1); /* flush register windows */
  else
#endif
  {
#ifdef __GNUC__
    char* top = (char*)__builtin_alloca(1);
#else
    char* top = (char*)_alloca(1);
#endif
    assert(bottom);
    if (top < bottom)
        p(top, bottom);
    else if (top > bottom)
        p(bottom, top);
    p((char*)&s, (char*)(1 + &s));
#ifdef _IA64_
#error ia64?
    p(bottom, __getReg(?)); /* bsp? bspstore? try numbers until we find it? */
#endif
  }
}

/*-------------------------------------------------------------------------*/
/* variables and initialization/cleanup */

/* implementing variables in C greatly increase debuggability (symbols work) */

/* m3_uint32_t, not DWORD: ThreadWin32.i3 declares these UINT32. */
#define threadIndex ThreadWin32__threadIndex

m3_uint32_t threadIndex = (m3_uint32_t)TLS_OUT_OF_INDEXES;
CRITICAL_SECTION ThreadWin32__activeLock;   /* global lock for list of active threads */
CRITICAL_SECTION ThreadWin32__slotLock;     /* global lock for thread slots table which maps untraced to traced */
CRITICAL_SECTION ThreadWin32__heapLock;
CRITICAL_SECTION ThreadWin32__perfLock;
CRITICAL_SECTION ThreadWin32__initLock;
CRITICAL_SECTION ThreadWin32__joinLock;     /* the lock of every T's join Condition */
CRITICAL_SECTION ThreadWin32__heapWaitMutexLock;     /* the lock of HeapWaitMutex */
CRITICAL_SECTION ThreadWin32__heapWaitConditionLock; /* the lock of HeapWaitCondition */

EXTERN_CONST m3_uint32_t ThreadWin32__TLS_OUT_OF_INDEXES = (m3_uint32_t)TLS_OUT_OF_INDEXES;
EXTERN_CONST m3_uint32_t ThreadWin32__WAIT_OBJECT_0 = (m3_uint32_t)WAIT_OBJECT_0;
EXTERN_CONST m3_uint32_t ThreadWin32__WAIT_TIMEOUT = (m3_uint32_t)WAIT_TIMEOUT;
EXTERN_CONST m3_uint32_t ThreadWin32__CREATE_SUSPENDED = (m3_uint32_t)CREATE_SUSPENDED;
EXTERN_CONST m3_uint32_t ThreadWin32__DUPLICATE_SAME_ACCESS = (m3_uint32_t)DUPLICATE_SAME_ACCESS;
EXTERN_CONST m3_uint32_t ThreadWin32__INFINITE = (m3_uint32_t)INFINITE;

#if 1

/* Previously the size of CRITICAL_SECTION is exposed in Modula-3,
 * and paired with a boolean for on-demand initialization.
 * This was efficient, however required rewriting "windows.h"
 * in Modula-3 and is less abstracted than the pthread code.
 */

PCRITICAL_SECTION
ThreadWin32__NewCriticalSection(void)
{
    PCRITICAL_SECTION p = (PCRITICAL_SECTION)HeapAlloc(GetProcessHeap(), HEAP_ZERO_MEMORY, sizeof(*p));
    if (p)
        InitializeCriticalSection(p);
    return p;
}

void
ThreadWin32__DelCriticalSection(
    PCRITICAL_SECTION * a
    )
{
    PCRITICAL_SECTION b;
    if (!a) return;
    b = *a;
    *a = 0;
    if (!b) return;
    DeleteCriticalSection(b);
    HeapFree(GetProcessHeap(), 0, b);
}

#endif

/* A thread that has made no GDI or USER call is not a GUI thread and has
 * no GDI batch to flush.  Calling GdiFlush would make it a GUI thread
 * (a win32k system call converts the caller), and a GUI thread is much
 * slower to exit: with Join returning once the closure has returned, a
 * loop of Fork and Join then ran ahead of the exiting threads, and
 * thousands piled up (on I386, until Fork failed).  IsGUIThread(FALSE)
 * only reads the thread's state. */
void
__cdecl
ThreadWin32__GdiFlushIfGUI(void)
{
    if (IsGUIThread(FALSE))
        GdiFlush();
}

void
ThreadWin32__GetStackBounds(
    PBYTE* start,
    PBYTE* end
    )
{
    MEMORY_BASIC_INFORMATION info = { 0 };
    VirtualQuery(&info, &info, sizeof(info));
    *start = (PBYTE)info.AllocationBase;
    *end = (PBYTE)info.BaseAddress + info.RegionSize;
}

#if 0
void ThreadWin32__Cleanup(void)
{
    DeleteCriticalSection(&ThreadWin32__activeLock);
    DeleteCriticalSection(&ThreadWin32__heapLock);
    DeleteCriticalSection(&ThreadWin32__perfLock);
    DeleteCriticalSection(&ThreadWin32__slotLock);

    if (threadIndex != TLS_OUT_OF_INDEXES)
    {
        TlsFree(threadIndex);
        threadIndex = TLS_OUT_OF_INDEXES;
    }
}

/*-------------------------------------------------------------------------*/

BOOL WINAPI DllMain(HANDLE DllHandle, DWORD Reason, PVOID Static)
{
    switch (Reason)
    {
    case DLL_THREAD_DETACH:
        break;

    case DLL_THREAD_ATTACH:
        /* SetActivation belongs here (and allocating it) */
        break;

    case DLL_PROCESS_DETACH:
        if (Static)
            return TRUE; /* no need for any cleanup */
        ThreadWin32__Cleanup();

    case DLL_PROCESS_ATTACH:
        /* Module initializers belong here */.
        return !!ThreadWin32__InitC();
    }

    return TRUE;
}

#endif

/*-------------------------------------------------------------------------*/

#ifdef __cplusplus
} /* extern "C" */
#endif
