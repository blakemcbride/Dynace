/*
  Copyright (c) 1996 Blake McBride
  All rights reserved.

  Redistribution and use in source and binary forms, with or without
  modification, are permitted provided that the following conditions are
  met:

  1. Redistributions of source code must retain the above copyright
  notice, this list of conditions and the following disclaimer.

  2. Redistributions in binary form must reproduce the above copyright
  notice, this list of conditions and the following disclaimer in the
  documentation and/or other materials provided with the distribution.

  THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
  "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
  LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
  A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
  HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
  SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
  LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
  DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
  THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
  (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
  OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/

#ifndef	_DYNL_H
#define	_DYNL_H

#ifdef _MSC_VER
#undef WINVER
#undef _WIN32_WINNT
#define WINVER		0x0501
#define _WIN32_WINNT	0x0501
#define _CRT_SECURE_NO_WARNINGS
#pragma comment(lib, "winmm.lib")
#endif

#include <stdint.h>

#ifdef __APPLE__
#include <TargetConditionals.h>
#endif

/*  What kind of machine?  */

#ifdef	_MSC_VER
#if	_MSC_VER >= 900  &&  (defined(_M_IX86) || defined(_M_X64))
#define	MSC32
#define	_INLINE_	__forceinline
#else
#define MSC16
#define	_INLINE_	__inline
#endif
#endif

#ifdef	__GNUC__
#define	_INLINE_	inline
#endif

#ifdef	__WATCOMC__
#ifdef	M_I86
#define	WATCOM16
#else
#define WATCOM32
#endif
#endif


#if	defined(__TURBOC__)  ||  defined(__BORLANDC__)
#ifdef	__MSDOS__
#define BC16
#else
#define BC32
#endif
#endif

#ifdef	__SC__		/*  Symantec C  */
#ifdef	_WIN32
#define	SYMC32
#else
#define	SYMC16
#endif
#endif

#ifndef	_INLINE_
#define	_INLINE_
#endif

#ifdef MSC32
#if _MSC_VER > 1200
#ifndef _CRT_SECURE_NO_DEPRECATE
#define _CRT_SECURE_NO_DEPRECATE
#endif
#ifndef _POSIX_
#define _POSIX_
#endif
#endif
#endif


/* int to pointer conversion  */
/* turns out, this is already defined in Windows  */
#if !defined(_MSC_VER)  &&  !defined(__WINE__)
#ifdef _M_X64
typedef long long  INT_PTR;
#else
typedef unsigned long  INT_PTR;
#endif
#endif

#if defined(_MSC_VER)
#  if _MSC_VER > 1200
#    define PTOLL(p)	((long long)(INT_PTR)p)
#  else
#    define PTOLL(p)	((INT_PTR)p)
#    define ULONG_PTR	DWORD
#    define DWORD_PTR	LPDWORD
#    define SQLLEN	SQLINTEGER
#    define SQLULEN	SQLUINTEGER
#  endif
#else
#  define PTOLL(p)	((long long)(INT_PTR)p)
#endif

#ifdef	PLAN9
#include "plan9.h"
#endif

#ifdef _WIN32
#include <windows.h>
#include <sql.h>
#include <sqlext.h>
#endif

#include <stdio.h>
/*#include <malloc.h>*/

#include <stdlib.h>
#include <setjmp.h>
#include <stdarg.h>
#include <string.h>

#if	defined(BOEHM_GC)  &&  !defined(BIGLOO)
#include "gc.h"
#define	malloc(x)	GC_malloc_ignore_off_page(x)
#define	free(x)
#define	calloc(n,s)	GC_malloc_ignore_off_page((n)*(s))
#define	realloc(p,s)	GC_realloc(p,s)
#endif

#ifdef	RTKERNEL
#ifndef	NATIVE_THREADS
#define	NATIVE_THREADS
#endif
#include "dynrtk.h"
#endif

#define	NULLOBJ	((object)0)

#ifdef	NATIVE_THREADS
#ifndef	_WIN32		/*  POSIX threads (macOS does not define __unix__)  */
	#include <pthread.h>
	typedef pthread_mutex_t			CRITICALSECTION;
	extern pthread_mutexattr_t _mutex_attr;
	#define	INITIALIZECRITICALSECTION(cs)	pthread_mutex_init(&cs, &_mutex_attr)
	#define	DELETECRITICALSECTION(cs)	pthread_mutex_destroy(&cs)
	#define	ENTERCRITICALSECTION(cs)	pthread_mutex_lock(&cs)
	#define	LEAVECRITICALSECTION(cs)	pthread_mutex_unlock(&cs)
#else
	typedef	CRITICAL_SECTION		CRITICALSECTION;
	#define	INITIALIZECRITICALSECTION(cs)	InitializeCriticalSection(&cs)
	#define	DELETECRITICALSECTION(cs)	DeleteCriticalSection(&cs)
	#define	ENTERCRITICALSECTION(cs)	EnterCriticalSection(&cs)
	#define	LEAVECRITICALSECTION(cs)	LeaveCriticalSection(&cs)
#endif
#else
	typedef	int	CRITICALSECTION;
	#define	INITIALIZECRITICALSECTION(cs)	USE(cs)
	#define	DELETECRITICALSECTION(cs)	USE(cs)
	#define	ENTERCRITICALSECTION(cs)	USE(cs)
	#define	LEAVECRITICALSECTION(cs)	USE(cs)
#endif

/*  A class pointer (X_c) is stored only after its X_initialize has fully
    built the class, and the class macros in generics.h read it with
    CLASS_LOAD.  Under native threads the pair is a release store and an
    acquire load, so a thread that sees the pointer also sees the class.  */
#if defined(NATIVE_THREADS)  &&  (defined(__GNUC__)  ||  defined(__clang__))
#define	CLASS_LOAD(v)		__atomic_load_n(&(v), __ATOMIC_ACQUIRE)
#define	PUBLISH_CLASS(v, c)	__atomic_store_n(&(v), (c), __ATOMIC_RELEASE)
#elif defined(NATIVE_THREADS)  &&  defined(_MSC_VER)
#define	CLASS_LOAD(v)		(*(object volatile *) &(v))
#define	PUBLISH_CLASS(v, c)	(MemoryBarrier(), (v) = (c))
#else
#define	CLASS_LOAD(v)		(v)
#define	PUBLISH_CLASS(v, c)	((v) = (c))
#endif

#include "findfile.h"

#ifdef	__cplusplus
extern "C"  {
#endif

/*  objects must be declared volatile because if the variable is kept in a
    register, it may not be garbage collected  */
/*  This is a problem since 'object' is also used as a function return type.
    Function return types are not allowed to use 'volatile'  */

#if	1  ||  defined(MSC32)  ||  defined(BC32)  ||  (defined(unix) && defined(i386))
typedef	struct	_Object_iv_t	 *object;
#else
typedef	struct	_Object_iv_t	 * volatile object;
#endif

/*  objrtn is used to signify functions which return objects.  It is necessary
    because some compilers (GNU) don't like function return types declared as
    volatile.   */

typedef	struct	_Object_iv_t	 *objrtn;

typedef	objrtn	(*ofun)();
typedef	int	(*ifun)();
typedef void	(*vfun)();

void	InitDynace(void *);
void	InitKernel(void *, int);
ofun	_FindMethod(object, object);
ofun	_FindMethod2(object, object, int);
objrtn	_jumpToMethod(ofun f);
void	*GetIVptr(object, object);
int	IsObj(object);
void	DynaceRegisterThread(void);

/*  Under FASTWIDE a call whose method pointer is already filled in never
    reaches the kernel, which is where a native thread is registered for the
    GC.  So the dispatch itself registers a thread the kernel doesn't know.  */
#ifdef	NATIVE_THREADS
#ifdef	_MSC_VER
extern	__declspec(thread)	int	_Dynace_thread_known;
#else
extern	__thread	int	_Dynace_thread_known;
#endif
#define	FW_REGISTER	if (_Dynace_thread_known) {} else DynaceRegisterThread();
#else
#define	FW_REGISTER
#endif
void	InitGenerics(void);
void	_IC_exec(object *);


#define DYNACE_TRACE_DONT_CARE		0
#define DYNACE_TRACE_OFF		1
#define DYNACE_TRACE_ON			2
#define DYNACE_TRACE_ALL		3

#define	_cat2_(a, b)	a##b
#define _cat_(a, b)	_cat2_(a, b)

#define Generic(x)	_cat_(x, _g)


#define InitClass(c)	c##_initialize()

#define ivPtr(x)	((ivType *) GetIVptr((x), CLASS))
#define ivsPtr		ivPtr(self)
#define accessIVs	ivType *iv = ivsPtr
#define accessIVsOf(x)	ivType *iv = ivPtr(x)

#define	GetIVs(c,x)	((c##_iv_t *) GetIVptr((x), c##_c))
#define	GetCVs(c)	((c##_cv_t *) GetIVptr(c##_c, ClassOf(c##_c)))

#define ivMethodFor(c,g,m,f)	\
	gNewMethod(Method_c, #m, c##_c, Generic(g), (ofun) m, (ofun) f)
#define cvMethodFor(c,g,m,f)	\
	gNewMethod(Method_c, #m, ClassOf(c##_c), Generic(g), (ofun) m, (ofun) f)

#define iMethodFor(c,g,m)	\
	gNewMethod(Method_c, #m, c##_c, Generic(g), (ofun) m, (ofun) m)
#define cMethodFor(c,g,m)	\
	gNewMethod(Method_c, #m, ClassOf(c##_c), Generic(g), (ofun) m, (ofun) m)

#define ClassOf(x)	(object) *((object *) (x))

/*#define	PROFILE */
	
#ifdef	PROFILE
#define	LOCAL
#else
#define	LOCAL		static
#define	PMETHOD		static
#endif

#define imeth		LOCAL
#define cmeth		LOCAL
#define ivmeth		LOCAL
#define cvmeth		LOCAL

#ifndef	PMETHOD
#define	PMETHOD		static
#endif

#define END		(object) 0

#define IsInstanceOf(i,c)	(ClassOf(i) == (c))
#define IsaMetaClass(x)		(ClassOf(x) == MetaClass_c)
#define IsaClass(x)		(IsaMetaClass(ClassOf(x)) || IsaMetaClass(x))

#define EQ(a,b)		((a) == (b))
#define NEQ(a,b)	((a) != (b))


#define tFindMethod(t, c, g, l)  (*(t (*)()) _FindMethod2(c, g, l))


/* get instance method from a class object */
#define imcPointer(c,g)  (g##_t) gFindMethod(c, Generic(g), 1)

/* get class method from a class object */
#define cmcPointer(c,g)  (g##_t) gFindMethod(ClassOf(c), Generic(g), 1)

/* get instance method from an instance object */
#define imiPointer(i,g)  (g##_t) gFindMethod(ClassOf(i), Generic(g), 1)

/* get class method from an instance object */
#define cmiPointer(i,g)  (g##_t) gFindMethod(ClassOf(ClassOf(i)), Generic(g), 1)

#define iSuper(c,g)	(*(g##_t)_FindMethod2(c, Generic(g), 2))
#define cSuper(c,g)	(*(g##_t)_FindMethod2(ClassOf(c), Generic(g), 2))
#define typedSuper(t,g)	(*tFindMethod(t, ClassOf(self), Generic(g), 2))
#define typedGeneric(t,g) 	(*(t (*)()) g)

#if 0
#define oSuper(c, g, x)	\
	((ClassOf(ClassOf(x)) == MetaClass_c) ? cSuper(c, g) : iSuper(c, g))
#else
#define oSuper(c,g,x)	(*(g##_t)_FindMethod2((ClassOf(ClassOf(x)) == MetaClass_c) ? ClassOf(c) : c, Generic(g), 2))
#endif
	
#define RespondsTo(i,g)	(gFindMethod(ClassOf(i), Generic(g), 1) != NULL)

#define RegisterVariable(v)	gRegisterMemory(Dynace_c, (void *)&v, (long) sizeof(object))

	
extern	int	_CheckObjects_;
extern	object	_LastGeneric_;		/*  last generic called  */
extern	CRITICALSECTION  _CI_CS_;	/*  used during class initialization  */


#define GetArg(type)	va_arg(_rest_, type)

/*  These macros, and YIELD, ENABLE_THREADER and LOG_* below, are written
    "if (...) {} else statement" so that an else following their use belongs
    to the user's if and not to the macro's.  */
#define ChkArg(obj, argn)						\
	if (!_CheckObjects_  ||  IsObj(obj)) {} else			\
		gInvalidObject(_LastGeneric_, argn, self)

/*  gIsKindOf on a class asks whether it is a subclass, so the test is made
    on the argument's class: a class object is not an instance of argType.  */
#define ChkArgTyp(obj, argn, argType)					\
	if (!_CheckObjects_) {} else {					\
		if (!IsObj(obj))					\
			gInvalidObject(_LastGeneric_, argn, self);	\
		if (argType)  {						\
			object	lg = _LastGeneric_;			\
			if (!gIsKindOf(ClassOf(obj), argType))		\
				gInvalidType(lg, argn, self, argType, obj); \
			_LastGeneric_ = lg;				\
		}							\
	}

#define ChkArgNul(obj, argn)           if (!(obj)) {} else ChkArg(obj, argn)

#define ChkArgTypNul(obj, argn, argType) 	\
	if (!(obj)) {} else ChkArgTyp(obj, argn, argType)


/*  Thread stuff  */


/*  thread states   */

#define NEW_THREAD		0
#define	RUNNING_THREAD		1
#define HOLD_THREAD		2
#define DONE_THREAD		3
#define EXPUNGE_THREAD		4
#define WAITING_FOR_THREAD	5
#define WAITING_FOR_SEMAPHORE	6

#define DEFAULT_PRIORITY	100

extern	volatile int	_tick_count;	/*  changed by a timer signal or callback  */
extern	int	_no_context_switch;
extern	jmp_buf	_t_start;

extern	void	(*__dynace_yield)(void);
extern	char	*(*__dynace_handler_top)(void);
extern	void	_start_threader(char *stkpos), _start_thread(void);

#define INHIBIT_THREADER	_no_context_switch++
#define ENABLE_THREADER		if (!_no_context_switch) {} else _no_context_switch--

#if 0  /*  Debugging or to disable Threads  */
#define YIELD	
#else
#define YIELD	if (_tick_count  ||  _no_context_switch) {} else (*__dynace_yield)()
#endif

/*  On 64-bit Windows, longjmp unwinds the stack with RtlUnwindEx when the
    jmp_buf's Frame field is set, which MSVC's and MinGW's setjmp do.  The
    threader jumps between threads' saved stacks, so the frames in between
    aren't the target's callers (or were just overwritten) and the unwinder
    would walk garbage.  With Frame cleared, longjmp just restores the
    registers.  */
#ifdef	_WIN64
#define	_DYNACE_NO_UNWIND(jb)	(((_JUMP_BUFFER *) (jb))->Frame = 0)
#else
#define	_DYNACE_NO_UNWIND(jb)	((void) 0)
#endif

#define StartThreader(x)		\
	_start_threader((char *) &x);	\
	if (setjmp(_t_start))		\
		_start_thread();	\
	else				\
		_DYNACE_NO_UNWIND(_t_start)


/*  End of thread specific stuff  */

#if	defined(__GNUC__)  &&  defined(__x86_64__)  &&  defined(__ELF__)
#define	DYN_X64_GENERIC
#endif

#if	defined(MSC32)
#define IGTYPE	static	__declspec(naked) 
#elif	defined(DYN_X64_GENERIC)
#define IGTYPE	static	__attribute__((naked, used))
#else
#define IGTYPE	static
#endif

#if	!defined(MSC32)  &&  !defined(__alpha)  &&  !defined(DYN_X64_GENERIC)
#define GenericBody(g)   _jumpToMethod( _FindMethod(self, Generic(g)) )
#endif

#ifdef	DYN_X64_GENERIC
/*  Strategy 1 generic on x86-64 System V (gcc/clang, ELF).  The arguments are
    in registers, so they are saved around the _FindMethod call and restored
    before jumping to the method, which then sees the original call exactly.
    That includes %al, the vector register count for variable arguments.
    216 bytes keep %rsp 16-byte aligned for the call and the movaps.  */
#define	_dyn_str2(x)	#x
#define	_dyn_str(x)	_dyn_str2(x)
#ifdef	__CET__
#define	_DYN_ENDBR	"endbr64\n\t"
#else
#define	_DYN_ENDBR
#endif
#define GenericBody(g)						\
	__asm__ (_DYN_ENDBR					\
		 "subq	$216, %rsp\n\t"				\
		 "movq	%rdi, 0(%rsp)\n\t"			\
		 "movq	%rsi, 8(%rsp)\n\t"			\
		 "movq	%rdx, 16(%rsp)\n\t"			\
		 "movq	%rcx, 24(%rsp)\n\t"			\
		 "movq	%r8, 32(%rsp)\n\t"			\
		 "movq	%r9, 40(%rsp)\n\t"			\
		 "movq	%rax, 48(%rsp)\n\t"			\
		 "movaps	%xmm0, 64(%rsp)\n\t"			\
		 "movaps	%xmm1, 80(%rsp)\n\t"			\
		 "movaps	%xmm2, 96(%rsp)\n\t"			\
		 "movaps	%xmm3, 112(%rsp)\n\t"			\
		 "movaps	%xmm4, 128(%rsp)\n\t"			\
		 "movaps	%xmm5, 144(%rsp)\n\t"			\
		 "movaps	%xmm6, 160(%rsp)\n\t"			\
		 "movaps	%xmm7, 176(%rsp)\n\t"			\
		 "movq	" _dyn_str(Generic(g)) "@GOTPCREL(%rip), %rsi\n\t" \
		 "movq	(%rsi), %rsi\n\t"				\
		 "call	_FindMethod@PLT\n\t"			\
		 "movq	%rax, %r11\n\t"				\
		 "movq	0(%rsp), %rdi\n\t"			\
		 "movq	8(%rsp), %rsi\n\t"			\
		 "movq	16(%rsp), %rdx\n\t"			\
		 "movq	24(%rsp), %rcx\n\t"			\
		 "movq	32(%rsp), %r8\n\t"			\
		 "movq	40(%rsp), %r9\n\t"			\
		 "movq	48(%rsp), %rax\n\t"			\
		 "movaps	64(%rsp), %xmm0\n\t"			\
		 "movaps	80(%rsp), %xmm1\n\t"			\
		 "movaps	96(%rsp), %xmm2\n\t"			\
		 "movaps	112(%rsp), %xmm3\n\t"			\
		 "movaps	128(%rsp), %xmm4\n\t"			\
		 "movaps	144(%rsp), %xmm5\n\t"			\
		 "movaps	160(%rsp), %xmm6\n\t"			\
		 "movaps	176(%rsp), %xmm7\n\t"			\
		 "addq	$216, %rsp\n\t"				\
		 "jmp	*%r11\n\t")
#endif

#ifdef	__alpha
#define GenericBody(g)  				\
	va_list args; va_start(args, self);             \
	_jumpToMethod( _FindMethod(self, Generic(g)) )
#endif

#ifdef	MSC32
#define GenericBody(g)					\
	_asm {	push	DWORD PTR Generic(g) }		\
	_asm {	push	DWORD PTR [esp+8] }		\
	_asm {	call	_FindMethod	 }		\
	_asm {	add	esp, 8	 }			\
	_asm {	jmp	eax }
#endif



#if 0
#ifndef	__alpha
#define defGeneric(t, g)   					\
	object	Generic(g) = (object) 0;			\
	static	t	_##g(object i, ...)			\
        {							\
		_jumpToMethod( _FindMethod(i, Generic(g)) ); 	\
	}							\
        t	(*g)(object i, ...) = _##g;
#else
#define defGeneric(t, g)                                        \
        object  Generic(g) = (object) 0;                        \
        static  t       _##g(object i, ...)                     \
        {                                                       \
                va_list args; va_start(args, i);                \
                _jumpToMethod( _FindMethod(i, Generic(g)) );    \
        }                                                       \
        t       (*g)(object i, ...) = _##g;
#endif
#endif /* 0 */

#define externGeneric(t, g)					\
	extern	object	Generic(g);				\
	extern	t	(*g)(object i, ...);



#define InitGeneric(x)	Generic(x) = gNewGeneric(GenericFunction_c, #x, x)


#if 0 /* DPP_FASTWIDE  */

typedef	struct  {
	object	fill1;
	unsigned short fill2, fill3;
}	*OHead;

#define	ClassID(c)		*(int *)((OHead)(c) + 1)
#define	MethCache(g)		(*(ofun **)((OHead)Generic(g) + 1))
#define	MethodPointer(g, obj)	MethCache(g)[ClassID(ClassOf(obj))]


#if	DPP_STRATEGY > 2
inline	void	gInvalidObject(object self, int argn, object arg1);
#endif

#if	DPP_STRATEGY <= 2
void	(*gInvalidObject)(object self, int argn, object arg1);
#endif


#define FW_GENERIC(g) 						\
	FW_REGISTER						\
	YIELD;	/*  before the check: the switch may dispose self  */	\
	if (_CheckObjects_)  {					\
		if (!IsObj(self))				\
			gInvalidObject(Generic(g), 1, self);	\
		_LastGeneric_ = Generic(g);			\
	}							\
	if (!(_meth_ = MethodPointer(g, self)))			\
		MethodPointer(g, self) = _meth_ = _FindMethod(self, Generic(g))
	

#endif

#if	DPP_FASTWIDE

/*  The fill fields must match Object_iv_t (kernel/Object.iv); the field after
    them is the first instance variable of Behavior (id) or GenericFunction (mc).  */

typedef	struct  {
	objrtn	fill1;
	unsigned short fill2, fill3;
	unsigned long fill4;
	int	id;
}	*CHead;

typedef	struct  {
	objrtn	fill1;
	unsigned short fill2, fill3;
	unsigned long fill4;
	ofun	*mc;
}	*GHead;

#define	MethodPointer(g, obj)   \
        ((GHead)Generic(g))->mc[((CHead)ClassOf(obj))->id]

#if	DPP_STRATEGY > 2
inline	void	gInvalidObject(object self, int argn, object arg1);
#endif

#if	DPP_STRATEGY <= 2
extern	void	(*gInvalidObject)(object self, int argn, object arg1);
#endif

/*  _FindMethod fills the method pointer slot, except while tracing is on,
    so a traced call always reaches it.  */

#ifndef	SMALL_FW

#define FW_GENERIC(g) 						\
	FW_REGISTER						\
	YIELD;	/*  before the check: the switch may dispose self  */	\
	if (_CheckObjects_)  {					\
		if (!IsObj(self))				\
			gInvalidObject(Generic(g), 1, self);	\
		_LastGeneric_ = Generic(g);			\
	}							\
	if (!(_meth_ = MethodPointer(g, self)))			\
		_meth_ = _FindMethod(self, Generic(g))

#else

#define FW_GENERIC(g) 						\
	FW_REGISTER						\
	if (!(_meth_ = MethodPointer(g, self)))			\
		_meth_ = _FindMethod(self, Generic(g))

#endif	

#endif



#ifndef  Talloc
#if	0 && defined(WIN32)
extern	void  *_Dynace_malloc( long nbytes );
extern	void  *_Dynace_calloc( long size, long nelem );
extern	void  _Dynace_free( void *cp );
extern	void  *_Dynace_realloc(void  *cp, long nbytes );

#define	malloc(n)	_Dynace_malloc(n)
#define	calloc(a, b)	_Dynace_calloc((a), (b))
#define	realloc(a,b)	_Dynace_realloc((a), (b))
#define	free(x)		_Dynace_free(x)

#endif

extern	void	*Chkmem(void *, char *, int);
#define	 Talloc(t)   (t *) Chkmem(malloc(sizeof(t)), __FILE__, __LINE__)
#define	 Tcalloc(t)  (t *) Chkmem(calloc(1, sizeof(t)), __FILE__, __LINE__)
#define	 Tnalloc(t,n)   (t *) Chkmem(malloc((n) * sizeof(t)), __FILE__, __LINE__)
#define	 Tncalloc(t,n)  (t *) Chkmem(calloc((size_t)(n), sizeof(t)), __FILE__, __LINE__)
#define  Tnrealloc(t,n,b) (t *) Chkmem(realloc((void*)(b), (n) * sizeof(t)), __FILE__, __LINE__)

#endif

#define	StackAlloc(c)	gStackAlloc(c, alloca(gInstanceSize(c)))

/*  Exception Handling code  */

extern object (*__dynace_signal)(object);

extern object _catchKind(object *, object);

extern	long	_SIG1, _SIG2;

/*  The signature is volatile so that clearing it is never dropped as a
    store to a variable about to go out of scope:  the handler search finds
    contexts by reading the stack.  */

typedef struct HandlerCtx_s {
	volatile long	sig1;
	volatile long	sig2;
	object	(*rstrt)(object);
	object	value;
	volatile unsigned long	seq;	/*  order of creation:  see _dynace_handler_seq  */
	jmp_buf unwind;
}	HandlerCtx;

/*  Each handler context is numbered as it is set up, and a signal goes to
    the live one with the highest number, the innermost.  Their places on
    the stack don't tell:  two blocks in one function are two variables of
    one frame, in whatever order the compiler puts them.  (The count is
    kept by the kernel, per thread under native threads, so that a program
    need not be compiled with the library's thread option to use it.)  */
extern	unsigned long	_dynace_handler_seq(void);

/*  A handler is in effect while its HandlerCtx carries the signature, which
    the end of the block clears.  Leaving the block any other way (break,
    continue, goto, return) must clear it too, or a later signal would find
    the dead handler and jump into a block that is no longer running.  With
    gcc and clang that is automatic.  With other compilers, write
    leaveHandling; before such a statement.  (A longjmp out of the block is
    not covered by either.)  */

#if defined(__GNUC__)  ||  defined(__clang__)
static	__inline__	void	_dynace_ctx_end(HandlerCtx *c)
{
	c->sig1 = c->sig2 = 0;
}
#define	_DYNACE_CTX_ATTR	__attribute__((cleanup(_dynace_ctx_end)))
#else
#define	_DYNACE_CTX_ATTR
#endif

#define leaveHandling	(__ctx.sig1 = __ctx.sig2 = 0)

#define withRestartHandling(fn)			\
{						\
    HandlerCtx __ctx _DYNACE_CTX_ATTR;		\
    __ctx.sig1  = _SIG1;			\
    __ctx.sig2  = _SIG2;			\
    __ctx.rstrt = fn;				\
    __ctx.seq   = _dynace_handler_seq();	\
    __ctx.value = Condition;			\
    if (setjmp(__ctx.unwind) == 0) {
    
#define onError					\
    }						\
    else {					\
	__ctx.sig1 = 0;				\
	__ctx.sig2 = 0;

#define endHandling				\
	if (__ctx.value != NULL)		\
	    (*__dynace_signal)(__ctx.value);	\
    }						\
    __ctx.sig1 = 0;				\
    __ctx.sig2 = 0;				\
    __ctx.value = NULL;				\
} (void)0

#define callNextRestart		((object (*)(object))1)
#define catchKind(cls)		_catchKind(&__ctx.value, cls)
#define declineHandling(cond)	(__ctx.value = cond)

#define withHandling		withRestartHandling(NULL)

#define withUnwindProtect	withRestartHandling(callNextRestart)

#define onUnwind				\
	__ctx.value = NULL;			\
    }						\
    {						\
	__ctx.sig1 = 0;				\
	__ctx.sig2 = 0;

#define endUnwind endHandling



/*  from the Stream class  */
extern	object	stdoutStream_o, stdinStream_o, stderrStream_o;
extern	object	traceStream_o;
#define stdoutStream	(stdoutStream_o ? stdoutStream_o : (File_initialize(), stdoutStream_o))
#define stdinStream	(stdinStream_o ? stdinStream_o : (File_initialize(), stdinStream_o))
#define stderrStream	(stderrStream_o ? stderrStream_o : (File_initialize(), stderrStream_o))
#define traceStream	(traceStream_o ? traceStream_o : (File_initialize(), traceStream_o))


/* used by XMLNode  */
#ifndef	ELEMENT_NODE
#define	ELEMENT_NODE			1
#define	ATTRIBUTE_NODE			2
#define	TEXT_NODE			3
#define	CDATA_SECTION_NODE		4
#define	PROCESSING_INSTRUCTION_NODE	7
#define	COMMENT_NODE			8
#define	DOCUMENT_NODE			9
#define	DOCUMENT_TYPE_NODE		10
#endif


extern	object	SchemeClassSurrogate;
extern	object	JavaCallbackClassSurrogate;
extern	object	JavaScriptClassSurrogate;

extern	void	Scheme_init_base(void);
extern	void	Scheme_init_app(void);

extern	void	JavaScript_init_base(void);
extern	void	JavaScript_init_app(void);
 


/*  Used by Hash  */

#define BIG_INT		(sizeof(int) > 2 ? 320000001.0 : 32001.0)


//#if !defined(unix) && !defined(__APPLE__)  &&  !defined(vms) && !defined(__WATCOMC__) && _M_IX86 < 300 && !defined(__MWERKS__)  &&  !defined(__COSMIC__)  &&  !defined(PLAN9)  &&  !defined(__MINGW32__)  &&  !defined(__minix)
//#define _HUGE_	huge
//#else
#define _HUGE_
//#endif

/* macro to make believe a variable is used to keep picky compilers happy  */
#define USE(x)		(void) x

#ifdef	__alpha
#define vPrintf		fix_vPrintf
#define vSprintf	fix_vSprintf
#endif

#define	MAKE_REST(lst)		\
	va_list	_rest_;		\
	va_start(_rest_, lst)

#define	RESET_REST   va_end(_rest_)

	
#define LOG_MODE_NONE	0
#define LOG_MODE_FILE	1
#define LOG_MODE_STDOUT	2
#define LOG_MODE_STDERR	3
#define LOG_MODE_BOTH	4

#define LOG_LEVEL_NONE	0
#define LOG_LEVEL_FATAL	1
#define LOG_LEVEL_ERROR	2
#define LOG_LEVEL_WARN	3
#define LOG_LEVEL_INFO	4
#define LOG_LEVEL_DEBUG	5
#define LOG_LEVEL_ALL	6

#define	LOG_ALL(logger, msg)	if (!(logger)) {} else gLoggerMessage(logger, LOG_LEVEL_ALL, __FILE__, __LINE__, msg)
#define	LOG_DEBUG(logger, msg)	if (!(logger)) {} else gLoggerMessage(logger, LOG_LEVEL_DEBUG, __FILE__, __LINE__, msg)
#define	LOG_INFO(logger, msg)	if (!(logger)) {} else gLoggerMessage(logger, LOG_LEVEL_INFO, __FILE__, __LINE__, msg)
#define	LOG_WARN(logger, msg)	if (!(logger)) {} else gLoggerMessage(logger, LOG_LEVEL_WARN, __FILE__, __LINE__, msg)
#define	LOG_ERROR(logger, msg)	if (!(logger)) {} else gLoggerMessage(logger, LOG_LEVEL_ERROR, __FILE__, __LINE__, msg)
#define	LOG_FATAL(logger, msg)	if (!(logger)) {} else gLoggerMessage(logger, LOG_LEVEL_FATAL, __FILE__, __LINE__, msg)


#if	defined(__WATCOMC__)  &&  defined(__cplusplus)
#pragma warning 472 9
#endif

#ifdef	__cplusplus
}
#endif


#endif  /*  _DYNL_H  */





