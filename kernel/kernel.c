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


#if (defined(__linux__)  ||  defined(__CYGWIN__))  &&  !defined(_GNU_SOURCE)
#define _GNU_SOURCE	/*  pthread_getattr_np  */
#endif

#include "generics.h"

#if defined(_WIN32)   //  32 or 64 bit Windows (MSVC or MinGW)
#include <windows.h>   // needed for GC and the stack bounds
#endif

#include <string.h>
#include <stdint.h>
#include <limits.h>

#if !defined(__COSMIC__)  &&  !defined(PLAN9)
#include <time.h>
#if	defined(_M_IX86) || defined(_M_X64)
#include <dos.h>
#endif
#endif

#if	defined(_M_IX86) || defined(_M_X64)
#include <signal.h>
#include <setjmp.h>
/*#define	USE_SIGNAL*/
#endif

/*  #define	NO_CACHE  */

#if defined(NATIVE_THREADS) &&  !defined(_WIN32)
pthread_mutexattr_t _mutex_attr;
#endif

#define ALIGN2

/*  The GC stores a byte offset into an object's instance variables, halved
    (offsets are always even), in the unsigned short Object_iv_t.siz.  */
#define MAX_IV_SIZE	(2L * 65535L)
#define ALIGNMENT (2)

#ifdef	BC32
#pragma inline
#endif

#if	(defined(_M_IX86)  ||  defined(_M_X64)  ||  defined(__APPLE__))  &&  !defined(BOEHM_GC)
#define	HEAP_HAS_HOLES
extern	void  *_Dynace_malloc( long nbytes );
extern	void  *_Dynace_calloc( long size, long nelem );
extern	void  _Dynace_free( void *cp );
extern	void  *_Dynace_realloc(void  *cp, long nbytes );
extern	void  _Dynace_malloc_init(void);

#define	malloc(n)	_Dynace_malloc(n)
#define	calloc(a, b)	_Dynace_calloc((a), (b))
#define	realloc(a,b)	_Dynace_realloc((a), (b))
#define	free(x)		_Dynace_free(x)
#endif

#include "kernels.h"

#include "Object.iv"

#include "Method.iv"

#include "GenericFunction.iv"

#include "Behavior.iv"


/*  keep list of global memory ranges that should be marked during garbage
    collection.  */

typedef	struct	memory_range  {	
	struct	memory_range	*next;
	struct	memory_range	*prev;
	void	*beg;
	long	size;
}	GMR;

#define set_class(a, b)		a->cls = b

#define SCIV(x)	((Behavior_iv_t *) ((object)(x) + 1))  /* Behavior_iv_t IVs */


#ifdef	ALIGN4	/* align 4 bytes */
#define EVEN(x)		((((intptr_t)(x) + 3) >> 2) << 2)
#else		/*  align to pointer size so objects and their pointer IVs are naturally aligned  */
#define EVEN(x)		((((x) + sizeof(void *) - 1) / sizeof(void *)) * sizeof(void *))
#endif

/*  Objects start on an EVEN() boundary (heap blocks are at least that aligned,
    stack objects are naturally aligned), so no other address can be an object.  */
#if	defined(SEGMENTED_MEMORY)
#define	MISALIGNED(p)	0	/*  16-bit far pointers: offset alignment not checked  */
#elif	defined(ALIGN4)
#define	MISALIGNED(p)	((intptr_t)(p) & 3)
#else
#define	MISALIGNED(p)	((intptr_t)(p) & (sizeof(void *) - 1))
#endif

/*  The GC scans conservatively at 2-byte steps, so a probed slot may be
    misaligned.  memcpy keeps those accesses defined (it is a plain move on x86).  */
#define	SLOT_GET(a)	(memcpy(&slot_tmp_, (a), sizeof(object)), slot_tmp_)
#define	SLOT_PUT(a, v)	(slot_tmp_ = (v), memcpy((a), &slot_tmp_, sizeof(object)))

/*  Conservative scans (GC stack marking, exception-handler lookup, _IsObj)
    deliberately read memory that may not belong to an object, so they are
    not instrumented by AddressSanitizer.  */
#if defined(__has_attribute)
#if __has_attribute(no_sanitize_address)
#define	NO_SANITIZE_ADDRESS	__attribute__((no_sanitize_address))
#endif
#endif
#ifndef	NO_SANITIZE_ADDRESS
#define	NO_SANITIZE_ADDRESS
#endif

/*  An address on the real stack below the caller's frame, to start a scan
    of the caller's stack.  Under AddressSanitizer a local whose address is
    taken may live on a separate "fake stack", so &local can't be used.  */
#if	defined(__GNUC__)  ||  defined(__clang__)
static	__attribute__((noinline))	char	*stack_here(void)
{
	return (char *) __builtin_frame_address(0);
}
#define	STACK_HERE(v)	stack_here()
#else
/*  The address of a parameter won't do:  with MSVC its home slot is above
    the caller's return address, so the registers the caller saved on entry
    (which may hold the only reference to an object) would lie below the
    start of the scan.  A local of a function the caller calls is below the
    caller's whole frame.  */
#ifdef	_MSC_VER
__declspec(noinline)
#endif
static	char	*stack_here(void)
{
	volatile char	here = 0;
	char	*volatile p = (char *) &here;

	return p;
}
#define	STACK_HERE(v)	stack_here()
#define	SPILL_REGISTERS		/*  gGC saves the registers in its frame  */
#endif

//#define     ENABLE_CHECK_FREE_LIST   // for debugging

int	_CheckObjects_ = 1;		/*  turn object checking on/off  */

object	_LastGeneric_ = NULL;		/*  last generic function called  */

int	_no_context_switch = 0;   /*  if set inhibits all context switching */

volatile int	_tick_count = 1;	/*  decremented by the timer signal or callback  */

CRITICALSECTION  _CI_CS_;		/*  used during class initialization  */

long	_SIG1;	       		/*  Exception handler signature  */
long	_SIG2;


#if	defined(__WATCOMC__)  &&  defined(__cplusplus)
extern	"C"	void	(*__dynace_yield)(void) = NULL;
extern	"C"	char	*(*__dynace_handler_top)(void) = NULL;
#else
void	(*__dynace_yield)(void) = NULL;
char	*(*__dynace_handler_top)(void) = NULL;	/*  set by the green threader  */
#endif


static	int	TRACES = DYNACE_TRACE_OFF;	/*  turn tracing off/on		*/
static	object	MCL = NULL;		/*  master class list		*/
static	object	MGL = NULL;		/*  master generic function list  */
static	object	MML = NULL;		/*  master method list		*/
static	int	CID = 0;		/*  next class id		*/
static	int	GID = 0;		/*  next generic id		*/
static	int	Crows = 199;		/*  cache rows (generics)	*/
static	int	Ccols = 59;		/*  cache cols (classes)	*/
static	long	SIG1 = 0L;		/*  class signatures		*/
static	long	SIG2;
static	char	*StackBeg;		/*  pointer to the beginning of the stack  */
static	GMR	*LGMR = NULL;		/*  list of GMR's  		*/
static	GMR	*FGMR = NULL;		/*  free GMR objects		*/
static	int	NUM_CLASSES;		/*  number of classes (max)     */
static	unsigned long	ObjectSN;  	/*  Object Serial Number	*/

static	CRITICALSECTION  MCL_CS;  	/*  and CID  */
static	CRITICALSECTION  MGL_CS;  	/*  and GID  */
static	CRITICALSECTION  MML_CS;
static	CRITICALSECTION  GMR_CS;
static	CRITICALSECTION	 GC_CS;
static	CRITICALSECTION	 CMU_CS;	/*  used for CMU & ObjectSN	*/
static	int	GC_running;		/*  a gGC is in progress (GC_CS held)  */

/*  The top (highest address) of the current thread's stack.  StackBeg only
    bounds the main thread's stack; with native threads each thread finds its
    own on first use.  NULL if it can't be determined.  */
#ifdef	NATIVE_THREADS
#if	defined(_MSC_VER)
#define	THREAD_LOCAL	__declspec(thread)
#else
#define	THREAD_LOCAL	__thread
#endif
static	THREAD_LOCAL	char	*ThreadStackTop;
THREAD_LOCAL	int	_Dynace_thread_known;	/*  registered:  see FW_REGISTER in dynl.h  */
static	THREAD_LOCAL	char	*ThreadStackLow;	/*  NULL if unknown  */
static	char	*thread_stack_top(void);
#define	STACK_TOP()	(ThreadStackTop ? ThreadStackTop : thread_stack_top())
#define	STACK_LOW()	ThreadStackLow
#else
static	char	*StackLow;		/*  low end of the stack, NULL if unknown  */
#define	STACK_TOP()	StackBeg
#define	STACK_LOW()	StackLow
#endif

/*  Is p, an address in the current frame, known to be off this thread's
    own stack?  Code may run on a coroutine or signal stack; nothing between
    such a frame and the top of the thread's stack can be relied on, or even
    read.  */
#define	OFF_STACK(p)	(STACK_LOW()  &&  (char *) (p) < STACK_LOW()  ||	\
			 STACK_TOP()  &&  (char *) (p) > STACK_TOP())

/*  With native threads gGC stops every other thread that runs Dynace code
    while it marks.  A thread registers itself the first time it dispatches or
    allocates (or by calling DynaceRegisterThread) and is removed when it
    exits.  On POSIX systems a registered thread is stopped by a signal
    (DYNACE_GC_SIGNAL) whose handler waits until the GC is done marking, so
    a registered thread must not block that signal.  On Windows it is
    suspended.  */
#if	defined(NATIVE_THREADS)  &&  !defined(BOEHM_GC)  &&  !defined(SEGMENTED_MEMORY)  &&  \
	(defined(_WIN32)  ||  defined(__unix__)  ||  defined(__APPLE__))
#define	STOP_THE_WORLD
#endif

#ifdef	STOP_THE_WORLD

#ifdef	_WIN32
#include <windows.h>
#else
#include <pthread.h>
#include <signal.h>
#include <setjmp.h>
#include <errno.h>
#include <fcntl.h>
#include <unistd.h>
#ifndef	DYNACE_GC_SIGNAL
#ifdef	SIGPWR
#define	DYNACE_GC_SIGNAL	SIGPWR
#else
#define	DYNACE_GC_SIGNAL	SIGXCPU
#endif
#endif
#endif

typedef	struct	_thread_rec  {
	struct	_thread_rec	*next;
	char	*top;			/*  top of the thread's stack	*/
	char	*low;			/*  its lowest address, or NULL	*/
	char	* volatile sp;		/*  its stack pointer while stopped  */
	volatile int	stop_req;	/*  the GC has asked it to stop	*/
	void	* volatile hazard;	/*  method cache it is reading	*/
#ifdef	_WIN32
	HANDLE	h;
#else
	pthread_t	tid;
#endif
}	ThreadRec;

static	ThreadRec	*Threads;	/*  registered threads (THR_CS)	*/
static	CRITICALSECTION	 THR_CS;
static	THREAD_LOCAL	ThreadRec	*MyThread;
static	volatile int	World_stopped;
static	THREAD_LOCAL	int	Marking;	/*  this thread is gGC, with the world stopped  */
static	int	Stw_ready;		/*  InitKernel has set things up  */

LOCAL	void	register_thread(void);
LOCAL	void	init_stop_the_world(void);
LOCAL	int	unscannable_thread(void);
LOCAL	void	stop_world(void);
LOCAL	void	mark_threads(void);
LOCAL	void	start_world(void);
#define	REGISTER_THREAD()	do { if (!MyThread  &&  Stw_ready) register_thread(); } while (0)

#else
#define	REGISTER_THREAD()	do { } while (0)
#endif

/*  Keeps the compiler from reordering stores across it, for structures the
    GC walks while other threads are stopped at arbitrary instructions.  */
#if	defined(NATIVE_THREADS)  &&  (defined(__GNUC__)  ||  defined(__clang__))
#define	COMPILER_BARRIER()	__asm__ __volatile__("" ::: "memory")
#elif	defined(NATIVE_THREADS)  &&  defined(_MSC_VER)
#define	COMPILER_BARRIER()	MemoryBarrier()
#else
#define	COMPILER_BARRIER()
#endif


/*  storage statistic variables  */

/*  Byte counts are long long because long is 32 bits on Win64; the
    methods that report them return a long, so they saturate at LONG_MAX.  */
static	long long	MBU = 0;	/*  max bytes used by objects after GC	*/
static	long long	GBA = -1;	/*  garbage buffer area		        */
static	long long	CMU = 0;	/*  current memory usage by objects     */
static	long long	MSU = 0;	/*  maximum storage used by objects     */
static	long	NGC = 0L;		/*  number of garbage collections	*/

#define cache_entry(g, c)		g + c

extern	object	Object_c, Behavior_c, Class_c, MetaClass_c;
extern	object	GenericFunction_c, Method_c, Dynace_c;

static	object	metaObject, metaClass, metaBehavior, metaMetaClass;
static	object	metaMethod, metaGenericFunction;


/*  object status flags  */

#define OBJ_FREE	0x8000
#define OBJ_USED	0x4000
#define OBJ_MARKED	0x2000
#define OBJ_MASK	(OBJ_FREE | OBJ_USED | OBJ_MARKED)

/*  object allocation types  */

#define	ALLOC_HEAP	0x1000
#define	ALLOC_STACK	0x0800
#define	ALLOC_MASK	(ALLOC_HEAP | ALLOC_STACK)

#define	ALL_MASK	(OBJ_MASK | ALLOC_MASK)

#define GMR_BLOCK_SIZE	20


/*  Maximum number of immediate (not including inherited) superclasses per
    class.  Arbitrarly set to an unrealisticly large number which should
    never be reached.
*/

#define MIS	20



/*  Local function declarations   */

LOCAL	void add_ptr(char *p,size_t len);
LOCAL	struct memory_range *new_gmr(void);
LOCAL	void free_gmr(struct memory_range *gmr);
LOCAL	void extend_storage(Behavior_iv_t *cv);
LOCAL	objrtn Behavior_im_gNew(object self);
LOCAL	void mk_subclass_link(object sc,object c);
LOCAL	void set_superclass(object obj,object sc);
LOCAL	char *strsave(char *x);
LOCAL	void new_class(object c,Behavior_iv_t *cv,char *name);
LOCAL	objrtn defClass(object cls,char *name,int effective_iv_size,int direct_iv_size,int nipib);
LOCAL  objrtn GenericFunction_cm_gNewGeneric(object self, char *name, void *fp);
LOCAL  objrtn GenericFunction_cm_gGetAll(object self);
LOCAL	objrtn Method_cm_gNewMethod(object self, char *name, object cls, object generic, ofun methf, ofun methf2);
LOCAL	objrtn Dynace_cm_gSetMemoryBufferArea(object self,long sz);
LOCAL	Method_iv_t *find_method(object generic,object cls,int level, object *mo);
LOCAL	struct _iv_offset_def_list *mk_sciv_list(struct _iv_offset_def_list *v,object sc);
LOCAL	void remove_dup_sc(struct _iv_offset_def_list *v);
LOCAL	int calc_offsets(struct _iv_offset_def_list *v);
LOCAL	objrtn Object_im_gDispose(object self);
LOCAL	void Dynace_cm_gMarkObject(object self,object obj);
LOCAL	void Dynace_cm_gMarkRange(object self,char _HUGE_ **from ,char _HUGE_ **to );
LOCAL	void rebuild_free_list(Behavior_iv_t *cv,int is);
LOCAL	void doom_unmarked(void);
LOCAL	void dispose_doomed(void);
LOCAL	void get_mem_stats(void);
LOCAL	objrtn Dynace_cm_gGC(object self);
LOCAL	void *Dynace_cm_gRegisterMemory(object self,void *beg,long size);
/*LOCAL	void Dynace_cm_gRemoveAllRegisteredMemory(object self); */
LOCAL	void Dynace_cm_gRemoveRegisteredMemory(object self,void *p);
LOCAL	void *Dynace_cm_gChangeRegisteredMemory(object self,void *p,void *beg,long size);
#ifdef	BOEHM_GC
LOCAL	void dispose_boehm_gc(object obj, void *p);
#endif

#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
LOCAL	void create_cache(int rows,int cols);
LOCAL	void rebuild_class_indexes(void);
LOCAL	void rebuild_generic_indexes(void);
LOCAL	objrtn Dynace_cm_gResizeMethodCache(object self,int classes,int generics);
LOCAL	void cache_add(int row,int col,object generic,object cls,int level,object meth);
#else
LOCAL	objrtn Dynace_cm_gResizeMethodCache(object self,int classes,int generics);
#endif

#if	(defined(_M_IX86) || defined(_M_X64))  &&  !defined(BOEHM_GC)    /*  routines located in win32gm.c  */
extern int _is_heap_base(char* p);
extern void _register_global_memory(void);
#endif


void	*Chkmem(void *p, char *file, int line)
{
	char	buf[256];

	if (!p)  {
		snprintf(buf, sizeof(buf), "\nDynace: Out of memory in %s at line %d.\n", file, line);
		gError(Dynace_c, buf);
	}
	return p;
}

#ifdef	SEGMENTED_MEMORY


typedef	struct  _sl  {		/*  keep list of segment and ranges allocated */
	unsigned	seg;
	unsigned	min_off;
	unsigned	max_off;
	struct	_sl	*next;
}	SL;

static	SL	*MSL = NULL;		/*  Master segment list		*/

static	CRITICALSECTION   MSL_CS;


LOCAL	void	add_ptr(char *p, size_t len)
{
	register unsigned	seg = FP_SEG(p);
	unsigned	off = FP_OFF(p);
	unsigned	end = off + len;
	SL	*sl;

	ENTERCRITICALSECTION(MSL_CS);
	for (sl = MSL ; sl &&  sl->seg != seg ; sl = sl->next);
	if (!sl)  {
		sl = Tcalloc(SL);
		sl->seg = seg;
		sl->min_off = off;
		sl->max_off = end;
		sl->next = MSL;
		MSL = sl;
	} else {
		if (off < sl->min_off)
			sl->min_off = off;
		if (end > sl->max_off)
			sl->max_off = end;
	}
	LEAVECRITICALSECTION(MSL_CS);
}

LOCAL	_INLINE_	int	chk_ptr(char *p, unsigned len)
{
	register unsigned	seg = FP_SEG(p);
	unsigned	off;
	SL	*sl;
	int	r;

	ENTERCRITICALSECTION(MSL_CS);
	for (sl = MSL ; sl &&  sl->seg != seg ; sl = sl->next);
	r = sl && (off=FP_OFF(p)) >= sl->min_off  &&  off+len <= sl->max_off;
	LEAVECRITICALSECTION(MSL_CS);
	return r;
}

#else  /*  not SEGMENTED_MEMORY   */

#if	defined(BOEHM_GC)

/*  Boehm knows its own heap.  GC_base returns the start of the object containing
    p, or NULL if p is not in the collected heap, without touching memory at p.  */

LOCAL	void	add_ptr(char *p, size_t len)
{
}

LOCAL	 _INLINE_  int	chk_ptr(char *p, unsigned len)
{
	char	*b;

	if (MISALIGNED(p))
		return 0;
	b = (char *) GC_base(p);
	return b  &&  p + len <= b + GC_size(b);
}

#else  /*  not SEGMENTED_MEMORY and not BOEHM_GC  */

/*  Every block the kernel allocates objects from is kept in a table sorted by
    address so a pointer can be validated with a binary search.  The blocks are
    not assumed to be contiguous; the memory between them may not be mapped.

    Writers never modify a published table.  They build a new one, publish it
    with a single pointer store and free the old one at once.  chk_ptr is called
    so much that even a critical section call becomes prohibitively expensive, so
    it first looks in a cache of recently found blocks.  With green threads (which
    only switch at YIELD) it then searches the table without a lock.  With native
    threads a miss searches the table under PTR_CS, which writers hold while they
    replace and free a table, and each thread has its own cache holding copies of
    block bounds, so no reader ever touches a freed table.  */

typedef	struct	{
	char	*beg;
	char	*end;
}	MBLK_t;

typedef	struct  _mbt  {
	long	n;
	MBLK_t	blk[1];
}	MBT_t;

static	MBT_t	* volatile MBT = NULL;	/*  Master memory block table		*/

static	CRITICALSECTION   PTR_CS;

/*  Cache of recently found blocks, indexed by address, so most checks skip the
    binary search.  It is cleared whenever the table is replaced.  */

#define	BLK_CACHE_SHIFT	10
#define	BLK_CACHE_SIZE	1024
#define	BLK_CACHE_IDX(p)	(((uintptr_t)(p) >> BLK_CACHE_SHIFT) & (BLK_CACHE_SIZE - 1))

#ifdef	NATIVE_THREADS

/*  Each thread caches copies of block bounds tagged with the generation of the
    table they came from.  Replacing the table bumps MBT_gen, which invalidates
    every thread's entries at once.  Generation 0 is never current.  */

typedef	struct	{
	char	*beg;
	char	*end;
	uintptr_t	gen;
}	BLKC_t;

static	THREAD_LOCAL	BLKC_t	BlkCache[BLK_CACHE_SIZE];
static	volatile uintptr_t	MBT_gen = 1;

LOCAL	void	clear_blk_cache(void)
{
	MBT_gen++;		/*  PTR_CS is held  */
	if (!MBT_gen)
		MBT_gen = 1;
}

#else

static	MBLK_t	*BlkCache[BLK_CACHE_SIZE];

LOCAL	void	clear_blk_cache(void)
{
	int	i;

	for (i=0 ; i < BLK_CACHE_SIZE ; i++)
		BlkCache[i] = NULL;
}

#endif

#ifdef	HEAP_HAS_HOLES
LOCAL	void	*real_calloc(size_t n, size_t s);
LOCAL	void	real_free(void *p);
#else
#define	real_calloc	calloc
#define	real_free	free
#endif

LOCAL	void	replace_mbt(MBT_t *ot, MBT_t *nt);

/*  index of the first block whose end is above p, or t->n if none  */

LOCAL	_INLINE_  long	find_blk(MBT_t *t, char *p)
{
	long	lo = 0, hi = t->n, mid;

	while (lo < hi) {
		mid = lo + (hi - lo) / 2;
		if (t->blk[mid].end <= p)
			lo = mid + 1;
		else
			hi = mid;
	}
	return lo;
}

LOCAL	void	add_ptr(char *p, size_t len)
{
	MBT_t	*ot, *nt;
	long	i, n;

	ENTERCRITICALSECTION(PTR_CS);
	ot = MBT;
	n = ot ? ot->n : 0L;
	nt = (MBT_t *) real_calloc(1, sizeof(MBT_t) + n * sizeof(MBLK_t));
	if (!nt) {
		LEAVECRITICALSECTION(PTR_CS);
		gError(Dynace_c, "\nDynace: Out of memory in add_ptr.\n");
	}
	i = ot ? find_blk(ot, p) : 0L;
	if (i)
		memcpy(nt->blk, ot->blk, i * sizeof(MBLK_t));
	nt->blk[i].beg = p;
	nt->blk[i].end = p + len;
	if (n > i)
		memcpy(nt->blk + i + 1, ot->blk + i, (n - i) * sizeof(MBLK_t));
	nt->n = n + 1;
	replace_mbt(ot, nt);
	LEAVECRITICALSECTION(PTR_CS);
}

/*  publish a new table and free the old one; PTR_CS must be held  */

LOCAL	void	replace_mbt(MBT_t *ot, MBT_t *nt)
{
	MBT = nt;
	clear_blk_cache();
	if (ot)
		real_free(ot);
}

#ifndef	HEAP_HAS_HOLES

/*  remove the block starting at p before it is freed  */

LOCAL	void	del_ptr(char *p)
{
	MBT_t	*ot, *nt;
	long	i, n;

	ENTERCRITICALSECTION(PTR_CS);
	ot = MBT;
	if (!ot  ||  (i = find_blk(ot, p)) >= ot->n  ||  ot->blk[i].beg != p) {
		LEAVECRITICALSECTION(PTR_CS);
		return;
	}
	n = ot->n;
	nt = (MBT_t *) real_calloc(1, sizeof(MBT_t) + n * sizeof(MBLK_t));
	if (!nt) {
		LEAVECRITICALSECTION(PTR_CS);
		gError(Dynace_c, "\nDynace: Out of memory in del_ptr.\n");
	}
	memcpy(nt->blk, ot->blk, i * sizeof(MBLK_t));
	memcpy(nt->blk + i, ot->blk + i + 1, (n - i - 1) * sizeof(MBLK_t));
	nt->n = n - 1;
	replace_mbt(ot, nt);
	LEAVECRITICALSECTION(PTR_CS);
}

#endif

/*  true if p..p+len lies entirely within one allocated block  */

#ifdef	NATIVE_THREADS

LOCAL	 _INLINE_  int	chk_ptr(char *p, unsigned len)
{
	BLKC_t	*c;
	MBT_t	*t;
	long	i;
	int	r = 0;

	if (MISALIGNED(p))
		return 0;
	c = &BlkCache[BLK_CACHE_IDX(p)];
	if (c->gen == MBT_gen  &&  p >= c->beg  &&  p <= c->end - len)
		return 1;
	ENTERCRITICALSECTION(PTR_CS);
	if (t = MBT)  {
		i = find_blk(t, p);
		if (i < t->n  &&  p >= t->blk[i].beg  &&  p <= t->blk[i].end - len)  {
			c->beg = t->blk[i].beg;
			c->end = t->blk[i].end;
			c->gen = MBT_gen;
			r = 1;
		}
	}
	LEAVECRITICALSECTION(PTR_CS);
	return r;
}

#else

LOCAL	 _INLINE_  int	chk_ptr(char *p, unsigned len)
{
	MBT_t	*t;
	MBLK_t	*b;
	long	i;

	if (MISALIGNED(p))
		return 0;
	b = BlkCache[BLK_CACHE_IDX(p)];
	if (b  &&  p >= b->beg  &&  p <= b->end - len)
		return 1;
	if (!(t = MBT))
		return 0;
	i = find_blk(t, p);
	if (i < t->n  &&  p >= t->blk[i].beg  &&  p <= t->blk[i].end - len)  {
		BlkCache[BLK_CACHE_IDX(p)] = &t->blk[i];
		return 1;
	}
	return 0;
}

#endif

#ifdef	HEAP_HAS_HOLES

int	_gc_chk_ptr(char *p, unsigned len)  /*  used by the GC to determine if a RANGE of memory OVERLAPS an allocated region  */
{
	MBT_t	*t;
	long	i;
	int	r = 0;

	ENTERCRITICALSECTION(PTR_CS);	/*  writers free replaced tables  */
	if (t = MBT)  {
		i = find_blk(t, p);
		r = i < t->n  &&  t->blk[i].beg < p + len;
	}
	LEAVECRITICALSECTION(PTR_CS);
	return r;
}

void	*_Dynace_getpage(long len)
{
	char	*p;

	if (len <= 0)
		return NULL;
	if (!(p = real_calloc(1, (size_t) len)))
		return NULL;
	add_ptr(p, (size_t) len);
	return (void *) p;
}

#endif  /*  HEAP_HAS_HOLES  */

#endif  /*  BOEHM_GC  */

#endif  /*  SEGMENTED_MEMORY  */

LOCAL	GMR	*new_gmr(void)
{
	GMR	*r;
	int	i;

	if (!FGMR)  {
		FGMR = Tncalloc(GMR, GMR_BLOCK_SIZE);
		for (i=0 ; i != (GMR_BLOCK_SIZE-1) ; ++i)
			FGMR[i].next = FGMR + (i + 1);
	}
	r = FGMR;
	FGMR = FGMR->next;
	return r;
}

LOCAL	void	free_gmr(GMR *gmr)
{
	gmr->next = FGMR;
	FGMR = gmr;
}

#if defined(__sparc__)  &&  !defined(__svr4__)	/* memmove is not available on SunOS */
void	*memmove(void *vto, const void *vfrom, int n)
{
	char	*to = (char *) vto;
	char	*from = (char *) vfrom;
	
	if (to < from)
		while (n--)
			*to++ = *from++;
	else if (to > from)  {
		to   += n;
		from += n;
		while (n--)
			*--to = *--from;
	}
	return vto;
}
#endif

#ifdef	USE_SIGNAL

static	int	sigsegv_error;
static	jmp_buf	sigsegv_jb;
static	CRITICALSECTION  SSE_CS;

LOCAL	void	handle_sigsegv(int sig)
{
	sigsegv_error = 1;
	longjmp(sigsegv_jb, 1);
}

#endif

#define	chk_sptr(p, len)  ((char _HUGE_ *)(p) > (char _HUGE_ *) &obj  &&  STACK_TOP()  &&  (char _HUGE_ *)(p) <= (char _HUGE_ *)STACK_TOP() - (len)  &&  \
			   (!(STACK_LOW()  &&  (char *) &obj < STACK_LOW())  ||  (char *)(p) + (len) <= other_stack_top((char *) &obj)))


/*  The end of the registered memory that cp is in, or NULL.  A coroutine or
    signal stack must be registered (gRegisterMemory), so this bounds the
    stack of a frame that isn't on its thread's own stack.  */

LOCAL	char	*other_stack_top(char *cp)
{
	GMR	*r;
	char	*top = NULL;

	ENTERCRITICALSECTION(GMR_CS);
	for (r=LGMR ; r ; r=r->next)
		if (cp >= (char *) r->beg  &&  cp < (char *) r->beg + r->size)  {
			top = (char *) r->beg + r->size;
			break;
		}
	LEAVECRITICALSECTION(GMR_CS);
	return top;
}

/*  Validates arbitrary pointers, so it must be able to probe memory that isn't an object.  */
NO_SANITIZE_ADDRESS
LOCAL	_INLINE_	int	_IsObj(object obj)
{
	object	cls;
	Behavior_iv_t	*cv;
	int	stack=0, ret=0;
#ifdef	USE_SIGNAL
	void	(*ps)(int);
	ENTERCRITICALSECTION(SSE_CS);
	ps = signal(SIGSEGV, handle_sigsegv);
	if (setjmp(sigsegv_jb))
		goto done;
	sigsegv_error = 0;
#endif

	if (MISALIGNED(obj))
		goto done;
	if (!chk_ptr((char *) obj, sizeof(Object_iv_t))  &&
	    !(stack=chk_sptr(obj, sizeof(Object_iv_t))))
		goto done;
	if (obj->tag & (~ALL_MASK))
		goto done;
	if ((obj->tag & OBJ_MASK) != OBJ_USED  &&  (obj->tag & OBJ_MASK) != OBJ_MARKED)
		goto done;
	if (stack) {
		if ((obj->tag & ALLOC_MASK) != ALLOC_STACK)
			goto done;
	} else
		if ((obj->tag & ALLOC_MASK) != ALLOC_HEAP)
			goto done;
	if ((obj->tag & OBJ_MASK) == OBJ_USED  &&  obj->siz)
		goto done;
	cls = ClassOf(obj);
	if (!chk_ptr((char *) cls, (sizeof(Behavior_iv_t)+sizeof(Object_iv_t))))
		goto done;
	if (((cls->tag & OBJ_MASK) != OBJ_USED  &&  (cls->tag & OBJ_MASK) != OBJ_MARKED)  ||
		(cls->tag & ALLOC_MASK) != ALLOC_HEAP)
		goto done;
	cv = SCIV(cls);
	ret = cv->sig1 == SIG1  &&  cv->sig2 == SIG2;
done:
#ifdef	USE_SIGNAL
	signal(SIGSEGV, ps);
	if (sigsegv_error)
		ret = 0;
	LEAVECRITICALSECTION(SSE_CS);
#endif
	return ret;
}

int	IsObj(object obj)
{
	return _IsObj(obj);
}

LOCAL	int	IsClass(object cls)
{
	Behavior_iv_t	*cv;

	if (!chk_ptr((char *) cls, (sizeof(Behavior_iv_t)+sizeof(Object_iv_t))))
		return 0;
	if (((cls->tag & OBJ_MASK) != OBJ_USED  &&  (cls->tag & OBJ_MASK) != OBJ_MARKED)  ||
		(cls->tag & ALLOC_MASK) != ALLOC_HEAP)
		return 0;
	cv = SCIV(cls);
	return cv->sig1 == SIG1  &&  cv->sig2 == SIG2;
}

#ifndef	BOEHM_GC

LOCAL	void	extend_storage(Behavior_iv_t *cv)
{
	instance_block	*ib;
	int	i, is, ts;
	free_list	*fl;

	is = cv->effective_iv_size;
	ts = is * cv->nipib + sizeof(instance_block);
	ib = (instance_block *) Tncalloc(char, ts);
#if	defined(SEGMENTED_MEMORY)  ||  !defined(HEAP_HAS_HOLES)
	add_ptr((char *) ib, ts);
#endif
	fl = (free_list *) (ib + 1);
	for (i=0 ; i != cv->nipib ; ++i)  {
              int     sz;
              unsigned char   *p;

	      USE(p);
	      USE(sz);
              object obj = (object) fl;
              obj->tag = (OBJ_FREE | ALLOC_HEAP);
              obj->siz = 0;
#ifdef        ENABLE_CHECK_FREE_LIST
              // set to known value for testing memory overwrites
              sz = cv->effective_iv_size - sizeof(free_list);
              p = (unsigned char *) fl + sizeof(free_list);
              while (sz--)
                      *p++ = 0xff;
#endif
		fl->next = cv->fl;
		cv->fl = fl;
		fl = (free_list *) ((char *) fl + is);
	}
	/*  a GC may walk cv->ib while this thread is stopped, so link the block
	    only once it is complete  */
	ib->next = cv->ib;
	COMPILER_BARRIER();
	cv->ib = ib;
	cv->nib++;
	cv->nai += cv->nipib;
}

#endif

static char *formatHex(char *buf, void *p)
{
	char	t[30], *pt, *pb;
	int	len, nc, i;

	sprintf(t, "%p", p);
	for (pt=t ; *pt ; pt++);
	len = (int)(pt - t);
	pt--;
	nc = (len - 2) / 4 - 1;
	if (nc < 0)
		nc = 0;
	pb = buf + len + nc;
	*pb-- = '\0';
	for (i=0 ; pt >= t ; i++) {
		if (i && !(i % 4) && pb-buf > 3)
			*pb-- = ',';
		*pb-- = *pt--;
	}
	return buf;
}

cmeth	int	Dynace_cm_gCheckFreeList(object self)
{
	int	r = 0;
#ifdef	ENABLE_CHECK_FREE_LIST
	object	c;
	Behavior_iv_t	*cv;
	free_list *fl;
	int	inRange, ibs;
	instance_block *ib;
	char	buf1[30], buf2[30], buf3[30];

	ENTERCRITICALSECTION(MCL_CS);
	for (c=MCL ; c ; c = cv->next)  {
		cv = SCIV(c);
		ibs = cv->effective_iv_size * cv->nipib + sizeof(instance_block);
		for (fl=cv->fl ; fl ; fl=fl->next) {
			int sz = cv->effective_iv_size - sizeof(free_list);
			unsigned char *p = (unsigned char *) fl + sizeof(free_list);

			inRange = 0;
			for (ib=cv->ib ; ib ; ib=ib->next) {
				if ((char *) fl > (char *) ib && (char *) fl < (char *) ib + ibs) {
					inRange = 1;
					break;
				}
			}
			if (!inRange) {
				r = 2;  // error - bad freelist pointer
				goto end;
			}

			while (sz--)
				if (*p++ != 0xff) {
					sz = cv->effective_iv_size - sizeof(free_list);
					p = (unsigned char *) fl + sizeof(free_list);

					r = 1;  //  error - data clobbered
					goto end;
				}
		}
	}
end:
	LEAVECRITICALSECTION(MCL_CS);
#endif
	USE(self);
	return r;
}

imeth	objrtn	Behavior_im_gNew(object self)
{
	object	instance;
	Behavior_iv_t	*cv = SCIV(self);

	REGISTER_THREAD();
	ENTERCRITICALSECTION(cv->cs);
#ifdef	BOEHM_GC
	instance = (object) Tncalloc(char, cv->effective_iv_size);
	GC_register_finalizer_ignore_self((GC_PTR)instance, (GC_finalization_proc)dispose_boehm_gc, 0, 0, 0);
#if	!defined(SEGMENTED_MEMORY)  &&  !defined(HEAP_HAS_HOLES)
	add_ptr((char *) instance, cv->effective_iv_size);
#endif
#else
	if (!cv->fl  &&  GBA > 0  &&  CMU > MBU + GBA)  {
		/*  The GC takes GC_CS and its sweep takes other classes' locks,
		    so holding ours across it could deadlock with another thread.  */
		LEAVECRITICALSECTION(cv->cs);
		gGC(Dynace_c);
		ENTERCRITICALSECTION(cv->cs);
	}
	if (!cv->fl)
		extend_storage(cv);
	instance = (object) cv->fl;
	cv->fl = cv->fl->next;
	cv->nai--;
#endif
	cv->ni++;
/*
	instance = (object) Tncalloc(char, cv->effective_iv_size);
*/
	ENTERCRITICALSECTION(CMU_CS);
	CMU += cv->effective_iv_size;
	MSU = CMU > MSU ? CMU : MSU;
	set_class(instance, self);
	instance->tag = (OBJ_USED | ALLOC_HEAP);
	instance->siz = 0;
	if (!++ObjectSN)
		++ObjectSN;
	instance->sn = ObjectSN;
	LEAVECRITICALSECTION(CMU_CS);
	memset(instance+1, 0, cv->effective_iv_size-EVEN(sizeof(Object_iv_t)));
	LEAVECRITICALSECTION(cv->cs);
	return instance;
}

imeth	objrtn	Behavior_im_gStackAlloc(object self, void *p)
{
	object	instance = (object) p;
	Behavior_iv_t	*cv = SCIV(self);

	if (!instance)
		gError(Dynace_c, "\nDynace: stack allocation failed.\n");
	set_class(instance, self);
	instance->tag = (OBJ_USED | ALLOC_STACK);
	instance->siz = 0;
	ENTERCRITICALSECTION(CMU_CS);
	if (!++ObjectSN)
		++ObjectSN;
	instance->sn = ObjectSN;
	LEAVECRITICALSECTION(CMU_CS);
	memset(instance+1, 0, cv->effective_iv_size-EVEN(sizeof(Object_iv_t)));
	return instance;
}

LOCAL	void	mk_subclass_link(object sc, object c)
{
	Behavior_iv_t	*sciv;
	object_list	*t;

	sciv = SCIV(sc);
	t = Tcalloc(object_list);
	t->obj = c;
	ENTERCRITICALSECTION(sciv->cs);
	t->next = sciv->direct_subclasses;
	sciv->direct_subclasses = t;
	LEAVECRITICALSECTION(sciv->cs);
}

LOCAL	void	set_superclass(object obj, object sc)
{
	Behavior_iv_t	*cv;

	if (sc)  {
		cv = SCIV(obj);
		cv->direct_superclasses = Tcalloc(object);
		cv->direct_superclasses[0] = sc;
		cv->n_direct_superclasses = 1;
		mk_subclass_link(sc, obj);
		cv->all_superclasses = mk_sciv_list(NULL, sc);
		cv->direct_iv_offset  = calc_offsets(cv->all_superclasses);
	}
}

LOCAL	char	*strsave(char *x)
{
	char	*p = Tncalloc(char, (x ? (int)strlen(x) : 0) + 1);
	if (!p)
		gError(Dynace_c, "Out of memory.\n");
	strcpy(p, x ? x : "");
	return(p);
}

#if	DPP_FASTWIDE

/*  Each generic has a method pointer table indexed by class id.  Classes
    created at run time can push the id past the size given to InitDynace,
    so grow every generic's table.  */

LOCAL	void	grow_method_pointers(int id)
{
	object	g;
	GenericFunction_iv_t	*giv;
	ofun	*omc, *nmc;
	int	n;

	ENTERCRITICALSECTION(MGL_CS);
	if (id >= NUM_CLASSES)  {
		n = NUM_CLASSES > 8 ? NUM_CLASSES * 2 : 16;
		if (n <= id)
			n = id + 16;
		for (g=MGL ; g ; g=giv->next)  {
			giv = (GenericFunction_iv_t *) (g+1);
			nmc = Tncalloc(ofun, n);
			omc = giv->mc;
			if (omc)
				memcpy(nmc, omc, NUM_CLASSES * sizeof(ofun));
			giv->mc = nmc;
#ifndef	NATIVE_THREADS
			free(omc);
#endif
			/*  with native threads another thread may still be reading
			    the old table, so it is not freed  */
		}
		NUM_CLASSES = n;
	}
	LEAVECRITICALSECTION(MGL_CS);
}

#endif

LOCAL	void	new_class(object c, Behavior_iv_t *cv, char *name)
{
	cv->name = strsave(name);
	ENTERCRITICALSECTION(MCL_CS);
	cv->next = MCL;
	MCL = c;
	cv->id = CID++;
	cv->cache_idx = cv->id % Ccols;
	if (!SIG1)  {
#ifdef	__COSMIC__
		SIG1 = 123456789L;
		_SIG1 = 12345678L;
#else
		SIG1 = (long) time(NULL);
		_SIG1 = SIG1 - 1000;
#endif
		SIG2 = ~SIG1;
		_SIG2 = ~_SIG1;
	}
	cv->sig1 = SIG1;
	cv->sig2 = SIG2;
	INITIALIZECRITICALSECTION(cv->cs);
	LEAVECRITICALSECTION(MCL_CS);
#if	DPP_FASTWIDE
	if (cv->id >= NUM_CLASSES)
		grow_method_pointers(cv->id);
#endif
}

 /*  defClass:  used to create kernel classes  */

LOCAL	objrtn	defClass(object cls, char *name, int effective_iv_size, int direct_iv_size, int nipib)
{
	object	nc;
	Behavior_iv_t	*cv;

	nc = Behavior_im_gNew(cls);
	cv = SCIV(nc);
	new_class(nc, cv, name);
	cv->effective_iv_size = EVEN(effective_iv_size);
	cv->direct_iv_size    = EVEN(direct_iv_size);
	cv->nipib = nipib;
	return nc;
}

cmeth	objrtn	Class_cm_gGetAll(object self)
{
	object	c;
	Behavior_iv_t	*cv;
	object clslist = gNew(LinkObject);

	USE(self);
	/*  Classes are only ever prepended to MCL, so the list from a snapshot of
	    its head can be walked without the lock.  Dispatching while holding
	    MCL_CS could deadlock with a GC.  */
	ENTERCRITICALSECTION(MCL_CS);
	c = MCL;
	LEAVECRITICALSECTION(MCL_CS);
	for ( ; c ; c = cv->next)  {
		cv = SCIV(c);
		gAddLast(clslist, c);
	}
	return clslist;
}

cmeth	objrtn	Class_cm_gFindClass(object self, char *name)
{
	object	c;
	Behavior_iv_t	*cv;

	USE(self);
	ENTERCRITICALSECTION(MCL_CS);
	for (c=MCL ; c ; c = cv->next)  {
		cv = SCIV(c);
		if (!strcmp(cv->name, name))
			break;
	}
	LEAVECRITICALSECTION(MCL_CS);
	if (!c && JavaCallbackClassSurrogate)
		c = gLoadJavaClass(JavaCallbackClassSurrogate, name);
	return c;
}

#if 1

#define direct_ivs(i) ((char *) i + SCIV(ClassOf(i))->direct_iv_offset)

#else

LOCAL	void	*direct_ivs(object instance)
{
	object	cls = ClassOf(instance);
	Behavior_iv_t	*cv = SCIV(cls);
	return (char *) instance + cv->direct_iv_offset;
}

#endif

cmeth	objrtn	GenericFunction_cm_gGetAll(object self) 
{
	object	c;
	GenericFunction_iv_t	*cv;
	object clslist = gNew(LinkObject);

	USE(self);
	ENTERCRITICALSECTION(MGL_CS);
	for (c=MGL ; c ; c = cv->next)  {
		cv = (GenericFunction_iv_t *) (c+1);
		gAddLast(clslist, c);
	}
	LEAVECRITICALSECTION(MGL_CS);
	return clslist;
}

cmeth	objrtn	GenericFunction_cm_gFindGeneric(object self, char *name) 
{
	object	g;
	GenericFunction_iv_t	*cv;

	USE(self);
	ENTERCRITICALSECTION(MGL_CS);
	for (g=MGL ; g ; g = cv->next)  {
		cv = (GenericFunction_iv_t *) (g+1);
		if (!strcmp(cv->name, name))
			break;
	}
	LEAVECRITICALSECTION(MGL_CS);
	return g;
}

cmeth objrtn	GenericFunction_cm_gNewGeneric(object self, char *name, void *fp)
{
	object	generic;
	GenericFunction_iv_t	*iv;

	generic = Behavior_im_gNew(self);
	iv = (GenericFunction_iv_t *) direct_ivs(generic);
	iv->name = strsave(name);
	ENTERCRITICALSECTION(MGL_CS);
#if	DPP_FASTWIDE
	/*  sized under MGL_CS so it can't miss a grow_method_pointers  */
	iv->mc = Tncalloc(ofun, NUM_CLASSES);
#endif
	iv->id = GID++;
	iv->cache_idx = Ccols * (iv->id % Crows);
	iv->ptrGeneric = fp;
	iv->next = MGL;
	MGL = generic;
	LEAVECRITICALSECTION(MGL_CS);
	return generic;
}

LOCAL	void	_Dynace_method_added(object generic);

cmeth objrtn
Method_cm_gNewMethod(object	self,
		     char	*name,
		     object	cls,
		     object	generic,
		     ofun	methf,
		     ofun	methf2)
{
	object		meth;
	Method_iv_t	*miv;
/*	GenericFunction_iv_t *giv;   */
	Behavior_iv_t	*civ;
	object_list	*ml;

	ChkArg(cls, 3);
	ChkArg(generic, 4);
	if (!IsClass(cls))
		gError(self, "NewMethod::Method arg 3 is not a class.\n");
	
	meth = Behavior_im_gNew(self);
	miv = (Method_iv_t *) direct_ivs(meth);
	miv->name = strsave(name);
	miv->cls = cls;
	miv->generic = generic;
	miv->meth = methf;
	miv->fmeth = methf2;
	ENTERCRITICALSECTION(MML_CS);
	miv->next = MML;
	MML = meth;
#if 0
	giv = (GenericFunction_iv_t *) direct_ivs(generic);
	ml = Tcalloc(object_list);
	ml->obj = meth;
	ml->next = giv->methods;
	giv->methods = ml;
#endif
	civ = SCIV(cls);
	ml = Tcalloc(object_list);
	ml->obj = meth;
	ENTERCRITICALSECTION(civ->cs);
	ml->next = civ->direct_methods;
	civ->direct_methods = ml;
	LEAVECRITICALSECTION(civ->cs);
	
	LEAVECRITICALSECTION(MML_CS);
	/*  the generic may already be resolved, for this class or a subclass,
	    to a method this one now replaces  */
	_Dynace_method_added(generic);
	return meth;
}


/*  method cache  */

#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)

typedef	struct	_element  {
	object		cls;
	object		generic;
	object		meth;
	int		level;		/*  normal / superclass method  */
	Method_iv_t	*miv;
	struct	_element	*next;
	struct	_element	*dead;	/*  next removed element  */
}	element;

typedef	struct	_cache  {
	int	rows;		/*  generics	*/
	int	cols;		/*  classes	*/
	unsigned	size;	/*  rows * cols	*/
	element	**table;
	int	used;
	int	chains;
	struct	_cache	*next;	/*  retired caches  */
	element	*dead;		/*  removed elements, see cache_forget  */
}	cache;

static	cache	*method_cache;
#ifdef	NATIVE_THREADS
static	cache	*Retired_caches;	/*  replaced, maybe still being read (MC_CS)  */
#endif

static	CRITICALSECTION	MC_CS;

/*  _FindMethod reads the method cache without MC_CS.  New entries are fully
    built and then published with a release store; readers load the bucket
    head with acquire so they never see a node before its fields.  */
#if defined(__GNUC__)  ||  defined(__clang__)
#define	CACHE_LOAD(p)		__atomic_load_n(&(p), __ATOMIC_ACQUIRE)
#define	CACHE_STORE(p, v)	__atomic_store_n(&(p), (v), __ATOMIC_RELEASE)
#else
#define	CACHE_LOAD(p)		(p)
#define	CACHE_STORE(p, v)	((p) = (v))
#endif

/*  gResizeMethodCache publishes a complete new cache, and then changes the
    class and generic indexes.  Until it is done a reader may combine indexes
    meant for different tables, so under native threads _FindMethod checks
    the position against the cache it loaded.  A wrong bucket only means a
    miss, since every entry is matched on class and generic.  */
#ifdef	NATIVE_THREADS
#define	CACHE_POS_OK(c, pos)	((unsigned) (pos) < (c)->size)
#else
#define	CACHE_POS_OK(c, pos)	1
#endif

LOCAL	void	create_cache(int rows, int cols)
{
	cache	*c = Tcalloc(cache);

	c->table = Tncalloc(element *, rows * cols);
	c->rows = rows;
	c->cols = cols;
	c->size = (unsigned) rows * (unsigned) cols;
	CACHE_STORE(method_cache, c);
}

LOCAL	void	free_cache(cache *c)
{
	unsigned	i;
	element	*e, *ne;

	for (i=0 ; i != c->size ; ++i)
		for (e=c->table[i] ; e ; e=ne)  {
			ne = e->next;
			free(e);
		}
	for (e=c->dead ; e ; e=ne)  {
		ne = e->dead;
		free(e);
	}
	free(c->table);
	free(c);
}

#ifdef	NATIVE_THREADS

/*  Free the retired caches no thread can still be reading (MC_CS held).
    _FindMethod stores the cache it reads in its thread's hazard pointer and
    then checks that the cache is still current.  Every thread registers
    before it first reads the cache, and one that registers after this sees
    the new cache.  Stopping the other threads makes their hazard pointers
    visible, and a cache none of them holds is unreachable once they resume.
    The caches are freed after the world restarts, since a stopped thread may
    hold the malloc lock.  Without a thread registry they are kept.  */

LOCAL	void	free_retired_caches(void)
{
#ifdef	STOP_THE_WORLD
	cache	*c, **pc, *dead = NULL;
	ThreadRec	*r;

	if (!Retired_caches  ||  !Stw_ready)
		return;
	ENTERCRITICALSECTION(THR_CS);
	if (Threads  &&  (Threads != MyThread  ||  Threads->next))  {
		stop_world();
		for (pc=&Retired_caches ; c = *pc ; )  {
			for (r=Threads ; r  &&  r->hazard != (void *) c ; r=r->next);
			if (r)
				pc = &c->next;
			else  {
				*pc = c->next;
				c->next = dead;
				dead = c;
			}
		}
		start_world();
	}  else  {
		dead = Retired_caches;
		Retired_caches = NULL;
	}
	LEAVECRITICALSECTION(THR_CS);
	while (c = dead)  {
		dead = c->next;
		free_cache(c);
	}
#endif
}

#endif

LOCAL	void	rebuild_class_indexes(void)
{
	object	c;
	Behavior_iv_t	*cv;

	ENTERCRITICALSECTION(MCL_CS);
	for (c=MCL ; c ; c=cv->next)  {
		cv = SCIV(c);
		cv->cache_idx = cv->id % Ccols;
	}
	LEAVECRITICALSECTION(MCL_CS);
}

LOCAL	void	rebuild_generic_indexes(void)
{
	object	c;
	GenericFunction_iv_t *cv;

	ENTERCRITICALSECTION(MGL_CS);
	for (c=MGL ; c ; c=cv->next)  {
		cv = (GenericFunction_iv_t *) direct_ivs(c);
		cv->cache_idx = Ccols * (cv->id % Crows);
	}
	LEAVECRITICALSECTION(MGL_CS);
}

cmeth	objrtn	Dynace_cm_gResizeMethodCache(object self, int classes, int generics)
{
	if (classes < 1  ||  generics < 1  ||  classes > INT_MAX / generics)
		gError(self, "gResizeMethodCache: invalid cache size.\n");
	/*  The indexes must change together with the table.  Lock order is
	    MGL_CS, MCL_CS, MC_CS, THR_CS.  */
	ENTERCRITICALSECTION(MGL_CS);
	ENTERCRITICALSECTION(MCL_CS);
	ENTERCRITICALSECTION(MC_CS);
	{
		cache	*old = method_cache;

		create_cache(Crows = generics, Ccols = classes);
		rebuild_generic_indexes();
		rebuild_class_indexes();
#ifdef	NATIVE_THREADS
		/*  other threads may still be reading the old cache without a
		    lock, so it is freed only once none can be  */
		old->next = Retired_caches;
		Retired_caches = old;
		free_retired_caches();
#else
		free_cache(old);
#endif
	}
	LEAVECRITICALSECTION(MC_CS);
	LEAVECRITICALSECTION(MCL_CS);
	LEAVECRITICALSECTION(MGL_CS);
	return self;
}

LOCAL	void	cache_add(int row, int col, object generic, object cls, int level, object meth)
{
/*	int	pos = method_cache->cols * (row % method_cache->rows) +	col % method_cache->cols;  */
	int	pos = cache_entry(row, col);
	element	*e;

/*
    The following code is needed (instead of the Tcalloc) because in
    out-of-memory conditions the gError call will need more elements
    which won't be available because of the lack of memory.  We can
    just avoid the problem by not adding it to the cache.
*/

#ifdef	STOP_THE_WORLD
	/*  A marking function may dispatch while gGC has the other threads
	    stopped, and one of them may hold the malloc lock.  */
	if (Marking)
		return;
#endif
	e = (element *) calloc(1, sizeof(element));
	if (!e)
		return;

/*	e = Tcalloc(element);     */

	e->generic = generic;
	e->cls = cls;
	e->meth = meth;
	e->level = level;
	e->miv = (Method_iv_t *) direct_ivs(meth);
	if (e->next = method_cache->table[pos])
		method_cache->chains++;
	CACHE_STORE(method_cache->table[pos], e);
	method_cache->used++;
}

/*  Remove a generic's entries from the method cache.  A method added to a
    class changes what the generic means for that class and its subclasses,
    which may already be cached.  A reader without the lock may be on a
    removed element, so it keeps its link and is freed only with its cache.  */

LOCAL	void	cache_forget(object generic)
{
	cache	*c;
	element	*e, **pe;
	unsigned	pos;
	int	col;

	ENTERCRITICALSECTION(MC_CS);
	if (c = method_cache)  {
		pos = (unsigned) ((GenericFunction_iv_t *) direct_ivs(generic))->cache_idx;
		for (col=0 ; col != c->cols  &&  pos < c->size ; ++col, ++pos)
			for (pe=&c->table[pos] ; e = *pe ; )
				if (e->generic == generic)  {
					CACHE_STORE(*pe, e->next);
					e->dead = c->dead;
					c->dead = e;
					c->used--;
				}  else
					pe = &e->next;
	}
	LEAVECRITICALSECTION(MC_CS);
}

#else

/*  There is no method cache in this build, so there is nothing to resize;
    the call is still valid.  */

cmeth	objrtn	Dynace_cm_gResizeMethodCache(object self, int classes, int generics)
{
	if (classes < 1  ||  generics < 1  ||  classes > INT_MAX / generics)
		gError(self, "gResizeMethodCache: invalid cache size.\n");
	return self;
}

#endif /* !DPP_FASTWIDE */


cmeth	objrtn	Dynace_cm_gSetMemoryBufferArea(object self, long sz)
{
	GBA = sz;
	return self;
}

/*  Depth-first search  */

LOCAL	Method_iv_t *
find_method(object	generic,
	    object	cls,
	    int		level,
	    object	*mo)
{
	object_list	*ml;
	Method_iv_t	*miv;
	Behavior_iv_t	*civ;
	int	i;

	/*  check if this class implements the generic  */

	civ = SCIV(cls);
	if (level == 1) {
#ifdef	STOP_THE_WORLD
		/*  When gGC's marking dispatches, a stopped thread may hold the
		    class lock, and nothing else is running.  */
		int	lock = !Marking;
#else
		int	lock = 1;
#endif
		if (lock)
			ENTERCRITICALSECTION(civ->cs);
		for (ml=civ->direct_methods ; ml ; ml=ml->next)  {
			miv = (Method_iv_t *) direct_ivs(ml->obj);
			if (miv->generic == generic)  {
				*mo = ml->obj;
				if (lock)
					LEAVECRITICALSECTION(civ->cs);
				return miv;
			}
		}
		if (lock)
			LEAVECRITICALSECTION(civ->cs);
	}

	/*  check the super classes  */

	for (i=0 ; i < civ->n_direct_superclasses ; ++i)
		if (miv = find_method(generic, civ->direct_superclasses[i], 1, mo))
			return miv;
	
	return NULL;
}

#define	tname(x)	(x->name ? x->name : "unnamed")
#define T_ON(x)		x->trace == DYNACE_TRACE_ON
#define T_NOFF(x)	x->trace != DYNACE_TRACE_OFF


LOCAL	void	tracefn(object i, GenericFunction_iv_t *giv, object mo)
      	  			/*  first arg to generic		*/
                               	/*  generic instance vars		*/
      	   			/*  method object			*/
{
	int	aClass = IsaClass(i);
	Behavior_iv_t	*cv = aClass ? SCIV(i) : SCIV(ClassOf(i));
	Method_iv_t	*miv = (Method_iv_t *) direct_ivs(mo);
	Behavior_iv_t	*cv2 = SCIV(miv->cls);
	char	buf[512];
	int	none_off, any_on;
	int	traces = TRACES;

	TRACES = DYNACE_TRACE_OFF;	/*  prevent recursive calls  */
	none_off = T_NOFF(cv)  &&  T_NOFF(cv2)  &&  T_NOFF(giv)  &&  T_NOFF(miv);
	any_on = T_ON(cv)  ||  T_ON(cv2)  ||  T_ON(giv)  ||  T_ON(miv);
	if (none_off  &&  (traces == DYNACE_TRACE_ALL  ||  any_on))  {
		if (aClass)
			snprintf(buf, sizeof(buf), "Trace: %s(class %s) -> ",
			       tname(giv), tname(cv));
		else
			snprintf(buf, sizeof(buf), "Trace: %s(%s instance) -> ",
			       tname(giv), tname(cv));
		snprintf(buf+strlen(buf), sizeof(buf)-strlen(buf), "%s::%s\n", tname(miv), tname(cv2));
		gTracePrint(Dynace_c, buf);
	}
	TRACES = traces;
}


/* very similar to gFindMethod and gFindMethodObject */
/* (if this function changes change the others) */

/*  This one aborts the program if it can't find the method	*/
/*  This one also performs object checking, yielding and tracing*/
/*  Used by generics						*/

ofun	_FindMethod(object i, object generic)
      	  	/*  Instance being sent the message		*/
      	        /*  The generic being used			*/
{
	Method_iv_t	*miv;
#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
	element	*e;
#endif	
	Behavior_iv_t	*civ;
	GenericFunction_iv_t	*giv;
	object	mo;   	/*  method object found  */
	object	cls;	/*  The class where the search should start	*/

	REGISTER_THREAD();

	/*  shouldn't have to check generic because _FindMethod is used by
	    macros which set the argument  */

	/*  Switch threads first: the receiver may be disposed by the thread
	    that runs, and it is checked and used after the switch.  */
	YIELD;

	if (_CheckObjects_)  {
		if (!_IsObj(i))
			gInvalidObject(generic, 1, i);
		_LastGeneric_ = generic;
	}

	cls = ClassOf(i);

	/*  check cache  */

	civ = SCIV(cls);
/*	giv = (GenericFunction_iv_t *) direct_ivs(generic);   */
	giv = (GenericFunction_iv_t *) (generic+1);

#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
	/*  This function is called so much that even a critical section call becomes prohibitively expensive.
	    As an alternative I am making sure that the writes/updates are atomic but that they are done
	    such that a critical section in the reads should not be necessary.  */
/*	ENTERCRITICALSECTION(MC_CS);    */
	{
		cache	*mc = CACHE_LOAD(method_cache);
		int	pos;
		ofun	meth = NULL;
#ifdef	STOP_THE_WORLD
		ThreadRec	*me = MyThread;
		cache	*cur;

		/*  see free_retired_caches  */
		if (me)
			for (;;)  {
				me->hazard = (void *) mc;
				COMPILER_BARRIER();
				if ((cur = CACHE_LOAD(method_cache)) == mc)
					break;
				mc = cur;
			}
#endif
		pos = cache_entry(giv->cache_idx, civ->cache_idx);
		e = NULL;	/*  a position outside this cache is a miss  */
		if (CACHE_POS_OK(mc, pos))
			for (e=CACHE_LOAD(mc->table[pos]) ; e ; e=e->next)
				if (e->cls == cls  &&  e->generic == generic  &&  e->level == 1)  {
					meth = e->miv->meth;
					mo = e->meth;
					break;
				}
#ifdef	STOP_THE_WORLD
		if (me)  {
			COMPILER_BARRIER();
			me->hazard = NULL;
		}
#endif
		/*  e is only tested: its cache may be freed once the hazard is cleared  */
		if (e)  {
			if (TRACES > DYNACE_TRACE_OFF)	/*  may dispatch  */
				tracefn(i, giv, mo);
/*			LEAVECRITICALSECTION(MC_CS);  */
			return meth;
		}
	}
#endif
	
	/*  find it the hard way   */

#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
	ENTERCRITICALSECTION(MC_CS);
#endif
	if (miv = find_method(generic, cls, 1, &mo))  {
#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
		cache_add(giv->cache_idx, civ->cache_idx, generic, cls, 1, mo);
		LEAVECRITICALSECTION(MC_CS);
#endif
#if	DPP_FASTWIDE
		/*  the slot FW_GENERIC dispatches through; it stays empty while
		    tracing is on so every call is traced  */
		if (TRACES <= DYNACE_TRACE_OFF)
			giv->mc[civ->id] = miv->meth;
#endif
		if (TRACES > DYNACE_TRACE_OFF)
			tracefn(i, giv, mo);

		return miv->meth;
	}
#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
	else
		LEAVECRITICALSECTION(MC_CS);
#endif    
	if (!Generic(gDoesNotImplement))  /* in case kernel hasn't booted yet  */
		gError(Dynace_c, "\nDynace: Method not found (kernel not yet booted).\n");
	gDoesNotImplement(cls, generic);
	return NULL;
}

/* very similar to gFindMethod and gFindMethodObject */
/* (if this function changes change the others) */

/*  This one aborts the program if it can't find the method  */

ofun	_FindMethod2(object cls, object generic, int lev)
{
	Method_iv_t	*miv;
#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
	element	*e;
#endif
	Behavior_iv_t	*civ;
	GenericFunction_iv_t	*giv;
	object	mo;   /*  method object found  */

	/*  no argument checking done because this function should be called
	    by macros which should use correct parameters  */

	REGISTER_THREAD();

	/*  check cache  */

	civ = SCIV(cls);
/*	giv = (GenericFunction_iv_t *) direct_ivs(generic);   */
	giv = (GenericFunction_iv_t *) (generic+1);

#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
	ENTERCRITICALSECTION(MC_CS);
	for (e=method_cache->table[cache_entry(giv->cache_idx, civ->cache_idx)] ; e ; e=e->next)
		if (e->cls == cls  &&  e->generic == generic  &&  e->level == lev) {
			volatile  ofun	meth = e->miv->fmeth;
			LEAVECRITICALSECTION(MC_CS);
			return meth;
		}
#endif	
	/*  find it the hard way   */

	if (miv = find_method(generic, cls, lev, &mo))  {
#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
		cache_add(giv->cache_idx, civ->cache_idx, generic, cls, lev, mo);
		LEAVECRITICALSECTION(MC_CS);
#endif
		return miv->fmeth;
	}
#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
	else
		LEAVECRITICALSECTION(MC_CS);
#endif    
	if (!Generic(gDoesNotImplement))  /* in case kernel hasn't booted yet  */
		gError(Dynace_c, "\nDynace: Method not found (kernel not yet booted).\n");
	gDoesNotImplement(cls, generic);
	return NULL;
}

/*  very similar to _FindMethod and gFindMethodObject  */
/* (if this function changes change the others) */

/*  This one returns NULL if the method is not found  */

imeth	ofun	Behavior_im_gFindMethod(object self, object generic, int lev)
      	     		/*  the class  */
{
	Method_iv_t	*miv;
#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
	element	*e;
#endif
	Behavior_iv_t	*civ;
	GenericFunction_iv_t	*giv;
	object	mo;   /*  method object found  */


	ChkArg(generic, 2);

	/*  check cache  */

	civ = SCIV(self);
/*	giv = (GenericFunction_iv_t *) direct_ivs(generic);   */
	giv = (GenericFunction_iv_t *) (generic+1);

#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
	ENTERCRITICALSECTION(MC_CS);
	for (e=method_cache->table[cache_entry(giv->cache_idx, civ->cache_idx)] ; e ; e=e->next)
		if (e->cls == self  &&  e->generic == generic  &&  e->level == lev) {
			volatile  ofun	meth = e->miv->fmeth;
			LEAVECRITICALSECTION(MC_CS);
			return meth;
		}
#endif
	/*  find it the hard way   */

	if (miv = find_method(generic, self, lev, &mo))  {
#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
		cache_add(giv->cache_idx, civ->cache_idx, generic, self, lev, mo);
		LEAVECRITICALSECTION(MC_CS);
#endif
		return miv->fmeth;
	}
#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
	else
		LEAVECRITICALSECTION(MC_CS);
#endif    
	return NULL;
}

/*  very similar to _FindMethod and gFindMethod  */
/* (if this function changes change the others) */

/*  This one returns the method object instead of the C function pointer  */

imeth	objrtn	Behavior_im_gFindMethodObject(object self, object generic, int lev)
      	     		/*  the class  */
{
#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
	element	*e;
#endif
	Behavior_iv_t	*civ;
	GenericFunction_iv_t	*giv;
	object	mo;   /*  method object found  */

	ChkArgTyp(generic, 2, GenericFunction_c);

	/*  check cache  */

	civ = SCIV(self);
/*	giv = (GenericFunction_iv_t *) direct_ivs(generic);   */
	giv = (GenericFunction_iv_t *) (generic+1);

#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
	ENTERCRITICALSECTION(MC_CS);
	for (e=method_cache->table[cache_entry(giv->cache_idx, civ->cache_idx)] ; e ; e=e->next)
		if (e->cls == self  &&  e->generic == generic  &&  e->level == lev) {
			struct _Object_iv_t * volatile ret = e->meth;
			LEAVECRITICALSECTION(MC_CS);
			return (objrtn) ret;
		}
#endif
	
	/*  find it the hard way   */

	if (find_method(generic, self, lev, &mo))  {
#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
		cache_add(giv->cache_idx, civ->cache_idx, generic, self, lev, mo);
		LEAVECRITICALSECTION(MC_CS);
#endif
		return mo;
	}
#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
	else
		LEAVECRITICALSECTION(MC_CS);
#endif    
	return NULL;
}

/*  The remaining presumes the kernel is up  */

LOCAL	iv_offset_def_list	*mk_sciv_list(iv_offset_def_list *v, object sc)
{
	iv_offset_def_list	*e, *t, *n;
	Behavior_iv_t	*sciv = SCIV(sc);

	/*  set e to point to the last element of v  */

	if (e = v)
		while (e->next)
			e = e->next;

	/*  copy sc's list to the end of v  */

	if (t = sciv->all_superclasses)
		for ( ; t ; t = t->next)  {
			n = Tcalloc(iv_offset_def_list);
			*n = *t;
			n->next = NULL;
			if (!e)
				e = v = n;
			else  {
				e->next = n;
				e = n;
			}
		}

	/*  create node for sc's direct IVs  */

	if (sciv->direct_iv_size)  {
		n = Tcalloc(iv_offset_def_list);
		n->superclass = sc;
		n->iv_size = sciv->direct_iv_size;
		n->next = NULL;
		if (!e)
			v = n;
		else
			e->next = n;
	}
	return(v);
}

LOCAL	void	remove_dup_sc(iv_offset_def_list *v)
{
	iv_offset_def_list	*m, *p;

	for ( ; v ; v = v->next)
		for (p=v, m=v->next ; m ; )
			if (m->superclass == v->superclass)  {
				p->next = m->next;
				free(m);
				m = p->next;
			}  else  {
				p = m;
				m = m->next;
			}
}

LOCAL	int	calc_offsets(iv_offset_def_list *v)
{
	int	off = 0;

	for ( ; v ; v = v->next)  {
		v->iv_offset = off;
		off += v->iv_size;
	}
	return off;
}

LOCAL	int	calc_nipib(int size)
{
	int	i;
	static struct {
		int	size;
		int	nipib;
	}  v[] = {
		{8, 50},
		{16, 40},
		{32, 30},
		{64, 20},
		{128, 10},
		{256, 6},
		{512, 6},
		{1024, 5},
		{2048, 5}
	};
	for (i=0 ; i < (sizeof(v)/sizeof(*v)) ; i++)
		if (size <= v[i].size)
			return v[i].nipib;
	return 1;
}

LOCAL	objrtn
NewClass3(object	self,
	  char 		*name,
	  int 		ivsize,
	  object 	mc,	        /*  metaclass	*/
	  int 		nipib,/*  number of instances per instance block or 0	*/
	  int 		n,	        /*  number of superclasses  */
	  object 	*superclasses)  /*  superclass array  */
{
	object	c;	/*  new class object			*/
	object	sc;	/*  superclass object			*/
	int	i;	/*  indexing varaible			*/
	Behavior_iv_t	*cv;	/*  new class's CVs		*/

	USE(self);
	c = Behavior_im_gNew(mc);
	cv = SCIV(c);
	new_class(c, cv, name);
	cv->direct_iv_size = EVEN(ivsize);
	cv->direct_superclasses = Tncalloc(object, n);
	cv->n_direct_superclasses = n;

	for (i=0 ; i < n ; i++)  {
		cv->direct_superclasses[i] = sc = superclasses[i];
		cv->all_superclasses = mk_sciv_list(cv->all_superclasses, sc);
		mk_subclass_link(sc, c);
	}

	remove_dup_sc(cv->all_superclasses);
	
	cv->direct_iv_offset  = calc_offsets(cv->all_superclasses);

	cv->effective_iv_size  = cv->direct_iv_size + cv->direct_iv_offset;
	if (cv->effective_iv_size > MAX_IV_SIZE)  {
		char	buf[200];

		snprintf(buf, sizeof buf, "\nDynace: class %s instance variables exceed %ld bytes.\n",
			name ? name : "?", (long) MAX_IV_SIZE);
		gError(Dynace_c, buf);
	}

	cv->nipib = nipib ? nipib : calc_nipib(cv->effective_iv_size);

	return(c);
}

#if	DPP_STRATEGY == 1
LOCAL	objrtn	Class_cm_gNewStdClass(object self, char *name, int ivsize, object mc, 
			  int nipib, object superclasses, ...)
#else
LOCAL	objrtn	Class_cm_gNewStdClass(object self, char *name, int ivsize, object mc, 
			  int nipib, object superclasses, va_list _rest_)
#endif
{
	object	c;	/*  new class object			*/
	object	sc;	/*  superclass object			*/
	int	n;	/*  number of superclasses		*/
	object	scvp[MIS];/*  array of superclasses		*/
	char	buf[256];
#if	DPP_STRATEGY == 1
	va_list	_rest_;

	va_start(_rest_, superclasses);
#endif

	ChkArg(mc, 4);
	if (!IsClass(mc))
		gError(self, "gNewStdClass argument 4 is not a class.\n");

	if (superclasses)
		for (n=0, sc=superclasses ; sc && n < MIS ; sc = GetArg(object), ++n)  {
			ChkArg(sc, n+6);
			if (!IsClass(sc))  {
				snprintf(buf, sizeof(buf), "gNewStdClass argument %d is not a class.\n", n+6);
				gError(self, buf);
			}
			scvp[n] = sc;
		}
	else  {
		n = 1;
		scvp[0] = Object_c;
	}
	if (superclasses  &&  n == MIS  &&  sc)  {	/*  sc is the argument after the MIS'th  */
		snprintf(buf, sizeof(buf), "Attempt to create class %s with more than %d superclasses", name, MIS);
		gError(self, buf);
	}

	n = n > MIS ? MIS : n;

	c = NewClass3(self, name, ivsize, mc, nipib, n, scvp);
	
	return(c);
}

#if	DPP_STRATEGY == 1
LOCAL objrtn	Class_cm_gNewClass(object self, char *name, int ivsize, int cvsize, 
			 object superclasses, ...)
#else
LOCAL objrtn	Class_cm_gNewClass(object self, char *name, int ivsize, int cvsize, 
			 object superclasses, va_list _rest_)
#endif
{
	object	c;	   /*  new class object			*/
	object	sc;	   /*  superclass object		*/
	int	n;	   /*  number of superclasses		*/
	object	scvp1[MIS];/*  array of superclasses		*/
	object	scvp2[MIS];/*  array of meta superclasses	*/
	object	mc;	   /*  metaclass			*/
	char	meta[256]; /*  metaclass name			*/
#if	DPP_STRATEGY == 1
	va_list	_rest_;

	va_start(_rest_, superclasses);
#endif

	if (superclasses)
		for (n=0, sc=superclasses ; sc && n < MIS ; sc = GetArg(object), ++n)  {
			ChkArg(sc, n+5);
			if (!IsClass(sc))  {
				snprintf(meta, sizeof(meta), "gNewClass(Class..) argument %d is not a class.\n", n+5);
				gError(self, meta);
			}
			scvp1[n] = sc;
			scvp2[n] = ClassOf(sc);
		}
	else  {
		scvp1[0] = Object_c;
		scvp2[0] = metaObject;
		n = 1;
	}
	if (superclasses  &&  n == MIS  &&  sc)  {	/*  sc is the argument after the MIS'th  */
		snprintf(meta, sizeof(meta), "Attempt to create class %s with more than %d superclasses", name, MIS);
		gError(self, meta);
	}

	snprintf(meta, sizeof(meta), "meta%s", name);

	n = n > MIS ? MIS : n;

	mc = NewClass3(self, meta, cvsize, MetaClass_c, 1, n, scvp2);
	c = NewClass3(self, name, ivsize, mc, 0, n, scvp1);
	
	return(c);
}

void	*GetIVptr(object obj, object cls)
{
	Behavior_iv_t		*cv;
	iv_offset_def_list	*v;

	/*  cls not validated for the sake of speed  */

	cv = SCIV(ClassOf(obj));
	if (cls == ClassOf(obj))
		return (char *) obj + cv->direct_iv_offset;
	for (v=cv->all_superclasses ; v ; v=v->next)
		if (v->superclass == cls)
			return (char *) obj + v->iv_offset;
	return NULL;
}

imeth	objrtn	Object_im_gDispose(object self)
{
	Behavior_iv_t	*cv;
#ifndef	BOEHM_GC
	free_list	*fl;
#endif
	if (self->tag & ALLOC_STACK) {
		self->tag = (OBJ_FREE | ALLOC_STACK);
		return NULL;
	}
	cv = SCIV(ClassOf(self));
	/*  The GC rebuilds free lists from the tags under cv->cs, so a FREE
	    tag must never be seen before the object is on the free list.  */
	ENTERCRITICALSECTION(cv->cs);
	if (self->tag & OBJ_FREE)  {
		LEAVECRITICALSECTION(cv->cs);
		return NULL;
	}
	self->tag = (OBJ_FREE | ALLOC_HEAP);
#ifndef	BOEHM_GC
#ifdef	ENABLE_CHECK_FREE_LIST
	{
		// set to known value for testing memory overwrites
		int sz = cv->effective_iv_size - sizeof(free_list);
		unsigned char *p = (unsigned char *) self + sizeof(free_list);
		while (sz--)
			*p++ = 0xff;
	}
#endif
	fl = (free_list *) self;
	fl->next = cv->fl;
	cv->fl = fl;
	cv->nai++;
/*
	set_class(self, NULL);
	free(self);
*/
#endif
	cv->ni--;
	ENTERCRITICALSECTION(CMU_CS);
	CMU -= cv->effective_iv_size;
	LEAVECRITICALSECTION(CMU_CS);
	LEAVECRITICALSECTION(cv->cs);
	return NULL;
}

/*  garbage collector code   */

/*   non-recursive marker   */

cmeth	void	Dynace_cm_gMarkObject(object self, object obj)
{
#ifdef	BOEHM_GC
	USE(self);
	USE(obj);
#else
	char	**p = NULL;
	int	sz;	/*  byte offset of the slot being scanned  */
	object	rtn = NULL, nxt, slot_tmp_;

	USE(self);
 recurse:
	obj->tag = OBJ_MARKED | (ALLOC_MASK & obj->tag);
	if (ClassOf(obj) == WeakPointer_c) {	/*  not the macro: it may initialize the class  */
		sz = 0;
		goto pop_recursion;
	}
	p =  (char **) (obj + 1);
	sz = (int) (SCIV(ClassOf(obj))->effective_iv_size - (EVEN(sizeof(Object_iv_t)) + sizeof(char *)));
	while (sz >= 0)  {
		nxt = SLOT_GET((char *) p + sz);
		if (IsObj(nxt))  {
			if (nxt->tag & OBJ_USED)  {
				/*  mark & save sz  */
				obj->tag = OBJ_MARKED | (ALLOC_MASK & obj->tag);
				obj->siz = (unsigned short) (sz / 2);	/*  sz is always even; see MAX_IV_SIZE  */

				/*  reverse link  */
				SLOT_PUT((char *) p + sz, rtn);
				rtn = obj;

				/*  create new environment  */
				obj = nxt;

				/*  recurse  */
				goto recurse;
			}
 pop_recursion:
			sz -= (int)sizeof(char *);
		} else
			sz -= 2;
	}

	if (!rtn)
		return;    /*  all done  */

	/*  get old sz  */
	sz = 2 * (int) rtn->siz;
	rtn->siz = 0;

	p = (char **) (rtn + 1);
	nxt = rtn;
	rtn = SLOT_GET((char *) p + sz);
	SLOT_PUT((char *) p + sz, obj);

	/*  pop recursion  */
	obj = nxt;
	goto pop_recursion;
#endif	/*  !BOEHM_GC  */
}

NO_SANITIZE_ADDRESS
cmeth	void	Dynace_cm_gMarkRange(object self, char _HUGE_ **from, char _HUGE_ **to)
{
#ifdef	BOEHM_GC
	USE(self);
	USE(from);
	USE(to);
#else
	object	obj, slot_tmp_;
	
	USE(self);
#ifdef	ALIGN4
	from = (char _HUGE_ **) EVEN(from);
	to   = (char _HUGE_ **) ((intptr_t) to & ~(intptr_t) 3);
#else
	if ((intptr_t) from & 1L)
		from = (char _HUGE_ **) ((char _HUGE_ *) from + 1);
	if ((intptr_t) to & 1L)
		to = (char _HUGE_ **) ((char _HUGE_ *) to - 1);
#endif
	/*  each probe reads a whole pointer, which must lie within the range  */
	while ((char _HUGE_ *) from + sizeof(char *) <= (char _HUGE_ *) to)  {
		obj = SLOT_GET(from);
		if (IsObj(obj))  {
			if (obj->tag & OBJ_USED)
				Dynace_cm_gMarkObject(Dynace_c, obj);
			from = (char _HUGE_ **)((char _HUGE_ *) from + (int)sizeof(char *));
		} else
			from = (char _HUGE_ **)((char _HUGE_ *) from + 2);
	}
#endif  /*  !BOEHM_GC   */
}

#ifdef	BOEHM_GC

LOCAL	void	dispose_boehm_gc(object obj, void *p)
{
	Behavior_iv_t	*cv;

	USE(p);
	INHIBIT_THREADER;
	cv = SCIV(ClassOf(obj));
	if (obj->tag & OBJ_USED  &&  !cv->ncg)
		gGCDispose(obj);
	ENABLE_THREADER;
}

cmeth	object	Dynace_cm_gDumpObjects(object self, char *file, int type)
{
	return self;
}

cmeth	object	Dynace_cm_gDumpObjectsString(object self, int type)
{
	return NULL;
}

cmeth	object	Dynace_cm_gDumpObjectsDiff(object self, object sd1, object sd2)
{
	return NULL;
}
	
#else

LOCAL	long	count_instances(object cls)
{
	object	obj;
	Behavior_iv_t	*cv = SCIV(cls);
	instance_block	*ib;
	int	is=0, n;
	long	num = 0L;
	char	*p;

	ENTERCRITICALSECTION(cv->cs);	/*  the GC frees blocks under it  */
	if (ib = cv->ib)
		is =  cv->effective_iv_size;
	while (ib)  {
		p = (char *) (ib + 1);
		for (n=0 ; n++ != cv->nipib ; )  {
			obj = (object) p;
			if (obj->tag & OBJ_USED)
				num++;
			p += is;
		}
		ib = ib->next;
	}
	LEAVECRITICALSECTION(cv->cs);
	return num;
}

cmeth	object	Dynace_cm_gDumpObjects(object self, char *file, int type)
{
#ifndef	__COSMIC__
	object	c;
	long	num;
	FILE	*fp;

	fp = fopen(file, "w");
	if (!fp)
		return NULL;
	ENTERCRITICALSECTION(MCL_CS);	/*  see Class_cm_gGetAll  */
	c = MCL;
	LEAVECRITICALSECTION(MCL_CS);
	for ( ; c ; c=SCIV(c)->next)
		if (type  ||  (!IsaMetaClass(c)  &&  c != MetaClass  &&  c != Method  &&  c != GenericFunction))
			if (num = count_instances(c))
				fprintf(fp, "%s\t%ld\n", SCIV(c)->name, num);
	fclose(fp);
#endif
	return self;
}

cmeth	object	Dynace_cm_gDumpObjectsString(object self, int type)
{
#ifndef	__COSMIC__
	object	c, sd, val;
	long	num;

	sd = gNewWithInt(StringDictionary, 201);
	ENTERCRITICALSECTION(MCL_CS);	/*  see Class_cm_gGetAll  */
	c = MCL;
	LEAVECRITICALSECTION(MCL_CS);
	for ( ; c ; c=SCIV(c)->next)
		if (type  ||  (!IsaMetaClass(c)  &&  c != MetaClass  &&  c != Method  &&  c != GenericFunction)) {
			num = count_instances(c);
			if (!strcmp(SCIV(c)->name, "StringDictionary"))
				num--;
			if (num)
				gAddStr(sd, SCIV(c)->name, gNewWithLong(LongInteger, num));
		}
	if (val = gFindValueStr(sd, "LongInteger"))
		gChangeLongValue(val, count_instances(LongInteger) - gSize(sd));
	if (val = gFindValueStr(sd, "StringAssociation"))
		gChangeLongValue(val, count_instances(StringAssociation) - gSize(sd));
	if (val = gFindValueStr(sd, "String"))
		gChangeLongValue(val, count_instances(String) - gSize(sd));
	return sd;
#endif
	return NULL;
}

cmeth	object	Dynace_cm_gDumpObjectsDiff(object self, object sd1, object sd2)
{
	object	diff = gNewWithInt(StringDictionary, 201);
	object	seq, sa, val2;
	char	*str;
	long	num, num2;
	int	s1 = gSize(sd1);

	for (seq=gSequence(sd1) ; sa = gNext(seq) ; ) {
		str = gStringKey(sa);
		num = gLongValue(gValue(sa));
		val2 = gFindValueStr(sd2, str);
		if (!val2)
			gAddStr(diff, str, gNewWithLong(LongInteger, -num));
		else {
			num2 = gLongValue(val2);
			if (!strcmp(str, "StringDictionary"))
				num2--;
			if (!strcmp(str, "StringAssociation"))
				num2 -= s1;
			if (!strcmp(str, "LongInteger"))
				num2 -= s1;
			if (!strcmp(str, "String"))
				num2 -= s1;
			if (num != num2)
				gAddStr(diff, str, gNewWithLong(LongInteger, num2-num));
		}
	}
	for (seq=gSequence(sd2) ; sa = gNext(seq) ; ) {
		str = gStringKey(sa);
		if (!gFindStr(sd1, str)) {
			num = gLongValue(gValue(sa));
			if (!strcmp(str, "StringDictionary"))
				num--;
			if (!strcmp(str, "StringAssociation"))
				num -= s1;
			if (!strcmp(str, "LongInteger"))
				num -= s1;
			if (!strcmp(str, "String"))
				num -= s1;
			if (num)
				gAddStr(diff, str, gNewWithLong(LongInteger, num));
		}
	}
	return diff;
}

cmeth	object	Dynace_cm_gMarkMemoryBeginning(object self)
{
	String;
	StringAssociation;
	Set;
	StringDictionary;
	File;
	LongInteger;
	return gDumpObjectsString(Dynace, 0);
}

cmeth	object	Dynace_cm_gDumpMemoryDiff(object self, object d1, char *fname)
{
	object	d2 = gDumpObjectsString(Dynace, 0);
	object	seq, sa, f;
	int	n = 0;
	char	buf[100];

	object diff = gDumpObjectsDiff(Dynace, d1, d2);
	f = gOpenFile(File, fname, "wt");
	seq = gSequence(diff);
	while (sa = gNext(seq)) {
		object k = gKey(sa);
		object v = gValue(sa);
		snprintf(buf, sizeof buf, "%s %ld\n", gStringValue(k), gLongValue(v));
		gWrite(f, buf, (int) strlen(buf));
		n++;
	}
	if (!n) {
		strcpy(buf, "No objects found.\n");
		gWrite(f, buf, (int) strlen(buf));
	}
	gDispose(f);
	gDeepDispose(d2);
	gDeepDispose(diff);
	return self;
}

LOCAL	void	rebuild_free_list(Behavior_iv_t *cv, int is)
{
	instance_block	*ib;
	int	i;
	free_list	*fl;

	cv->fl = NULL;
	for (ib=cv->ib ; ib ; ib=ib->next)  {
		fl = (free_list *) (ib + 1);
		for (i=0 ; i++ != cv->nipib ; )  {
			if (((object) fl)->tag & OBJ_FREE)  {
				fl->next = cv->fl;
				cv->fl = fl;
			}
			fl = (free_list *) ((char *) fl + is);
		}
	}
}

/*  The sweep runs in two passes.  doom_unmarked runs while every other
    thread is stopped: it turns the marked objects back into ordinary ones and
    tags the unreachable ones DOOMED (OBJ_MARKED with siz DOOMED_SIZ, which
    marking never produces).  A doomed object still passes IsObj, so a
    gGCDispose method may use another doomed object, but its serial number is
    complemented so a WeakPointer no longer returns it.  It gets its own
    number back when it is revived for its gGCDispose, which may keep it.  dispose_doomed then runs
    with the other threads going again, since gGCDispose methods may need
    locks they hold.  No thread can reach a doomed object, so only the GC
    touches it.  */

#define	DOOMED_SIZ	0xFFFF
#define	IS_DOOMED(obj)	(((obj)->tag & OBJ_MASK) == OBJ_MARKED  &&  (obj)->siz == DOOMED_SIZ)

LOCAL	void	doom_unmarked(void)
{
	object	c, obj;
	Behavior_iv_t	*cv;
	instance_block	*ib;
	int	is, n;
	char	*p;

	MetaClass_c->tag = (OBJ_USED | ALLOC_HEAP);  /*  MetaClass not in any storage bin */
	for (c=MCL ; c ; c=cv->next)  {
		cv = SCIV(c);
		is = cv->effective_iv_size;
		for (ib=cv->ib ; ib ; ib=ib->next)  {
			p = (char *) (ib + 1);
			for (n=0 ; n++ != cv->nipib ; p += is)  {
				obj = (object) p;
				if (obj->tag & OBJ_MARKED)  {
					obj->tag = OBJ_USED | (ALLOC_MASK & obj->tag);
					obj->siz = 0;
				} else if ((obj->tag & OBJ_USED)  &&  !cv->ncg)  {
					obj->tag = OBJ_MARKED | (ALLOC_MASK & obj->tag);
					obj->siz = DOOMED_SIZ;
					obj->sn = ~obj->sn;
				}
			}
		}
	}
}

/*  free the blocks whose objects are all free  */

LOCAL	void	reclaim_blocks(Behavior_iv_t *cv)
{
	instance_block	*ib;
	instance_block	*pib = NULL;	/*  previous instance block  */
	instance_block	*nib;		/*  next instance block  */
	int	is = cv->effective_iv_size, n;
	int	f;	/*  the number of free objects in a block  */
	int	rfl = 0;	/*  rebuild free list		*/
	char	*p;

	ENTERCRITICALSECTION(cv->cs);
	for (ib=cv->ib ; ib ; )  {
		p = (char *) (ib + 1);
		for (f=n=0 ; n++ != cv->nipib ; p += is)
			if (((object) p)->tag & OBJ_FREE)
				++f;
		if (f == cv->nipib)  {
			if (pib)
				pib->next = nib = ib->next;
			else
				cv->ib = nib = ib->next;
#if	!defined(SEGMENTED_MEMORY)  &&  !defined(HEAP_HAS_HOLES)
			del_ptr((char *) ib);
#endif
			free(ib);
			ib = nib;
			cv->nib--;
			cv->nai -= cv->nipib;
			rfl = 1;
		}  else  {
			pib = ib;
			ib = ib->next;
		}
	}
	if (rfl)
		rebuild_free_list(cv, is);
	LEAVECRITICALSECTION(cv->cs);
}

LOCAL	void	dispose_doomed(void)
{
	object	c, mcl, obj;
	Behavior_iv_t	*cv;
	instance_block	*ib;
	int	is, n;
	char	*p;
	gGCDispose_t	dfun;	/*  dispose function		*/

	/*  Classes are only prepended to MCL and blocks are only prepended to
	    cv->ib (only the GC removes them), so both lists can be walked from a
	    snapshot of their heads.  Newer blocks hold no doomed objects.  */
	ENTERCRITICALSECTION(MCL_CS);
	mcl = MCL;
	LEAVECRITICALSECTION(MCL_CS);
	for (c=mcl ; c ; c=cv->next)  {
		cv = SCIV(c);
		if (cv->ncg)
			continue;
		ENTERCRITICALSECTION(cv->cs);
		ib = cv->ib;
		LEAVECRITICALSECTION(cv->cs);
		is = cv->effective_iv_size;
		dfun = NULL;
		for ( ; ib ; ib=ib->next)  {
			p = (char *) (ib + 1);
			for (n=0 ; n++ != cv->nipib ; p += is)  {
				obj = (object) p;
				/*  an earlier gGCDispose may have disposed it already  */
				if (!IS_DOOMED(obj))
					continue;
				if (!dfun)
					dfun = imcPointer(c, gGCDispose);
				obj->tag = OBJ_USED | (ALLOC_MASK & obj->tag);
				obj->siz = 0;
				obj->sn = ~obj->sn;
				/*  gGCDispose may decline (Constant, a busy Pipe)  */
				(*(object(*)(object))dfun)(obj);
			}
		}
	}
	for (c=mcl ; c ; c=cv->next)  {
		cv = SCIV(c);
		reclaim_blocks(cv);
	}
}

LOCAL	void	mark_non_collecting_classes(void)
{
	object	c, obj;
	Behavior_iv_t	*cv;
	instance_block	*ib;
	int	is=0, n;
	char	*p;

	ENTERCRITICALSECTION(MCL_CS);
	for (c=MCL ; c ; c=cv->next)  {
		cv = SCIV(c);
		if (!cv->ncg)
			continue;
		is = cv->effective_iv_size;
		ib = cv->ib;
		while (ib)  {
			p = (char *) (ib + 1);
			for (n=0 ; n++ != cv->nipib ; )  {
				obj = (object) p;
				if (obj->tag & OBJ_USED)
					Dynace_cm_gMarkObject(Dynace_c, obj);
				p += is;
			}
			ib = ib->next;
		}
	}
	LEAVECRITICALSECTION(MCL_CS);
}

#endif   /*  !BOEHM_GC  */


LOCAL	void	get_mem_stats(void)
{
	object	c;
	Behavior_iv_t	*cv;
	int	is;
	long long	m = 0;

	ENTERCRITICALSECTION(MCL_CS);
	for (c=MCL ; c ; c=cv->next)  {
		cv = SCIV(c);
		is = cv->effective_iv_size;
		m += (long long) cv->ni * is;
	}
	LEAVECRITICALSECTION(MCL_CS);
	if (m > MBU)
		MBU = m;
	CMU = m;
}

cmeth	objrtn	Dynace_cm_gGC(object self)
{
#ifdef	BOEHM_GC
	ENTERCRITICALSECTION(GC_CS);
	INHIBIT_THREADER;
	GC_gcollect();
#else
	static GMR	*p;
	object	c;
	Behavior_iv_t	*cv;

	char	*top = STACK_TOP();
#ifdef	SPILL_REGISTERS
	jmp_buf	regs;

	/*  Put the callee-saved registers, which may hold the caller's only
	    reference to an object, where the stack scan finds them.  */
	if (setjmp(regs))
		return self;
#endif

	if (!top)
		gError(Dynace_c, "\nDynace: gGC can't locate this thread's stack.\n");
	REGISTER_THREAD();
	ENTERCRITICALSECTION(GC_CS);
	if (GC_running)  {	/*  called from a gGCDispose method  */
		LEAVECRITICALSECTION(GC_CS);
		return self;
	}
	GC_running = 1;
	INHIBIT_THREADER;

	/*  Take every lock that marking and doom_unmarked need before stopping
	    the other threads, so none of them can be stopped holding one.
	    The kernel's marking never dispatches or allocates, but a class's
	    marking function (gMarkingMethod) may dispatch.  MC_CS is held
	    here (it is recursive), and while Marking is set a method lookup
	    takes no class lock and adds nothing to the cache.  Marking
	    functions must not allocate.  */
	ENTERCRITICALSECTION(MCL_CS);
#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
	ENTERCRITICALSECTION(MC_CS);
#endif
	ENTERCRITICALSECTION(GMR_CS);
#ifndef	SEGMENTED_MEMORY
	ENTERCRITICALSECTION(PTR_CS);
#endif
#ifdef	STOP_THE_WORLD
	ENTERCRITICALSECTION(THR_CS);
	if (unscannable_thread())  {
		LEAVECRITICALSECTION(THR_CS);
#ifndef	SEGMENTED_MEMORY
		LEAVECRITICALSECTION(PTR_CS);
#endif
		LEAVECRITICALSECTION(GMR_CS);
#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
		LEAVECRITICALSECTION(MC_CS);
#endif
		LEAVECRITICALSECTION(MCL_CS);
		GC_running = 0;
		ENABLE_THREADER;
		LEAVECRITICALSECTION(GC_CS);
		gError(Dynace_c, "\nDynace: gGC can't locate another thread's stack.\n");
	}
	stop_world();
	Marking = 1;
#endif

#if	0  &&  defined(WIN32)
	/* There is no portable way to do this.  Therefore, you have to mark global variables manually.  */
	_register_global_memory();
#endif

	/*  With native threads every other registered thread is now stopped;
	    mark_threads scans their stacks and registers.  */
	{
		char	*here = STACK_HERE(self);

		/*  On a coroutine or signal stack there is no telling what
		    lies between here and the top of the thread's stack.
		    Such a stack is scanned as registered memory.  */
		if (!OFF_STACK(here))
			Dynace_cm_gMarkRange(Dynace_c, (char _HUGE_ **) here, (char _HUGE_ **) top);
	}
	Dynace_cm_gMarkObject(Dynace_c, MCL);
	Dynace_cm_gMarkObject(Dynace_c, MGL);
	Dynace_cm_gMarkObject(Dynace_c, MML);
	mark_non_collecting_classes();
	
#ifdef _M_IX86  // 32-bit Windows
	{
#define MARK_REG(r)  if (IsObj((object)context.r)  &&  ((object)(context.r))->tag & OBJ_USED) \
			Dynace_cm_gMarkObject(Dynace_c, (object) context.r)
		
		CONTEXT context;
		HANDLE hThread = GetCurrentThread();
		context.ContextFlags = CONTEXT_FULL;
		if (GetThreadContext(hThread, &context)) {
			MARK_REG(Eax);
			MARK_REG(Ebx);
			MARK_REG(Ecx);
			MARK_REG(Edx);
			MARK_REG(Esi);
			MARK_REG(Edi);
			MARK_REG(Ebp);
		}
	}

#elif defined(_M_X64)  // 64-bit Windows
	{
#define MARK_REG(r)  if (IsObj((object)context.r)  &&  ((object)(context.r))->tag & OBJ_USED) \
			Dynace_cm_gMarkObject(Dynace_c, (object) context.r)
		
		CONTEXT context;
		HANDLE hThread = GetCurrentThread();
		context.ContextFlags = CONTEXT_FULL;
		if (GetThreadContext(hThread, &context)) {
			MARK_REG(Rax);
			MARK_REG(Rbx);
			MARK_REG(Rcx);
			MARK_REG(Rdx);
			MARK_REG(Rsi);
			MARK_REG(Rdi);
			MARK_REG(Rbp);
			MARK_REG(R8);
			MARK_REG(R9);
			MARK_REG(R10);
			MARK_REG(R11);
			MARK_REG(R12);
			MARK_REG(R13);
			MARK_REG(R14);
			MARK_REG(R15);
			MARK_REG(Rip);
		}
	}

#elif defined(__GNUC__)  &&  defined(__amd64__)  // 64-bit Linux under GNU CC and intel Mac
#define MARK_REG(r)					\
	__asm__	volatile ("mov %%" #r ", %0" : "=r" (c));	\
	if (IsObj(c)  &&  c->tag & OBJ_USED)		\
		Dynace_cm_gMarkObject(Dynace_c, c)

	MARK_REG(rax);
	MARK_REG(rbx);
	MARK_REG(rcx);
	MARK_REG(rdx);
	MARK_REG(rbp);
	MARK_REG(rsi);
	MARK_REG(rdi);
	MARK_REG(r8);
	MARK_REG(r9);
	MARK_REG(r10);
	MARK_REG(r11);
	MARK_REG(r12);
	MARK_REG(r13);
	MARK_REG(r14);
	MARK_REG(r15);

#elif defined(__GNUC__) &&  defined(__i386__)	// 32-bit Linux
#define MARK_REG(r)					\
	__asm__	("movl %%" #r ",%0" : "=g" (c));	\
	if (IsObj(c)  &&  c->tag & OBJ_USED)		\
		Dynace_cm_gMarkObject(Dynace_c, c)

	MARK_REG(eax);
	MARK_REG(ebx);
	MARK_REG(ecx);
	MARK_REG(edx);
	MARK_REG(edi);
	MARK_REG(esi);
	MARK_REG(ebp);

#elif defined(__APPLE__) && TARGET_CPU_X86_64
#define MARK_REG(r)					\
	__asm__ ("movq %%" #r ", %0" : "=r"(c));	\
	if (IsObj(c)  &&  c->tag & OBJ_USED)		\
		Dynace_cm_gMarkObject(Dynace_c, c)

	MARK_REG(rax);
	MARK_REG(rbx);
	MARK_REG(rcx);
	MARK_REG(rdx);
	MARK_REG(rbp);
	MARK_REG(rsi);
	MARK_REG(rdi);
	MARK_REG(r8);
	MARK_REG(r9);
	MARK_REG(r10);
	MARK_REG(r11);
	MARK_REG(r12);
	MARK_REG(r13);
	MARK_REG(r14);
	MARK_REG(r15);

#elif (defined(__APPLE__) && TARGET_CPU_ARM64) || defined(__aarch64__) || defined(__ARM_ARCH_ISA_A64)
#define MARK_REG(r)					\
	__asm__ ("mov %0, " #r : "=r"(c));		\
	if (IsObj(c)  &&  c->tag & OBJ_USED)		\
		Dynace_cm_gMarkObject(Dynace_c, c)

	MARK_REG(x0);
	MARK_REG(x1);
	MARK_REG(x2);
	MARK_REG(x3);
	MARK_REG(x4);
	MARK_REG(x5);
	MARK_REG(x6);
	MARK_REG(x7);
	MARK_REG(x8);
	MARK_REG(x9);
	MARK_REG(x10);
	MARK_REG(x11);
	MARK_REG(x12);
	MARK_REG(x13);
	MARK_REG(x14);
	MARK_REG(x15);
	MARK_REG(x16);
	MARK_REG(x17);
	MARK_REG(x18);
	MARK_REG(x19);
	MARK_REG(x20);
	MARK_REG(x21);
	MARK_REG(x22);
	MARK_REG(x23);
	MARK_REG(x24);
	MARK_REG(x25);
	MARK_REG(x26);
	MARK_REG(x27);
	MARK_REG(x28);
	MARK_REG(x29);
	MARK_REG(x30);

#elif defined(__arm__)   /*  32-bit ARM  */
#undef MARK_REG
#define MARK_REG(r)					\
	__asm__ ("mov %0, " #r : "=r"(c));		\
	if (IsObj(c)  &&  c->tag & OBJ_USED)		\
		Dynace_cm_gMarkObject(Dynace_c, c)

	MARK_REG(r0);
	MARK_REG(r1);
	MARK_REG(r2);
	MARK_REG(r3);
	MARK_REG(r4);
	MARK_REG(r5);
	MARK_REG(r6);
	MARK_REG(r7);
	MARK_REG(r8);
	MARK_REG(r9);
	MARK_REG(r10);
	MARK_REG(r11);
	MARK_REG(r12);

#elif defined(sparc)
	asm("t 3");	/* flush out registers onto the stack */
#else

	/* In this case we are dealing with a platform that the GC has not yet been ported.
	   This port is unnecessary if you're not using the GC.  Simply commend out the #error.
	   On the other hand, we just need to mark the registers on your platform here.
	   The above examples should be all you need.
	*/
#error "There is no port for the GC on this platform."
	
#endif

	for (p=LGMR ; p ; p=p->next)
		Dynace_cm_gMarkRange(Dynace_c, (char _HUGE_ **) p->beg,
				     (char _HUGE_ **)((char *) p->beg + p->size));

	for (c=MCL ; c ; c = cv->next)  {
		cv = SCIV(c);
		if (cv->markfun)
			(*(void(*)(object))cv->markfun)(c);
	}
#ifdef	STOP_THE_WORLD
	mark_threads();
#endif
	doom_unmarked();
#ifdef	STOP_THE_WORLD
	Marking = 0;
	start_world();
	LEAVECRITICALSECTION(THR_CS);
#endif
#ifndef	SEGMENTED_MEMORY
	LEAVECRITICALSECTION(PTR_CS);
#endif
	LEAVECRITICALSECTION(GMR_CS);
#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
	LEAVECRITICALSECTION(MC_CS);
#endif
	LEAVECRITICALSECTION(MCL_CS);
	dispose_doomed();
#endif  /*  !BOEHM_GC  */
	get_mem_stats();
	NGC++;
	ENABLE_THREADER;
	GC_running = 0;
	LEAVECRITICALSECTION(GC_CS);
	return self;
}

/*  misc kernel methods  */

cmeth	void	*Dynace_cm_gRegisterMemory(object self, void *beg, long size)
{
	GMR	*p;

	USE(self);
	ENTERCRITICALSECTION(GMR_CS);
	p = new_gmr();
	p->prev = NULL;
	if (p->next = LGMR)
		LGMR->prev = p;
	LGMR = p;
	p->beg = beg;
	p->size = size;
	LEAVECRITICALSECTION(GMR_CS);
	return (void *) p;
}

#if 0
//cmeth	void	Dynace_cm_gRemoveAllRegisteredMemory(object self)
{
	GMR	*next;

	USE(self);
	ENTERCRITICALSECTION(GMR_CS);
	while (LGMR) {
		next = LGMR->next;
		LGMR->next = FGMR;
		FGMR = LGMR;
		LGMR = next;
	}
	LEAVECRITICALSECTION(GMR_CS);
}
#endif

cmeth	void	Dynace_cm_gRemoveRegisteredMemory(object self, void *pp)
{
	GMR	*p = (GMR *) pp;
	USE(self);
	ENTERCRITICALSECTION(GMR_CS);
	if (p->next)
		p->next->prev = p->prev;
	if (p->prev)
		p->prev->next = p->next;
	else
		LGMR = p->next;
	free_gmr(p);
	LEAVECRITICALSECTION(GMR_CS);
}

cmeth	void	*Dynace_cm_gChangeRegisteredMemory(object self, void *pp, void *beg, long size)
{
	GMR	*p = (GMR *) pp;
	USE(self);
	ENTERCRITICALSECTION(GMR_CS);
	p->beg = beg;
	p->size = size;
	LEAVECRITICALSECTION(GMR_CS);
	return (void *) p;
}

LOCAL	long	saturate(long long v)
{
	return v > LONG_MAX ? LONG_MAX : (long) v;
}

cmeth	long	Dynace_cm_gMaxAfterGC(object self)
{
	USE(self);
	return saturate(MBU ? MBU : CMU);
}

cmeth	long	Dynace_cm_gMaxMemUsed(object self)
{
	USE(self);
	return saturate(MSU);
}

cmeth	long	Dynace_cm_gCurMemUsed(object self)
{
	USE(self);
	return saturate(CMU);
}

cmeth	long	Dynace_cm_gNumbGC(object self)
{
	USE(self);
	return NGC;
}

/* The following Exception code courtesy of Kaelin Colclasure
   Modified by Blake McBride  */

	
static object _dynace_signal(object);

object (*__dynace_signal)(object) = _dynace_signal;

object	_catchKind(object *condp, object cls)
{
	object result = NULL;

	if (gIsKindOf(*condp, cls)) {
		result = *condp;
		*condp = NULL;
	}
	return result;
}

/*  Handlers (withHandling etc.) live in HandlerCtx structures on the stack,
    tagged with _SIG1/_SIG2.  They are found by scanning up the stack
    from this frame.  HandlerCtx starts with longs, so stepping by sizeof(long)
    keeps every probe aligned.  */

/*  The number for a new handler context (see dynl.h).  A native thread has
    its own stack, and so its own count.  */

unsigned long	_dynace_handler_seq(void)
{
#ifdef	NATIVE_THREADS
	static	THREAD_LOCAL	unsigned long	seq;
#else
	static	unsigned long	seq;
#endif

	return ++seq;
}

/*  The live handler context set up last before number limit (0: of all).
    When the top of the stack isn't known the scan can't cover it all, and
    the nearest context is taken.  */

NO_SANITIZE_ADDRESS
LOCAL	HandlerCtx	*find_handler(char *cp, unsigned long limit)
{
	char	*top = NULL;
	HandlerCtx	*c, *best = NULL;

	/*  A green thread other than the one that started the threader must not
	    reach the part of main's frame that all threads share.  */
	if (__dynace_handler_top)
		top = (*__dynace_handler_top)();
	if (!top)
		top = STACK_TOP();	/*  NULL if unknown: scan until found  */
	if (top  &&  OFF_STACK(cp))  {
		/*  on a coroutine or signal stack:  it ends where its
		    registered memory does, if it was registered  */
		top = other_stack_top(cp);
	}

	for (cp += sizeof(long) ; !top  ||  cp + 2 * sizeof(long) <= top ; cp += sizeof(long))
		if (((long *) cp)[0] == _SIG1  &&  ((long *) cp)[1] == _SIG2)  {
			c = (HandlerCtx *) cp;
			if (limit  &&  c->seq >= limit)
				continue;
			if (!top)
				return c;
			if (!best  ||  c->seq > best->seq)
				best = c;
		}
	return best;
}

object	_dynace_signal(object cond)
{
	char	*cp = (char *)&cond;
	HandlerCtx *ctxp;
	object	result;
	unsigned long	limit = 0;

keep_looking:
	ctxp = find_handler(cp, limit);
	if (!ctxp)  {	/*  no handler  */
		char	buf[256];

		if (!gIsKindOf(cond, Error))
			return gDefaultRestart(cond);
		snprintf(buf, sizeof buf, "\nDynace: unhandled %s condition.\n", gName(ClassOf(cond)));
		return gError(Dynace_c, buf);
	}
	limit = ctxp->seq;	/*  the next one out, if this one won't do  */
	if (ctxp->value != Condition)
		goto keep_looking;
    
	if (gIsKindOf(cond, Error)) {
		ctxp->value = cond;
		longjmp(ctxp->unwind, 1); /* Never returns! */
	}
	if (ctxp->rstrt == callNextRestart)
		goto keep_looking;
	if (ctxp->rstrt != NULL)
		result = (*ctxp->rstrt)(cond);
	else
		result = gDefaultRestart(cond);
	return result;
}

imeth	int	Object_im_gEqual(object self, object obj2)
{
	register	char	*p1, *p2;
	register	int	sz;

	if (EQ(self, obj2))
		return 1;
	ChkArg(obj2, 2);
	if (NEQ(ClassOf(self), ClassOf(obj2)))
		return 0;
	sz = SCIV(ClassOf(self))->effective_iv_size - EVEN(sizeof(Object_iv_t));
	p1 = (char *) (self + 1);
	p2 = (char *) (obj2 + 1);
	while (sz--)
		if (*p1++ != *p2++)
			return 0;
	return 1;
}

imeth	objrtn	Object_im_gCopy(object self)
{
	object	obj2;
	register	int	sz;

	obj2 = Behavior_im_gNew(ClassOf(self));
	sz = SCIV(ClassOf(self))->effective_iv_size;
	memcpy(obj2 + 1, self + 1, sz-EVEN(sizeof(Object_iv_t)));
	return obj2;
}

imeth	int	Object_im_gSize(object self)
{
	return SCIV(ClassOf(self))->effective_iv_size -	EVEN(sizeof(Object_iv_t));
}

imeth	int	Object_im_gBasicSize(object self)
{
	return SCIV(ClassOf(self))->effective_iv_size;
}

imeth	int	Behavior_im_gInstanceSize(object self)
{
	return SCIV(self)->effective_iv_size;
}

#if	DPP_FASTWIDE

/*  empty a generic's method pointer table (all of them if g is NULL), so
    FW_GENERIC goes through _FindMethod again  */

LOCAL	void	clear_method_pointers(object g)
{
	GenericFunction_iv_t	*giv;
	int	n, all = !g;

	ENTERCRITICALSECTION(MGL_CS);
	for (g = all ? MGL : g ; g ; g = all ? giv->next : NULL)  {
		giv = (GenericFunction_iv_t *) (g+1);
		for (n=NUM_CLASSES ; n-- ; )
			giv->mc[n] = NULL;
	}
	LEAVECRITICALSECTION(MGL_CS);
}

#endif

cmeth	int	Dynace_cm_gTrace(object self, int mode)
{
	int	pmode = TRACES;
	USE(self);
	TRACES = mode;
#if	DPP_FASTWIDE
	if (mode > DYNACE_TRACE_OFF)
		clear_method_pointers(NULL);
#endif
	return pmode;
}

/*  Called by Method::gChangeFunction.  Under FASTWIDE the generic's method
    pointer table may hold the old function for any class that dispatched
    through it.  */

void	_Dynace_method_changed(object generic)
{
#if	DPP_FASTWIDE
	clear_method_pointers(generic);
#else
	USE(generic);
#endif
}

LOCAL	void	_Dynace_method_added(object generic)
{
#if	DPP_FASTWIDE
	clear_method_pointers(generic);
#elif	!defined(NO_CACHE)
	cache_forget(generic);
#else
	USE(generic);
#endif
}

LOCAL	void	init_critical_sections(void)
{
#if defined(NATIVE_THREADS) &&  !defined(_WIN32)
	pthread_mutexattr_init(&_mutex_attr);
	pthread_mutexattr_settype(&_mutex_attr, PTHREAD_MUTEX_RECURSIVE);
#endif
#ifdef	HEAP_HAS_HOLES
	_Dynace_malloc_init();
#endif
	INITIALIZECRITICALSECTION(_CI_CS_);
	INITIALIZECRITICALSECTION(MCL_CS);
	INITIALIZECRITICALSECTION(MGL_CS);
	INITIALIZECRITICALSECTION(MML_CS);
	INITIALIZECRITICALSECTION(GMR_CS);
	INITIALIZECRITICALSECTION(GC_CS);
	INITIALIZECRITICALSECTION(CMU_CS);
#ifdef	STOP_THE_WORLD
	INITIALIZECRITICALSECTION(THR_CS);
#endif
#ifdef	SEGMENTED_MEMORY
	INITIALIZECRITICALSECTION(MSL_CS);
#elif	!defined(BOEHM_GC)
	INITIALIZECRITICALSECTION(PTR_CS);
#endif
#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
	INITIALIZECRITICALSECTION(MC_CS);
#endif
#ifdef	USE_SIGNAL
	INITIALIZECRITICALSECTION(SSE_CS);
#endif
}

/*  Where the stack top comes from:
	Windows (MSVC, MinGW)		the TEB
	macOS				pthread_get_stackaddr_np
	glibc				__libc_stack_end in the initial thread,
					otherwise pthread_getattr_np
	musl, bionic, Cygwin		pthread_getattr_np
	FreeBSD, NetBSD, DragonFly	pthread_attr_get_np
	OpenBSD				pthread_stackseg_np
	Solaris				thr_stksegment
    The BSD calls live in the pthread library, so they are used only with
    native threads, and so is pthread_getattr_np before glibc 2.34.  */

#if defined(_WIN32)
#elif defined(__APPLE__)
#include <pthread.h>
#elif defined(__linux__)  &&  defined(__GLIBC__)
#include <unistd.h>
#include <sys/syscall.h>
#include <sys/resource.h>
extern	void	*__libc_stack_end;
#if defined(NATIVE_THREADS)  ||  __GLIBC_PREREQ(2, 34)
#include <pthread.h>
#define	STACK_GETATTR_NP
#endif
#elif defined(__linux__)  ||  defined(__CYGWIN__)
#include <pthread.h>
#define	STACK_GETATTR_NP
#ifdef	__linux__
#include <unistd.h>
#include <sys/syscall.h>
#include <sys/resource.h>
#define	STACK_GROWS_LATER	/*  see os_stack_range  */
#endif
#elif (defined(__FreeBSD__)  ||  defined(__DragonFly__)  ||  defined(__NetBSD__))  &&  defined(NATIVE_THREADS)
#include <pthread.h>
#ifndef	__NetBSD__
#include <pthread_np.h>
#endif
#define	STACK_ATTR_GET_NP
#elif defined(__OpenBSD__)  &&  defined(NATIVE_THREADS)
#include <pthread.h>
#include <pthread_np.h>
#define	STACK_STACKSEG_NP
#elif defined(__sun)
#include <thread.h>
#include <signal.h>
#define	STACK_THR_STKSEGMENT
#endif

/*  The top (highest address) of the calling thread's stack, backed off one
    pointer so a scan never reads past it, or NULL if it can't be found.
    If low isn't NULL, *low is set to the lowest address of the stack, or
    NULL if that isn't known.  */

LOCAL	char	*os_stack_range(char **low)
{
	char	*top = NULL, *bot = NULL;

#if	defined(_WIN32)
	top = (char *) ((NT_TIB *) NtCurrentTeb())->StackBase;
#if	defined(_WIN32_WINNT)  &&  _WIN32_WINNT >= 0x0602
	{
		ULONG_PTR	lo, hi;

		GetCurrentThreadStackLimits(&lo, &hi);
		bot = (char *) lo;
	}
#endif
#elif defined(__APPLE__)
	top = (char *) pthread_get_stackaddr_np(pthread_self());
	/*  some releases understate the main thread's stack size  */
	if (!pthread_main_np())
		bot = top - pthread_get_stacksize_np(pthread_self());
#else
#if	defined(__linux__)  &&  defined(__GLIBC__)
	/*  __libc_stack_end bounds only the initial thread's stack.  A child
	    forked from another thread also has tid == pid, but it runs on
	    that thread's stack, so the current frame must lie within the
	    stack size limit below __libc_stack_end.  */
	if (syscall(SYS_gettid) == getpid())  {
		char	*end = (char *) __libc_stack_end;
		char	*here = (char *) &top;
		size_t	max = (size_t) 1 << 30;	/*  if unlimited  */
		struct rlimit	rl;

		if (!getrlimit(RLIMIT_STACK, &rl)  &&  rl.rlim_cur != RLIM_INFINITY  &&  rl.rlim_cur < max)
			max = (size_t) rl.rlim_cur;
		if (here < end  &&  (size_t) (end - here) <= max)  {
			top = end;
			bot = (size_t) end > max ? end - max : NULL;
		}
	}
#endif
#if	defined(STACK_GETATTR_NP)  ||  defined(STACK_ATTR_GET_NP)
	if (!top)  {
		pthread_attr_t	attr;
		void	*addr;
		size_t	size;
		int	r;

#ifdef	STACK_GETATTR_NP
		r = pthread_getattr_np(pthread_self(), &attr);
#else
		if (!(r = pthread_attr_init(&attr))  &&  (r = pthread_attr_get_np(pthread_self(), &attr)))
			pthread_attr_destroy(&attr);
#endif
		if (!r)  {
			if (!pthread_attr_getstack(&attr, &addr, &size))  {
				bot = (char *) addr;
				top = (char *) addr + size;
#ifdef	STACK_GROWS_LATER
				/*  For the initial thread musl reports only the
				    part of the stack mapped so far, and the stack
				    grows below that later.  Its low end is the
				    stack size limit below the top; with no limit
				    it isn't known.  (A child forked from another
				    thread also has tid == pid.  Its stack is
				    reported in full, and the lower bound is kept.)  */
				if (syscall(SYS_gettid) == getpid())  {
					struct rlimit	rl;

					if (getrlimit(RLIMIT_STACK, &rl)  ||  rl.rlim_cur == RLIM_INFINITY)
						bot = NULL;
					else if ((size_t) top <= (size_t) rl.rlim_cur)
						bot = NULL;
					else if (top - (size_t) rl.rlim_cur < bot)
						bot = top - (size_t) rl.rlim_cur;
				}
#endif
			}
			pthread_attr_destroy(&attr);
		}
	}
#elif	defined(STACK_STACKSEG_NP)
	{
		stack_t	ss;

		if (!pthread_stackseg_np(pthread_self(), &ss))  {
			top = (char *) ss.ss_sp;	/*  the top, not the base  */
			bot = top - ss.ss_size;
		}
	}
#elif	defined(STACK_THR_STKSEGMENT)
	{
		stack_t	ss;

		if (!thr_stksegment(&ss))  {
			top = (char *) ss.ss_sp;	/*  the top, not the base  */
			bot = top - ss.ss_size;
		}
	}
#endif
#endif
	if (low)
		*low = top ? bot : NULL;
	if (top)
		top -= sizeof(char *);
	return top;
}

#define	os_stack_top()	os_stack_range(NULL)

/*  The stack beginning passed to InitDynace (normally &argc) only covers the
    part of main's frame below that variable.  The compiler is free to keep
    object pointers in main's frame above it, where the GC would never see them
    and would free live objects.  So, when the OS tells us where the stack
    really begins, use that instead.  */

LOCAL	char	*stack_beginning(void *sb)
{
	char	*top = os_stack_top();

	return top > (char *) sb ? top : (char *) sb;
}

#ifdef	NATIVE_THREADS

/*  The stack top of a thread other than the one that called InitKernel  */

LOCAL	char	*thread_stack_top(void)
{
	return ThreadStackTop = os_stack_range(&ThreadStackLow);
}

#endif

#ifdef	STOP_THE_WORLD

/*  remove an exiting thread  */

LOCAL	void	unregister_thread(void *p)
{
	ThreadRec	*r = (ThreadRec *) p, **pp;

	if (!r)
		return;
	ENTERCRITICALSECTION(THR_CS);
	for (pp=&Threads ; *pp ; pp=&(*pp)->next)
		if (*pp == r)  {
			*pp = r->next;
			break;
		}
	LEAVECRITICALSECTION(THR_CS);
	if (MyThread == r)  {
		MyThread = NULL;
		_Dynace_thread_known = 0;
	}
#ifdef	_WIN32
	CloseHandle(r->h);
#endif
	real_free(r);
}

#ifdef	_WIN32

static	DWORD	FlsIdx = FLS_OUT_OF_INDEXES;

LOCAL	VOID	WINAPI	fls_unregister(PVOID p)
{
	unregister_thread(p);
}

#else

static	pthread_key_t	ThreadKey;
static	int	GC_ack[2], GC_resume[2];	/*  pipes  */
static	int	Nstopped;		/*  threads stop_world stopped  */

LOCAL	void	stw_fatal(const char *msg)
{
	ssize_t	r = write(2, msg, strlen(msg));

	USE(r);
	abort();
}

LOCAL	void	stw_write(int fd)
{
	char	c = 0;
	ssize_t	n;

	while ((n = write(fd, &c, 1)) != 1)
		if (n < 0  &&  errno != EINTR)
			stw_fatal("\nDynace: GC thread stop pipe write failed.\n");
}

LOCAL	void	stw_read(int fd)
{
	char	c;
	ssize_t	n;

	while ((n = read(fd, &c, 1)) != 1)
		if (n == 0  ||  errno != EINTR)
			stw_fatal("\nDynace: GC thread stop pipe read failed.\n");
}

LOCAL	int	stw_pipes(void)
{
	int	i;

	if (pipe(GC_ack)  ||  pipe(GC_resume))
		return -1;
	for (i=0 ; i < 2 ; i++)  {
		fcntl(GC_ack[i], F_SETFD, FD_CLOEXEC);
		fcntl(GC_resume[i], F_SETFD, FD_CLOEXEC);
	}
	return 0;
}

/*  Runs in each thread the GC stops.  The interrupted registers are saved
    in the signal frame, which is on the thread's stack above sp.  The second
    acknowledgement tells the GC this thread is done with its record and its
    resume byte, so the next GC can't be confused by a slow thread.  */

LOCAL	void	stop_handler(int sig)
{
	int	e = errno;
	ThreadRec	*r;
	jmp_buf	jb;

	USE(sig);
	if (!World_stopped)
		return;
	for (r=Threads ; r  &&  !pthread_equal(r->tid, pthread_self()) ; r=r->next);
	if (!r  ||  !r->stop_req)
		return;
	r->stop_req = 0;
	setjmp(jb);		/*  spill callee-saved registers too  */
	r->sp = STACK_HERE(jb);
	stw_write(GC_ack[1]);
	stw_read(GC_resume[0]);
	r->sp = NULL;
	stw_write(GC_ack[1]);
	errno = e;
}

/*  After a fork only the forking thread exists.  The pipes are shared with
    the parent, so the child gets its own.  THR_CS is held across the fork so
    the registry is consistent.  */

LOCAL	void	atfork_prepare(void)
{
	ENTERCRITICALSECTION(THR_CS);
}

LOCAL	void	atfork_parent(void)
{
	LEAVECRITICALSECTION(THR_CS);
}

LOCAL	void	atfork_child(void)
{
	Threads = MyThread;
	if (MyThread)  {
		MyThread->next = NULL;
		MyThread->tid = pthread_self();
	}
	close(GC_ack[0]);
	close(GC_ack[1]);
	close(GC_resume[0]);
	close(GC_resume[1]);
	if (stw_pipes())
		Stw_ready = 0;
	/*  THR_CS is recursive, so it belongs to the parent's thread id and
	    can't be unlocked here  */
	INITIALIZECRITICALSECTION(THR_CS);
}

#endif

LOCAL	void	init_stop_the_world(void)
{
#ifdef	_WIN32
	if ((FlsIdx = FlsAlloc(fls_unregister)) == FLS_OUT_OF_INDEXES)
		return;
#else
	struct	sigaction	sa;

	if (pthread_key_create(&ThreadKey, unregister_thread)  ||  stw_pipes())
		return;
	memset(&sa, 0, sizeof sa);
	sa.sa_handler = stop_handler;
	sa.sa_flags = SA_RESTART;
	sigfillset(&sa.sa_mask);
	sigdelset(&sa.sa_mask, SIGSEGV);
	sigdelset(&sa.sa_mask, SIGBUS);
	sigdelset(&sa.sa_mask, SIGILL);
	sigdelset(&sa.sa_mask, SIGFPE);
	sigdelset(&sa.sa_mask, SIGABRT);
	if (sigaction(DYNACE_GC_SIGNAL, &sa, NULL))
		return;
	pthread_atfork(atfork_prepare, atfork_parent, atfork_child);
#endif
	Stw_ready = 1;
	register_thread();
}

/*  Out of memory just leaves the thread unregistered (gError would recurse
    through dispatch).  */

LOCAL	void	register_thread(void)
{
	ThreadRec	*r;

	if (!(r = (ThreadRec *) real_calloc(1, sizeof(ThreadRec))))
		return;
	r->top = STACK_TOP();
	(void) os_stack_range(&r->low);
#ifdef	_WIN32
	if (!DuplicateHandle(GetCurrentProcess(), GetCurrentThread(), GetCurrentProcess(),
			     &r->h, 0, FALSE, DUPLICATE_SAME_ACCESS))  {
		real_free(r);
		return;
	}
#else
	r->tid = pthread_self();
#endif
	ENTERCRITICALSECTION(THR_CS);
	r->next = Threads;
	Threads = r;
	MyThread = r;
	_Dynace_thread_known = 1;
	LEAVECRITICALSECTION(THR_CS);
#ifdef	_WIN32
	FlsSetValue(FlsIdx, r);
#else
	pthread_setspecific(ThreadKey, r);
#endif
}

/*  true if some other registered thread's stack can't be located  */

LOCAL	int	unscannable_thread(void)
{
	ThreadRec	*r;

	for (r=Threads ; r ; r=r->next)
		if (r != MyThread  &&  !r->top)
			return 1;
	return 0;
}

/*  The GC holds THR_CS from here through start_world.  */

LOCAL	void	stop_world(void)
{
	ThreadRec	*r;
#ifndef	_WIN32
	int	n;
#endif

	World_stopped = 1;
	for (r=Threads ; r ; r=r->next)  {
		r->sp = NULL;
		if (r == MyThread)
			continue;
#ifdef	_WIN32
		r->stop_req = SuspendThread(r->h) != (DWORD) -1;
		if (r->stop_req)  {
			CONTEXT	ctx;

			/*  waits until the suspension has taken effect  */
			memset(&ctx, 0, sizeof ctx);
			ctx.ContextFlags = CONTEXT_CONTROL;
			GetThreadContext(r->h, &ctx);
		}
#else
		r->stop_req = 1;
		if (pthread_kill(r->tid, DYNACE_GC_SIGNAL))
			r->stop_req = 0;
		else
			Nstopped++;
#endif
	}
#ifndef	_WIN32
	for (n=Nstopped ; n-- ; )
		stw_read(GC_ack[0]);
#endif
}

LOCAL	void	mark_threads(void)
{
	ThreadRec	*r;
	char	*sp;

	for (r=Threads ; r ; r=r->next)  {
		if (r == MyThread)
			continue;
#ifdef	_WIN32
		if (!r->stop_req)
			continue;
		{
			CONTEXT	ctx;

			memset(&ctx, 0, sizeof ctx);
			ctx.ContextFlags = CONTEXT_INTEGER | CONTEXT_CONTROL;
			/*  also waits until the suspension has taken effect  */
			if (!GetThreadContext(r->h, &ctx))
				continue;
#define MARK_CTX(x)  if (IsObj((object)(x))  &&  ((object)(x))->tag & OBJ_USED) \
				Dynace_cm_gMarkObject(Dynace_c, (object)(x))
#ifdef	_WIN64
			sp = (char *) ctx.Rsp;
			MARK_CTX(ctx.Rax); MARK_CTX(ctx.Rbx); MARK_CTX(ctx.Rcx); MARK_CTX(ctx.Rdx);
			MARK_CTX(ctx.Rsi); MARK_CTX(ctx.Rdi); MARK_CTX(ctx.Rbp);
			MARK_CTX(ctx.R8);  MARK_CTX(ctx.R9);  MARK_CTX(ctx.R10); MARK_CTX(ctx.R11);
			MARK_CTX(ctx.R12); MARK_CTX(ctx.R13); MARK_CTX(ctx.R14); MARK_CTX(ctx.R15);
#else
			sp = (char *) ctx.Esp;
			MARK_CTX(ctx.Eax); MARK_CTX(ctx.Ebx); MARK_CTX(ctx.Ecx); MARK_CTX(ctx.Edx);
			MARK_CTX(ctx.Esi); MARK_CTX(ctx.Edi); MARK_CTX(ctx.Ebp);
#endif
#undef	MARK_CTX
		}
#else
		if (!(sp = r->sp))
			continue;
#endif
		/*  A thread running on some other stack (a coroutine or signal
		    stack) can't be scanned, since its extent isn't known; such a
		    stack must be registered with gRegisterMemory.  */
		if (sp < r->top  &&  (!r->low  ||  sp >= r->low))
			Dynace_cm_gMarkRange(Dynace_c, (char _HUGE_ **) sp, (char _HUGE_ **) r->top);
	}
}

LOCAL	void	start_world(void)
{
#ifdef	_WIN32
	ThreadRec	*r;

	for (r=Threads ; r ; r=r->next)  {
		if (r != MyThread  &&  r->stop_req)
			ResumeThread(r->h);
		r->stop_req = 0;
	}
#else
	int	n;

	for (n=Nstopped ; n-- ; )
		stw_write(GC_resume[1]);
	for (n=Nstopped ; n-- ; )
		stw_read(GC_ack[0]);
	Nstopped = 0;
#endif
	World_stopped = 0;
}

#endif	/*  STOP_THE_WORLD  */

/*  Lets a native thread register before it holds object references that
    exist only in its own variables (any dispatch or gNew registers it too).  */

void	DynaceRegisterThread(void)
{
	REGISTER_THREAD();
#if	defined(NATIVE_THREADS)  &&  !defined(STOP_THE_WORLD)
	_Dynace_thread_known = 1;	/*  there is no registry  */
#endif
}

void	InitKernel(void *sb, int nc)  /*  stack beginning, # of classes  */
{
	Behavior_iv_t	*cv;
	int	s;
	static	int	once = 0;

	if (once++)
		return;
#if	(defined(_M_IX86) || defined(_M_X64))  &&  !defined(BOEHM_GC)
	_is_heap_base(NULL);
#endif

	init_critical_sections();

	StackBeg = stack_beginning(sb);
	(void) os_stack_range(&STACK_LOW());
#ifdef	NATIVE_THREADS
	ThreadStackTop = StackBeg;
#endif
#ifdef	STOP_THE_WORLD
	init_stop_the_world();
#endif

	NUM_CLASSES = nc;

	/*  Build MetaClass by hand  */

	s = EVEN(sizeof(Object_iv_t)) + EVEN(sizeof(Behavior_iv_t));
	MetaClass_c = (object) Tncalloc(char, s);
#if	defined(SEGMENTED_MEMORY)  ||  !defined(HEAP_HAS_HOLES)
	add_ptr((char *) MetaClass_c, s);
#endif
	MetaClass_c->tag = (OBJ_USED | ALLOC_HEAP);
	if (!++ObjectSN)
		++ObjectSN;
	MetaClass_c->sn  = ObjectSN;
	cv = SCIV(MetaClass_c);
	new_class(MetaClass_c, cv, "MetaClass");
	cv->direct_iv_size = 0;
	cv->effective_iv_size = s;
	cv->nipib = 6;
	

#define MCLASS(c)		c = defClass(MetaClass_c, #c, s, 0, 1)
#define PCLASS(c, esz, dsz, n)	c##_c = defClass(meta##c, #c, esz, dsz, n)
#define BCLASS(c, dsz, n)	c##_c = defClass(meta##c, #c, EVEN(sizeof(Object_iv_t))+sizeof(dsz), sizeof(dsz), n)



	MCLASS(metaObject);
	PCLASS(Object, sizeof(Object_iv_t), sizeof(Object_iv_t), 1);
	MCLASS(metaBehavior);
	PCLASS(Behavior, s, sizeof(Behavior_iv_t), 1);
	MCLASS(metaClass);
	PCLASS(Class, s, 0, 1);
	MCLASS(metaMetaClass);

	MCLASS(metaMethod);
	MCLASS(metaGenericFunction);

	BCLASS(Method, Method_iv_t, 30);
	BCLASS(GenericFunction, GenericFunction_iv_t, 15);

	set_class(MetaClass_c, metaMetaClass);

	set_superclass(Object_c, NULL);
	set_superclass(Behavior_c, Object_c);
	set_superclass(Class_c, Behavior_c);
	set_superclass(MetaClass_c, Behavior_c);
	set_superclass(metaObject, Class_c);
	set_superclass(metaBehavior, metaObject);
	set_superclass(metaClass, metaBehavior);
	set_superclass(metaMetaClass, metaBehavior);
	set_superclass(Method_c, Object_c);
	set_superclass(metaMethod, metaObject);
	set_superclass(GenericFunction_c, Object_c);
	set_superclass(metaGenericFunction, metaObject);

#if	!DPP_FASTWIDE  &&  !defined(NO_CACHE)
	ENTERCRITICALSECTION(MC_CS);
	create_cache(Crows, Ccols);    /*  generics, classes  */
	LEAVECRITICALSECTION(MC_CS);
#endif

	Generic(gNew) = GenericFunction_cm_gNewGeneric(GenericFunction_c, "gNew", gNew);
	Generic(gNewClass) = GenericFunction_cm_gNewGeneric(GenericFunction_c, "gNewClass", gNewClass);
	Generic(gNewMethod) = GenericFunction_cm_gNewGeneric(GenericFunction_c, "gNewMethod", gNewMethod);
	Generic(gNewGeneric) = GenericFunction_cm_gNewGeneric(GenericFunction_c, "gNewGeneric", gNewGeneric);

	Method_cm_gNewMethod(Method_c, "gNewMethod", metaMethod, Generic(gNewMethod), (ofun) Method_cm_gNewMethod, (ofun) Method_cm_gNewMethod);

	/*  The next line is very critical because it is the first use of
	    the dynamic dispatching.  If using the jumpto assembler start
	    tracing the assembler stuff from here.  */
	gNewMethod(Method_c, "gNewClass", metaClass, Generic(gNewClass), (ofun) Class_cm_gNewClass, (ofun) Class_cm_gNewClass);

	iMethodFor(Behavior, gNew, Behavior_im_gNew);
	cMethodFor(GenericFunction, gNewGeneric, GenericFunction_cm_gNewGeneric);

	InitGenerics();

	cMethodFor(Class, gNewStdClass, Class_cm_gNewStdClass);
	iMethodFor(Behavior, vNew, Behavior_im_gNew);
	iMethodFor(Behavior, gAlloc, Behavior_im_gNew);
	iMethodFor(Behavior, gStackAlloc, Behavior_im_gStackAlloc);

	Object_initialize();
	iMethodFor(Object, gDispose, Object_im_gDispose);
	iMethodFor(Object, gDeepDispose, Object_im_gDispose);
	iMethodFor(Object, gGCDispose, Object_im_gDispose);
	iMethodFor(Object, gEqual, Object_im_gEqual);
	iMethodFor(Object, gSize, Object_im_gSize);
	iMethodFor(Object, gBasicSize, Object_im_gBasicSize);
	iMethodFor(Object, gCopy, Object_im_gCopy);
	iMethodFor(Object, gDeepCopy, Object_im_gCopy);

	GenericFunction_initialize();

	Method_initialize();

	Behavior_initialize();
	iMethodFor(Behavior, gFindMethod, Behavior_im_gFindMethod);
	iMethodFor(Behavior, gFindMethodObject, Behavior_im_gFindMethodObject);
	iMethodFor(Behavior, gInstanceSize, Behavior_im_gInstanceSize);

	MetaClass_initialize();

	Class_initialize();
	iMethodFor(Class, gFindClass, Class_cm_gFindClass);
	iMethodFor(Class, gGetAll, Class_cm_gGetAll);

	Dynace_initialize();
	cMethodFor(Dynace, gGC, Dynace_cm_gGC);
	cMethodFor(Dynace, gResizeMethodCache, Dynace_cm_gResizeMethodCache);
	cMethodFor(Dynace, gSetMemoryBufferArea, Dynace_cm_gSetMemoryBufferArea);
	cMethodFor(Dynace, gRegisterMemory, Dynace_cm_gRegisterMemory);
/*	cMethodFor(Dynace, gRemoveAllRegisteredMemory, Dynace_cm_gRemoveAllRegisteredMemory);   */
	cMethodFor(Dynace, gRemoveRegisteredMemory, Dynace_cm_gRemoveRegisteredMemory);
	cMethodFor(Dynace, gChangeRegisteredMemory, Dynace_cm_gChangeRegisteredMemory);
	cMethodFor(Dynace, gTrace, Dynace_cm_gTrace);
	cMethodFor(Dynace, gMarkRange, Dynace_cm_gMarkRange);
	cMethodFor(Dynace, gMarkObject, Dynace_cm_gMarkObject);
	cMethodFor(Dynace, gMaxMemUsed, Dynace_cm_gMaxMemUsed);
	cMethodFor(Dynace, gCurMemUsed, Dynace_cm_gCurMemUsed);
	cMethodFor(Dynace, gNumbGC, Dynace_cm_gNumbGC);
	cMethodFor(Dynace, gCheckFreeList, Dynace_cm_gCheckFreeList);
	cMethodFor(Dynace, gMaxAfterGC, Dynace_cm_gMaxAfterGC);
	cMethodFor(Dynace, gDumpObjects, Dynace_cm_gDumpObjects);
	cMethodFor(Dynace, gDumpObjectsString, Dynace_cm_gDumpObjectsString);
	cMethodFor(Dynace, gDumpObjectsDiff, Dynace_cm_gDumpObjectsDiff);
#ifndef	BOEHM_GC
	cMethodFor(Dynace, gMarkMemoryBeginning, Dynace_cm_gMarkMemoryBeginning);
	cMethodFor(Dynace, gDumpMemoryDiff, Dynace_cm_gDumpMemoryDiff);
#endif

	cMethodFor(GenericFunction, gGetAll, GenericFunction_cm_gGetAll);
	cMethodFor(GenericFunction, gFindGeneric, GenericFunction_cm_gFindGeneric);

	gTrace(Generic(gTracePrint), DYNACE_TRACE_OFF);
	gTrace(Generic(gTrace), DYNACE_TRACE_OFF);
	WeakPointer;  /* this class must be initialized before the GC is ever called  */
}


#if	!defined(SEGMENTED_MEMORY)  &&  defined(HEAP_HAS_HOLES)

/*  Need a way to get to the real calloc  */

#ifdef calloc
#undef calloc
#endif

LOCAL	void	*real_calloc(size_t n, size_t s)
{
	return calloc(n, s);
}

#ifdef free
#undef free
#endif

LOCAL	void	real_free(void *p)
{
	free(p);
}

#endif



