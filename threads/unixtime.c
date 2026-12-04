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





#include <stdio.h>
#include <sys/time.h>
#include <signal.h>
#include <time.h>
#include <string.h>

/*  An interval timer (setitimer) survives execve, while the SIGPROF handler
    doesn't, so a program run with exec would be killed by the first tick.
    Where they are available without an extra library, a POSIX CPU-time
    timer is used instead; it is deleted on exec.  (Before glibc 2.34
    timer_create is in librt.)  */
#if	defined(DJGPP)  ||  defined(__APPLE__)  ||  defined(__OpenBSD__)
#elif	defined(__linux__)  &&  defined(__GLIBC__)
#if	__GLIBC__ > 2  ||  __GLIBC__ == 2  &&  __GLIBC_MINOR__ >= 34
#define	POSIX_CPU_TIMER
#endif
#elif	defined(__linux__)  ||  defined(__FreeBSD__)  ||  defined(__NetBSD__)  ||  defined(__sun)
#define	POSIX_CPU_TIMER
#endif


#ifdef	POSIX_CPU_TIMER
#include <pthread.h>	/*  pthread_atfork  */
#endif

#ifdef TEST
volatile int   _tick_count = 10000;
#else
extern volatile int   _tick_count;
#endif

static  void  catch_timer(int sig)
{
	(void) sig;  /*  avoid compiler warning  */
	if (_tick_count)
		_tick_count--;
#ifdef	DJGPP
	signal(SIGALRM, catch_timer);
#else
	signal(SIGPROF, catch_timer);
#endif
}


#ifdef	POSIX_CPU_TIMER

/*  Start a POSIX CPU-time timer; returns 0 if that worked.  */

static	int	arm_posix_timer(void)
{
	timer_t	tid;
	struct	sigevent	sev;
	struct	itimerspec	ts;

	memset(&sev, 0, sizeof sev);
	sev.sigev_notify = SIGEV_SIGNAL;
	sev.sigev_signo = SIGPROF;
	if (timer_create(CLOCK_PROCESS_CPUTIME_ID, &sev, &tid))
		return -1;
	ts.it_interval.tv_sec = 0;
	ts.it_interval.tv_nsec = 10000000L; /*  ~ 100/sec  */
	ts.it_value = ts.it_interval;
	if (!timer_settime(tid, 0, &ts, NULL))
		return 0;
	timer_delete(tid);
	return -1;
}

/*  A timer is not inherited by a child process, so without this the green
    threads of a forked child would never be time-sliced.  Only the POSIX
    timer is started again:  an interval timer would outlive an exec in the
    child and kill the new program (see above).  */

static	int	Posix_timer;	/*  the parent uses one  */

static	void	timer_atfork_child(void)
{
	if (Posix_timer)
		arm_posix_timer();
}

#endif

void _start_timer(void)
{
	struct itimerval tval;
#ifdef	DJGPP
	signal(SIGALRM, catch_timer);
#else
	signal(SIGPROF, catch_timer);
#endif
#ifdef	POSIX_CPU_TIMER
	if (!arm_posix_timer())  {
		static	int	once;

		Posix_timer = 1;
		if (!once)  {
			once = 1;
			pthread_atfork(NULL, NULL, timer_atfork_child);
		}
		return;
	}
#endif
	tval.it_interval.tv_sec = 0L;
	tval.it_interval.tv_usec = 10000L; /*  ~ 100/sec (single clock tick)  */
	tval.it_value = tval.it_interval;
#ifdef	DJGPP
	setitimer(ITIMER_REAL, &tval, NULL);
#else
	setitimer(ITIMER_PROF, &tval, NULL);
#endif
}


#ifdef TEST

int main()
{
	int n;
	long i;

	_start_timer();
	for (n=0 ; n++ != 10 ; )  {
		fprintf(stderr, "Timer = %d\n", _tick_count);
		for (i=0L ; i++ != 100000000 ; );
	}
	return 0;
}

#endif




