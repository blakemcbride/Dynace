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





defclass  Semaphore  {
	object	iObj;			/*  main object pointer	*/
	char	*iName;			/*  semaphore name	*/
	int	iCount;
	int	iMaximum;
	object	iWaiting_threads;	/*  LinkObject of waiting threads */
	struct _Semaphore_iv_t *iNext;	/*  linked list of semaphores	*/
 class:
	struct _Semaphore_iv_t *cMsl;	/*  master semaphore list	*/
 init:	init_class;
};


#include <string.h>


cmeth	gNewSemaphore, <vNew> : Semaphore_New (object self, char *name, int cnt, int mx)
{
	object	obj;
	ivType	*iv;
	
	if (mx < 1)
		return gError(self, "Semaphore maximum must be at least 1\n");
	obj = gNew(super);
	iv = ivPtr(obj);
	iObj = obj;
	if (name)  {
		iName = Tnalloc(char, strlen(name)+1);
		strcpy(iName, name);
	}
	iCount = cnt < 0 ? 0 : cnt > mx ? mx : cnt;
	iMaximum = mx;
	iNext = cMsl;
	cMsl = iv;
	return obj;
}

cmeth	gNew()
{
	return Semaphore_New(self, NULL, 1, 1);
}
		
imeth	int	gWaitFor(object self)
{
	object	ct;

	INHIBIT_THREADER;
	if (!(ct = gFindStr(Thread, NULL)))  {
		ENABLE_THREADER;
		return 0;
	}
	if (iCount > 0)  {
		iCount--;
		ENABLE_THREADER;
		return 0;
	}
	gWaitSemaphore(ct, self);
	
	if (!iWaiting_threads)
		iWaiting_threads = gNew(LinkObject);
	gAddLast(iWaiting_threads, ct);
	ENABLE_THREADER;

	__dynace_yield();
	return 0;
}

imeth	gRelease : Release (object self, int cnt)
{
	object	thread;

	INHIBIT_THREADER;
	/*  0 <= iCount <= iMaximum, so neither test can overflow  */
	if (cnt > iMaximum - iCount)
		iCount = iMaximum;
	else if (cnt < -iCount)
		iCount = 0;
	else
		iCount += cnt;
	while (iCount > 0  &&  iWaiting_threads  &&  (thread = gFirst(iWaiting_threads)))  {
		gDisposeFirst(iWaiting_threads);
		gReleaseSemaphore(thread);
		iCount--;
	}
	ENABLE_THREADER;
	return self;
}

imeth	object	gDispose, gDeepDispose (object self)
{
	ivType	*t, *p;
	object	thread;
	
	INHIBIT_THREADER;
	while (iWaiting_threads  &&  (thread = gFirst(iWaiting_threads)))  {
		gDisposeFirst(iWaiting_threads);
		gReleaseSemaphore(thread);
	}
	if (iWaiting_threads)
		gDispose(iWaiting_threads);
	if (iName)
		free(iName);
	for (p=NULL, t=cMsl ; t ; p=t, t=t->iNext)
		if (t == iv)  {
			if (p)
				p->iNext = t->iNext;
			else
				cMsl = t->iNext;
			break;
		}
	gDispose(super);
	ENABLE_THREADER;
	return NULL;
}

/*  A semaphore with waiting threads can't be garbage, since each waiter
    (reachable through the Thread class) refers to it in iSema.  Its waiting
    list may already have been disposed by this same collection, so it must
    not be used here.  */

imeth	object	gGCDispose(object self)
{
	ivType	*t, *p;
	
	INHIBIT_THREADER;
	if (iName)
		free(iName);
	for (p=NULL, t=cMsl ; t ; p=t, t=t->iNext)
		if (t == iv)  {
			if (p)
				p->iNext = t->iNext;
			else
				cMsl = t->iNext;
			break;
		}
	gDispose(super);
	ENABLE_THREADER;
	return NULL;
}

cmeth	gFindStr, <vFind> (object self, char *name)
{
	ivType	*iv;
	
	USE(self);
	if (!name)
		return NULL;
	for (iv=cMsl ; iv ; iv=iNext)
		if (iName  &&  !strcmp(iName, name))
			return iObj;
	return NULL;
}

imeth	int	gCount(object self)
{
	return iCount;
}

imeth	char	*gName(object self)
{
	return iName;
}

/*  the following method is used by the threader  */

imeth	gRemoveWaits(object self, object thrd)
{
	object	linkSequence, linkValue, thread;

	if (!iWaiting_threads)
		return self;
	INHIBIT_THREADER;
	linkSequence = gSequenceLinks(iWaiting_threads);
	while (linkValue = gNext(linkSequence))  {
		thread = gValue(linkValue);
		if (thread == thrd)  {
			gDispose(linkValue);
			break;
		}
	}
	if (linkValue)
		gDispose(linkSequence);
	ENABLE_THREADER;
	return self;
}

imeth	gCopy, gDeepCopy (object self)
{
	return gShouldNotImplement(self, "Copy/DeepCopy");
}

/*  A named semaphore need not be kept by its creator:  it can be found again
    with gFindStr.  The list of them holds instance variable pointers, which
    the collector doesn't follow, so the named ones are marked here.  */

static	objrtn	MarkNamed(object self)
{
	ivType	*t;
	static	gMarkObject_t	markObject = NULL;

	if (!markObject)
		markObject = cmcPointer(Dynace, gMarkObject);
	for (t=cMsl ; t ; t=t->iNext)
		if (t->iName)
			(*markObject)(Dynace, t->iObj);
	return self;
}

static	void	init_class(void)
{
	gMarkingMethod(CLASS, (ofun) MarkNamed);
}
