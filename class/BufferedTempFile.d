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





/*  A Stream, like File:  gPuts, gPutc and vPrintf work on it, and it can't
    be copied (a copy would share the buffer and the temporary file).  */

defclass BufferedTempFile : Stream
{
	char	*iBuffer;
	/* the actual iBuffer is 1 byte longer than the stated iBuffer. */
	/* this last byte contains a 0x00 character. */
	int	iBufSize;  
	int	iCurrentOffset;
	object	iTmpFile;
	int	iSize;
};

#include <string.h>

#ifndef	max
#define	 max(a,b)    ((a) > (b)	? (a) :	(b))
#endif
#ifndef	min
#define	 min(a,b)    ((a) < (b)	? (a) :	(b))
#endif

private imeth BufferedTempFile_initVars()
{
	iBufSize = 1024;
	iBuffer = (char*)calloc(1, iBufSize + 1);
	return self;
}

cmeth	gOpenTempFile()
{
	return BufferedTempFile_initVars(gNew(super));
}

imeth	gGCDispose()
{
	free(iBuffer);
	return gDispose(super);
}

imeth	gDispose, gDeepDispose()
{
	if (iTmpFile)
		gDispose(iTmpFile);
	return gGCDispose(self);
}

imeth	int	gRead(char *buf, unsigned n)
{
	int bytesRead = iSize - iCurrentOffset;	//  valid data remaining

	if (bytesRead < 0)
		bytesRead = 0;
	if (n < (unsigned) bytesRead)
		bytesRead = n;

	if (iTmpFile)
		return gRead(iTmpFile, buf, n);
	else
	{
		memcpy(buf, iBuffer + iCurrentOffset, bytesRead);
		iCurrentOffset += bytesRead;
		return bytesRead;
	}
}

private imeth void createTempFile()
{
	object	tf = gOpenTempFile(File);

	if (!tf)
		gError(Object, "BufferedTempFile: unable to create temporary file");
	if (iSize > 0  &&  gWrite(tf, iBuffer, iSize) != iSize) {
		gDispose(tf);
		gError(Object, "BufferedTempFile: unable to write temporary file");
	}
	gFlush(tf);
	gSeek(tf, iCurrentOffset);
	iTmpFile = tf;
}

imeth	int	gWrite(char *buf, unsigned n)
{
	if (iTmpFile)
		return gWrite(iTmpFile, buf, n);
	else
	{
		if (n + iCurrentOffset > iBufSize)
		{
			createTempFile(self);
			return gWrite(self, buf, n);
		}	
		else
		{
			memcpy(iBuffer + iCurrentOffset, buf, n);
			iCurrentOffset += n;
			iSize = max(iCurrentOffset, iSize);
			return n;
		}
	}
}

imeth	char	*gGets(char *buf, int sz)
{
	char *tmpBuffer;

	if (iTmpFile)
		return gGets(iTmpFile, buf, sz);
	else
	{
		long	n = iSize - iCurrentOffset;

		if (iCurrentOffset >= iSize  ||  sz < 1)
			return NULL;
		/*  as fgets (file mode): up to sz-1 bytes, through the newline if
		    it fits, otherwise the newline is left for the next call  */
		tmpBuffer = memchr(iBuffer + iCurrentOffset, '\n', n);
		if (tmpBuffer)
			n = tmpBuffer - (iBuffer + iCurrentOffset) + 1;
		if (n > sz - 1)
			n = sz - 1;
		buf[gRead(self, buf, (unsigned) n)] = 0x00;

		return buf;
	}
}

imeth	long	gAdvance(long n)
{
	if (iTmpFile)
		return gAdvance(iTmpFile, n);
	else
		/*  as File: 0 (without moving) for a target outside the data  */
		if (n > iSize - iCurrentOffset  ||  n < -(long) iCurrentOffset)
			return 0;
		else
		{
			iCurrentOffset += n;
			return n;
		}
}

imeth	long	gRetreat(long n)
{
	int bytesRetreated = min(iCurrentOffset, n);

	if (iTmpFile)
		return gRetreat(iTmpFile, n);
	else
		if (n > iCurrentOffset  ||  n < -(long) (iSize - iCurrentOffset))
			return 0;
		else
		{
			iCurrentOffset -= n;
			return n;
		}
}

imeth	long	gSeek(long n)
{
	if (iTmpFile)
		return gSeek(iTmpFile, n);
	else
	{
		if (n < 0)	/*  as File: 0 without moving  */
			return 0L;
		if (n > iBufSize) {
			/*  past what memory holds:  go on in the file, as a
			    write past it does  */
			createTempFile(self);
			return gSeek(iTmpFile, n);
		}
		iCurrentOffset = (int) n;
		return n;
	}
}

imeth	long	gPosition()
{
	return iTmpFile ?  gPosition(iTmpFile) :  iCurrentOffset;
}

imeth	long	gLength()
{
	return iTmpFile ? gLength(iTmpFile) : iSize;
}

imeth	char	*gName()
{
	if (iTmpFile)
		return gName(iTmpFile);
	else
	{
		/*	Since they have asked for a name, we must assume they are expecting
			it to be an actual file. So, we will create one and give it to them. */

		createTempFile(self);
		return gName(self);
	}
}

imeth	int	gEndOfStream()
{
	return iTmpFile ? gEndOfStream(iTmpFile) :  iCurrentOffset >= iSize;
}

imeth	void	*gPointerValue()
{
	if (iTmpFile)
		return gPointerValue(iTmpFile);
	else
	{
		/*	Since they have asked for the file pointer, we must assume they are expecting
			it to be an actual file. So, we will create one and give it to them. */

		createTempFile(self);
		return gPointerValue(self);
	}
}

imeth	int	gFlush()
{
	return iTmpFile ? gFlush(iTmpFile) : 0;	/*  0 is success, as fflush  */
}
