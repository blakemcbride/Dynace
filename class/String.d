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





#if 0			/*  1 = auto reduction of string size if fum set */
#define	ADJUST
#endif

/* The following defines are also defined in textctl.d.
   If they are changed here, they will need to be changed
   there as well. */
#define MASK_MAX	128
#define	MASK_BASE	(unsigned char) 128
#define MASK_LEFT	'>'
#define MASK_RIGHT	'<'
#define MASK_FILLER	' '	/*  Specific to the string class, acts as the default	*/
#define MASK_LITERAL	'\\'	/*  Used only in the string class			*/

defclass  String : Stream {
	char	*iStr;
	int	iSize;		/*  size of str buffer area	*/
	int	iLen;		/*  length of string		*/
	int	iBlksz;		/*  allocation block size	*/
	int	iCalcLen;
//#ifdef	ADJUST
	int	iFum;		/*  free unused memory flag	*/
//#endif

	int	iFiller;

class:
	unsigned char	cMaskVal[MASK_MAX];
	int		(*cMaskFun[MASK_MAX])(char);
	char		cMaskBuf[MASK_MAX];

init:	class_init;
};


#include "memalloc.h"
#include <ctype.h>
#include <string.h>
#include <limits.h>
#include <stdlib.h>
#include <math.h>



/*  calculates correct size based on blksz  */

#define SETSIZE(x)	iSize = ((x) ? (((x)-1)/iBlksz + 1) * iBlksz : 0)

/*  The size to grow to when need bytes don't fit: at least half again the
    current size, so a string built by many small appends is copied a
    logarithmic number of times rather than once every ABS bytes.  */
#define	GROWTH(need)	(iSize > INT_MAX / 3 * 2  ||  (need) > iSize + iSize / 2 ? (need) : iSize + iSize / 2)

/*  A source pointer may point into this string's own buffer (gAppend(s, s),
    or a char * taken from it), which MA_realloc may move.  Remember its
    offset before reallocating and rebase it afterwards.  */
#define	SRC_OFFSET(p)	((p) >= iStr  &&  (p) < iStr + iSize ? (long)((p) - iStr) : -1L)
#define	SRC_REBASE(p, off)	if ((off) >= 0) (p) = iStr + (off)

#define ABS	40	/*  Default append block size	*/

#define	UPDATE_LEN	if (iCalcLen)	iLen = strlen(iStr)


#ifndef	max
#define	 max(a,b)    ((a) > (b)	? (a) :	(b))
#endif


#ifdef	ADJUST
#define FREE_UNUSED						\
	if (iFum  &&  iLen+1 <= iSize-iBlksz)  {		\
		SETSIZE(iLen+1);				\
		iStr = (char *) MA_realloc(iStr, iSize);	\
	}
#else
#define FREE_UNUSED
#endif

static	char	getNextCharacter(ivType *iv, char **p, char *text, int right, int (*fun)(char));
static	int	get_string(object, char **, char *, int);

static	int	f_isdigit(char c)
{
	return isdigit((unsigned char) c);
}

static	int	f_isalpha(char c)
{
	return isalpha((unsigned char) c);
}

static	int	f_isalnum(char c)
{
	return isalnum((unsigned char) c);
}

static	void	class_init(void)
{
	int	i = 0;

	cMaskVal['#'] = MASK_BASE + i++;
	cMaskFun[cMaskVal['#'] - MASK_BASE] = f_isdigit;
	
	cMaskVal['@'] = MASK_BASE + i++;
	cMaskFun[cMaskVal['@'] - MASK_BASE] = f_isalpha;
	
	cMaskVal['&'] = MASK_BASE + i++;
	cMaskFun[cMaskVal['&'] - MASK_BASE] = f_isalnum;
}

cmeth	gNewWithStr, <vNew> : String_New (char *so)
{
	object	obj = gNew(super);
	ivType	*iv = ivPtr(obj);
	char	*str;
	int	len;

	len = get_string((object) so, &str, "New", 2);
	iBlksz = 1;
	SETSIZE(len + 1);
	iStr = (char *) MA_malloc(iSize, &iStr);
	if (len)
		memcpy(iStr, str, len);
	iStr[len] = '\0';
	iLen = len;
	iFiller = MASK_FILLER;
	return(obj);
}

cmeth	gNewWithInt(int len)
{
	object	obj = gNew(super);
	ivType	*iv = ivPtr(obj);

	iBlksz = 1;
	SETSIZE(len + 1);
	iStr = (char *) MA_malloc(iSize, &iStr);
	*iStr = '\0';
	iCalcLen = 1;
	iLen = 0;
	iFiller = MASK_FILLER;
	return(obj);
}

cmeth	gNewWithObj(so)
{
	return String_New(self, (char *) so);
}

cmeth	gNew()
{
	return String_New(self, "");
}

imeth	char	*gStringValue()
{
	return iStr;
}

imeth	int	gSize()
{
	UPDATE_LEN;
	return iLen;
}

imeth	gChangeValue : ChangeValue (obj)
{
	char	*str;
	int	len;

	long	off;

	len = get_string(obj, &str, "ChangeValue", 2);
	off = SRC_OFFSET(str);
	iLen = len;
	if (len >= iSize)  {
		SETSIZE(iLen + 1);
		iStr = (char *) MA_realloc(iStr, iSize);
		SRC_REBASE(str, off);
	}
	if (len)
		memmove(iStr, str, len);
	iStr[len] = '\0';
	FREE_UNUSED;
	return self;
}

imeth	gChangeStrValue(char *str)
{
	return ChangeValue(self, (object) str);
}

imeth	object	gDispose, gDeepDispose, gGCDispose ()
{
	if (iStr)
		MA_free(iStr);
	return gDispose(super);
}

imeth	int	gHash()
{
	register char	 c = 'a';
	char	*s = iStr;
	double	t;
	register unsigned short	 k=0;  /* must be short	 */

	while (*s)
		k += *s++ ^ c++;
	t = .6125423371	* k;
	return (int) (BIG_INT * (t - floor(t)));
}

imeth	int	gCompare(obj)
{
	char	*s, *t;
	int	tlen, slen;

	if (IsObj(obj))  {
		ivType	*iv2;

		if (!gIsKindOf(obj, CLASS))
			return gCompare(super, obj);
		iv2 = ivPtr(obj);
		t = iv2->iStr;
		if (iv2->iCalcLen)
			iv2->iLen = strlen(t);
		tlen = iv2->iLen;
	} else {
		t = (char *) obj;
		tlen = t ? strlen(t) : 0;
	}
	UPDATE_LEN;
	slen = iLen;
	s = iStr;
	while (slen  &&  tlen  &&  *s == *t)  {
		s++;
		t++;
		slen--;
		tlen--;
	}
	if (!slen  &&  !tlen)
		return 0;
	if (!slen)
		return -1;
	if (!tlen)
		return 1;
	return *(unsigned char *)s - *(unsigned char *)t;
}

imeth	int	gCompareI(obj)
{
	char	*s, *t;
	int	tlen, slen;

	if (IsObj(obj))  {
		ivType	*iv2;

		if (!gIsKindOf(obj, CLASS))
			gError(self, "CompareI::String:  Arg 2 incorrect type.\n");
		iv2 = ivPtr(obj);
		t = iv2->iStr;
		if (iv2->iCalcLen)
			iv2->iLen = strlen(t);
		tlen = iv2->iLen;
	} else {
		t = (char *) obj;
		tlen = t ? strlen(t) : 0;
	}
	UPDATE_LEN;
	slen = iLen;
	s = iStr;
	while (slen  &&  tlen  &&  tolower((unsigned char) *s) == tolower((unsigned char) *t))  {
		s++;
		t++;
		slen--;
		tlen--;
	}
	if (!slen  &&  !tlen)
		return 0;
	if (!slen)
		return -1;
	if (!tlen)
		return 1;
	return tolower(*(unsigned char *)s) - tolower(*(unsigned char *)t);
}

imeth	int	gCompareN(obj, int n)
{
	char	*s, *t;
	int	tlen, slen;

	if (IsObj(obj))  {
		ivType	*iv2;

		if (!gIsKindOf(obj, CLASS))
			gError(self, "CompareN::String:  Arg 2 incorrect type.\n");
		iv2 = ivPtr(obj);
		t = iv2->iStr;
		if (iv2->iCalcLen)
			iv2->iLen = strlen(t);
		tlen = iv2->iLen;
	} else {
		t = (char *) obj;
		tlen = t ? strlen(t) : 0;
	}
	UPDATE_LEN;
	slen = iLen;
	s = iStr;
	while (n  &&  slen  &&  tlen  &&  *s == *t)  {
		s++;
		t++;
		n--;
		slen--;
		tlen--;
	}
	if (!n  ||  !slen  &&  !tlen)
		return 0;
	if (!slen)
		return -1;
	if (!tlen)
		return 1;
	return *(unsigned char *)s - *(unsigned char *)t;
}

imeth	int	gCompareNI(obj, int n)
{
	char	*s, *t;
	int	tlen, slen;

	if (IsObj(obj))  {
		ivType	*iv2;

		if (!gIsKindOf(obj, CLASS))
			gError(self, "CompareNI::String:  Arg 2 incorrect type.\n");
		iv2 = ivPtr(obj);
		t = iv2->iStr;
		if (iv2->iCalcLen)
			iv2->iLen = strlen(t);
		tlen = iv2->iLen;
	} else {
		t = (char *) obj;
		tlen = t ? strlen(t) : 0;
	}
	UPDATE_LEN;
	slen = iLen;
	s = iStr;
	while (n  &&  slen  &&  tlen  &&  tolower((unsigned char) *s) == tolower((unsigned char) *t))  {
		s++;
		t++;
		n--;
		slen--;
		tlen--;
	}
	if (!n  ||  !slen  &&  !tlen)
		return 0;
	if (!slen)
		return -1;
	if (!tlen)
		return 1;
	return tolower(*(unsigned char *)s) - tolower(*(unsigned char *)t);
}

imeth	gStringRepValue()
{
	return vSprintf(String, "\"%s\"", iStr ? iStr : "(null)");
}

imeth	int	gPrintLength(int t)	  /* return the	print length of	s  */
{
	register int n=0;
	int	l=0;
	char	*s;

	UPDATE_LEN;
	if (!iLen)
		return(0);
	for (s=iStr ; *s  &&  *s != '\n' ; ++s)
		switch (*s)  {
		case '\t':
			n += t - n % t;
			break;
		case '\b':
			if (n)
				--n;
			break;
		case '\r':
			l = max(n, l);
			n = 0;
			break;
		default:
			if (isprint((unsigned char) *s))
				++n;
			break;
		}
	return max(l, n);
}

#define more	n
#define next	s++, n--

static	int	Val(char c, int b)
{
	int	n;

	if (isdigit((unsigned char) c))		n = c -	'0';
	else  if (isalpha((unsigned char) c))	n = toupper((unsigned char) c) - ('A' -	10);
	else			return(-1);
	if (n >= b)		return(-1);	/* not in correct base */
	return(n);
}

imeth	gProcess()		/* string process  */
{
	char   *s, *d;
	int     a, i, n;

	UPDATE_LEN;
	s = d = iStr;
	for (n=iLen ; more ; )
		if (*s != '\\')  {
			*d++ = *s;
			next;
		}  else  {
			next;
			if (!more)
				break;
			switch (*s) {
			case 'N':
			case 'n':
				*d++ = '\n';
				next;
				break;
			case 'T':
			case 't':
				*d++ = '\t';
				next;
				break;
			case 'B':
			case 'b':
				*d++ = '\b';
				next;
				break;
			case 'R':
			case 'r':
				*d++ = '\r';
				next;
				break;
			case 'F':
			case 'f':
				*d++ = '\f';
				next;
				break;
			case 'E':
			case 'e':
				*d++ = 27;	/*  escape  */
				next;
				break;
			case 'A':
			case 'a':
				*d++ = 7;	/* BELL  */
				next;
				break;
			case 'V':
			case 'v':
				*d++ = '\v';	/*  vert tab ^K  */
				next;
				break;
			case '^':
				next;
				if (!more)
					goto end;
				*d++ = tolower((unsigned char) *s) - ('a' - 1);
				next;
				break;
			case 'X':
			case 'x':
				*d = '\0';
				for (i = 0, next ; more && (a = Val(*s, 16)) != -1 && i != 2; next, ++i)
					*d = 16 * *d + a;
				++d;
				break;
			case 'D':
			case 'd':
				*d = '\0';
				for (i = 0, next ; more && (a = Val(*s, 10)) != -1 && i != 3; next, ++i)
					*d = 10 * *d + a;
				++d;
				break;
			case '\0':
				break;
			default:
				if (isdigit((unsigned char) *s)) {
					*d = '\0';
					for (i = 0; more && (a = Val(*s, 8)) != -1 && i != 3; next, ++i)
						*d = 8 * *d + a;
					++d;
					break;
				}
				*d++ = *s;
				next;
				break;
			}
		}
 end:
	*d = '\0';
	iLen = d - iStr;
	FREE_UNUSED;
	return self;
}

imeth	gAppend(obj)
{
	char	*str;
	int	len, need;
	long	off;

	if (!obj)
		return self;
	UPDATE_LEN;
	len = get_string(obj, &str, "Append", 2);
	off = SRC_OFFSET(str);
	need = iLen + 1 + len;
	if (need > iSize)  {
		if (iBlksz == 1)
			iBlksz = ABS;
		if (len > iBlksz)
			iBlksz = (len / ABS + 1) * ABS;
		SETSIZE(GROWTH(need));
		iStr = (char *) MA_realloc(iStr, iSize);
		SRC_REBASE(str, off);
	}
	memmove(iStr + iLen, str, len);
	iLen += len;
	iStr[iLen] = '\0';
	return self;
}

imeth	int	gWrite(char *buf, unsigned len)
{
	int	need;
	long	off;

	UPDATE_LEN;
	off = SRC_OFFSET(buf);
	need = iLen + 1 + len;
	if (need > iSize)  {
		if (iBlksz == 1)
			iBlksz = ABS;
		if (len > iBlksz)
			iBlksz = (len / ABS + 1) * ABS;
		SETSIZE(GROWTH(need));
		iStr = (char *) MA_realloc(iStr, iSize);
		SRC_REBASE(buf, off);
	}
	memmove(iStr + iLen, buf, len);
	iLen += len;
	iStr[iLen] = '\0';
	return len;
}

imeth	int	gRead(char *buf, unsigned n)
{
	int	len;

	UPDATE_LEN;
	len = n > (unsigned) iLen ? iLen : (int) n;
	memcpy(buf, iStr, len);
	memmove(iStr, iStr+len, iLen-len+1);
	iLen -= len;
	FREE_UNUSED;
	return len;
}

imeth	char	*gGets(char *buf, int n)
{
	int	len;

	UPDATE_LEN;
	if (!iLen)
		return NULL;
	if (n <= 0)
		return NULL;
	if (n-- == 1)  {
		*buf = '\0';
		return buf;
	}
	for (len=0 ; len < iLen  &&  len < n  &&  iStr[len++] != '\n' ; );
	memcpy(buf, iStr, len);
	memmove(iStr, iStr+len, iLen-len+1);
	iLen -= len;
	FREE_UNUSED;
	buf[len] = '\0';
	return buf;
}

imeth	long	gAdvance(long n)
{
	int	len;

	UPDATE_LEN;
	if (n <= 0)	/*  a String can't move back  */
		return 0L;
	len = n > (long) iLen ? iLen : (int) n;
	memmove(iStr, iStr+len, iLen-len+1);
	iLen -= len;
	FREE_UNUSED;
	return (long) len;
}

imeth	long	gPosition()
{
	USE(self);
	return 0L;
}

imeth	long	gLength()
{
	UPDATE_LEN;
	return (long) iLen;
}

imeth	int	gEndOfStream()
{
	UPDATE_LEN;
	return !iLen;
}

/* The following is a cmeth and not a cvmeth because all vSprintf methods take the exact same arguments.
   vmeth and cvmeth are reserved for methods that take DIFFERENT arguments.  */

cmeth	vSprintf(char *fmt, ...)
{
	char	buf[1024], *big;
	int	n;
	va_list	_rest2_;
	object	obj;

	va_copy(_rest2_, _rest_);
	n = vsnprintf(buf, sizeof buf, fmt, _rest2_);
	va_end(_rest2_);
	if (n < (int) sizeof buf)
		return gNewWithStr(self, n < 0 ? "" : buf);
	big = Tnalloc(char, n + 1);
	vsnprintf(big, n + 1, fmt, _rest_);
	obj = gNewWithStr(self, big);
	free(big);
	return obj;
}

imeth	vBuild(char *f, ...)
{
	object	obj;
	char	*str, *pbuf;
	int	len, argn, tlen;
	static	char	fun[] = "Build";
	char	*oldStr, *save = NULL;
	int	oldSize = iSize, oldLen, alias = 0;
	va_list _rest2_;
	va_copy(_rest2_, _rest_);

	/*  An argument may be this string itself or point into its buffer.  The
	    buffer is overwritten (and maybe moved) while building, so such
	    arguments are read from a copy of the original contents.  */
#define	IN_OLD(p)	((p) >= oldStr  &&  (p) < oldStr + oldSize)
	
	/*  Calculate total length  */

	UPDATE_LEN;
	oldStr = iStr;
	oldLen = iLen;
	if (f)  {
		tlen = get_string((object) f, &str, fun, 2);
		alias = (object) f == self  ||  IN_OLD(str);
	}  else
		tlen = iLen;
	for (argn=3 ; obj = va_arg(_rest_, object) ; )  {
		tlen += get_string(obj, &str, fun, argn++);
		if (obj == self  ||  IN_OLD(str))
			alias = 1;
	}
	if (alias)  {
		save = (char *) malloc(oldSize + 1);
		if (!save)
			gError(Dynace, "Build::String:  Out of memory.\n");
		memcpy(save, oldStr, oldSize);
		save[oldSize] = '\0';
	}

	/*  Make sure buffer is big enough  */

	if (tlen >= iSize)  {
		if (iBlksz == 1  &&  !f)
			iBlksz = ABS;
		if (tlen > iBlksz)
			iBlksz = (tlen / ABS + 1) * ABS;
		SETSIZE(GROWTH(tlen + 1));
		iStr = (char *) MA_realloc(iStr, iSize);
	}

	
	/*  Build string  */

	/*  An argument pointing into the original buffer is read (and measured)
	    in the copy: the buffer itself may already be overwritten.  */
#define	GET_ARG(o, n)	if (save  &&  (o) == self)  {		\
				str = save;			\
				len = oldLen;			\
			}  else if (save  &&  IN_OLD((char *) (o)))  {	\
				str = save + ((char *) (o) - oldStr);	\
				len = (int) strlen(str);	\
			}  else  {				\
				len = get_string((o), &str, fun, (n));	\
				if (save  &&  IN_OLD(str))	\
					str = save + (str - oldStr);	\
			}
	pbuf = iStr;
	if (f)  {
		GET_ARG((object) f, 2);
		if (len)
			memcpy(pbuf, str, len);
		pbuf += len;
	}  else 
		pbuf += oldLen;
	for (argn=3 ; obj = va_arg(_rest2_, object) ; argn++)  {
		GET_ARG(obj, argn);
		if (len)  {
			memcpy(pbuf, str, len);
			pbuf += len;
		}
	}
	va_end(_rest2_);
	*pbuf = '\0';
	iLen = tlen;
	if (save)
		free(save);
#undef	GET_ARG
#undef	IN_OLD
	return self;
}

cmeth	vBuild(char *f, ...)
{
	object	obj;
	char	*str, *pbuf;
	int	len, argn, tlen;
	static	char	fun[] = "Build";
	object	newObj = gNew(super);
	ivType	*iv = ivPtr(newObj);
	va_list _rest2_;
	va_copy(_rest2_, _rest_);
	
	/*  Calculate total length  */

	if (f) {
		tlen = get_string((object) f, &str, fun, 2);
		for (argn=3 ; obj = va_arg(_rest_, object) ; )
			tlen += get_string(obj, &str, fun, argn++);
	} else
		tlen = 0;

	/*  Create buffer  */

	iBlksz = 1;
	SETSIZE(tlen + 1);
	iStr = (char *) MA_malloc(iSize, &iStr);
	iFiller = MASK_FILLER;
	
	/*  Build string  */

	pbuf = iStr;
	if (f) {
		len = get_string((object) f, &str, fun, 2);
		if (len)  {
			memcpy(pbuf, str, len);
			pbuf += len;
		}
		for (argn=3 ; obj = va_arg(_rest2_, object) ; )  {
			len = get_string(obj, &str, fun, argn++);
			if (len)  {
				memcpy(pbuf, str, len);
				pbuf += len;
			}
		}
	}
	va_end(_rest2_);
	*pbuf = '\0';
	iLen = tlen;
	return newObj;
}

static	int	get_string(object obj, char **str, char *fun, int argn)
{
	ivType	*iv2;
	char	buf[80];

	if (!obj)  {
		*str = "";
		return 0;
	} else if (!IsObj(obj))  {
		*str = (char *) obj;
		return strlen((char *) obj);
	} 
	if (!gIsKindOf(obj, CLASS))  {
		sprintf(buf, "%s::String:  Arg %d incorrect type.\n", fun, argn);
		gError(Dynace, buf);
	}
	iv2 = ivPtr(obj);
	*str = iv2->iStr;
	return iv2->iCalcLen ? (iv2->iLen=strlen(iv2->iStr)) : iv2->iLen;
}

imeth	char	gCharValueAt(int i)
{
	UPDATE_LEN;
	if (i < 0  ||  i > iLen)
		gError(self, "CharValue::String:  Index out of range.\n");
	return iStr[i];
}

imeth	gChangeCharAt(int i, int c)
{
	UPDATE_LEN;
	if (i < 0  ||  i > iLen)
		gError(self, "ChangeCharAt::String:  Index out of range.\n");
	if (i == iLen)  {
		char	buf[2];
		buf[0] = c;
		buf[1] = '\0';
		return gAppend(self, (object) buf);
	}
	iStr[i] = c;
	return self;
}

imeth	gToLower()
{
	char	*s;
	int	len;

	UPDATE_LEN;
	s = iStr;
	len = iLen;
	for ( ; len-- ; s++)
		*s = tolower((unsigned char) *s);
	return self;
}

imeth	gToUpper()
{
	char	*s;
	int	len;

	UPDATE_LEN;
	s = iStr;
	len = iLen;
	for ( ; len-- ; s++)
		*s = toupper((unsigned char) *s);
	return self;
}

imeth	gSubString(int beg, int num)
{
	object	obj = gNew(super CLASS);
	ivType	*iv2 = ivPtr(obj);

	UPDATE_LEN;
	if (beg < 0)
		beg = iLen + beg;
	if (num < 0)  {
		beg += num + 1;
		num = -num;
		if (beg < 0  &&  beg + num > 0)  {
			/*  fewer than that before beg:  take what there is,
			    as a count that runs past the end does  */
			num += beg;
			beg = 0;
		}
	}

	if (beg >= iLen  ||  beg < 0)
		num = 0;
	else  {
		int	n = iLen - beg;
		num = num < n ? num : n;
	}
	iv2->iBlksz = 1;
	iv2->iSize = num + 1;	/*  SETSIZE would set self's size  */
	iv2->iFiller = MASK_FILLER;
	iv2->iLen  = num;
	iv2->iStr  = (char *) MA_malloc(iv2->iSize, &iv2->iStr);
	if (num)
		memcpy(iv2->iStr, iStr+beg, num);
	iv2->iStr[num] = '\0';
	return obj;
}

imeth	gTake(int n)		/*  APL like take for string	*/
{
	int     i, len;
	char	*s;

	UPDATE_LEN;
	len = n < 0 ? -n : n;
	if (len == iLen)
		return self;
	if (len >= iSize)  {
		SETSIZE(len + 1);
		iStr = (char *) MA_realloc(iStr, iSize);
	}
	s = iStr;
	if (n >= 0) {
		for (i=iLen ; i < len ; i++)
			s[i] = ' ';
		goto end;
	}
	if (iLen < len) {
		n = len - iLen;
		memmove(s + n, s, iLen);
		for (i = 0; i < n ; i++)
			s[i] = ' ';
		goto end;
	}
	memmove(s, s + (iLen - len), len);
 end:
	s[len] = '\0';
	iLen = len;
	FREE_UNUSED;
	return self;
}

imeth	gDrop(int n)		/* APL like drop for strings  */
{
	int	an;

	if (!n)
		return self;
	UPDATE_LEN;
	an = n < 0 ? -n : n;
	if (an >= iLen)
		iLen = 0;
	else  {
		if (n > 0)
			memmove(iStr, iStr + n, iLen - n);
		iLen -= an;
	}
	iStr[iLen] = '\0';
	FREE_UNUSED;
	return self;
}

#define	 ISspace(c)  ((c) == ' ' || (c)	== '\t'	|| (c) == '\n' || (c) == '\r')

imeth	gStripLeft()
{
	int	i, n;
	char	*s = iStr;

	UPDATE_LEN;
	for (i=0, n=iLen ; n  &&  ISspace(s[i]) ; ++i, --n);
	if (!i)
		return self;
	if (n)
		memmove(s, s + i, n);
	iLen = n;
	s[n] = '\0';
	FREE_UNUSED;
	return self;
}

imeth	gStripRight()
{
	int	n;
	char	*s = iStr;

	UPDATE_LEN;
	for (n = iLen - 1 ; n >= 0 && ISspace(s[n]) ; n--);
	s[iLen = n + 1] = '\0';
	FREE_UNUSED;
	return self;
}

imeth	gStripCenter()
{
	int	i, n;
	char	*s = iStr;
	
	UPDATE_LEN;
	for (i=0, n=iLen ; n  &&  ISspace(s[i]) ; ++i, --n);
	if (n  &&  i)
		memmove(s, s + i, n);
	for (--n ; n >= 0 && ISspace(s[n]) ; n--);
	s[iLen = n + 1] = '\0';
	FREE_UNUSED;
	return self;
}

imeth	gJustifyLeft()
{
	char	*s = iStr;
	int	n, i;

	UPDATE_LEN;
	n = iLen;
	for (i=0 ; i < n  &&  ISspace(s[i]) ; ++i);
	if (!i)
		return self;
	memmove(s, s + i, n-i);
	for (i=n-i ; i < n ; )
		s[i++] = ' ';
	return self;
}

imeth	gJustifyRight()
{
	char	*s = iStr;
	int	n, i, p;

	UPDATE_LEN;
	n = iLen;
	for (i=n-1 ; i >= 0  &&  ISspace(s[i]) ; --i);
	p = n - (i + 1);
	if (!p)
		return self;
	memmove(s + p, s, n-p);
	for (i=0 ; i < p ; )
		s[i++] = ' ';
	return self;
}

imeth	gJustifyCenter()
{
	char	*s = iStr;
	int	n, left, right, left2, p, i;

	UPDATE_LEN;
	n = iLen;
	for (left=0 ; left < n  &&  ISspace(s[left]) ; ++left);
	for (right=0, i=n-1 ; i >= 0  &&  ISspace(s[i]) ; --i, ++right);
	left2 = (left + right) / 2;
	if (left2 == left)
		return self;
	if (left2 < left)  {	/*  shift left  */
		p = left - left2;
		memmove(s, s + p, n - p);
		for (i=n-p ; i < n ; )
			s[i++] = ' ';
	} else {		/*  shift right  */
		p = left2 - left;
		memmove(s + p, s, n - p);
		for (i=0 ; i < p ; )
			s[i++] = ' ';
	}
	return self;
}

imeth	int	gEqual(obj)
{
	char	*str;
	int	len;

	if (EQ(self, obj))
		return 1;
	if (IsObj(obj))  {
		ivType	*iv2;
		if (NEQ(ClassOf(self), ClassOf(obj)))
			return 0;
		iv2 = ivPtr(obj);
		if (iv2->iCalcLen)
			iv2->iLen = strlen(iv2->iStr);
		len = iv2->iLen;
		str = iv2->iStr;
	}  else  {
		str = (char *) obj;
		len = str ? strlen(str) : 0;
	}
	UPDATE_LEN;
	if (iLen != len)
		return 0;
	if (len)
		return memcmp(iStr, str, len) ? 0 : 1;
	else
		return 1;
}

imeth	gCopy, gDeepCopy ()
{
	return gNewWithObj(ClassOf(self), self);
}

imeth	gPiece(char d, int n)
{
	object	newObj;
	char	*s = iStr, *e;
	int	size;
	ivType	*iv2;

	if (!iStr)
		return NULL;
	while (n && *s)
		if (*s++ == d)	
			n--;
	if (n)
		return NULL;
	for (size=0, e=s ; *e != d  &&  *e ; size++)
		e++;
	newObj = gNewWithInt(String, size+1);
	iv2 = ivPtr(newObj);
	for (e=iv2->iStr ; size-- ; )
		*e++ = *s++;
	*e = '\0';
	iv2->iLen = strlen(iv2->iStr);
	return newObj;
}

imeth	int	gNumbPieces(char d) /* number of strings in s seperated by d  */
{
	int	n;
	char	*s = iStr;

	if (!s  ||  !*s)
		return(0);
	for (n=1 ; *s ;	)
		if (*s++ == d)		
			n++;
	return(n);
}

cmeth	char	*gLoadMask(char *inmask)
{
	char	*p1 = inmask;
	char	*p2 = cMaskBuf;

	if (!inmask || !*inmask)
		return NULL;
	if (strlen(inmask) > MASK_MAX - 2)	//  room for the added MASK_LEFT and the NUL
		gError(Object, "gLoadMask: mask too long");

	if (*p1 != MASK_LEFT && *p1 != MASK_RIGHT)
		*p2++ = MASK_LEFT;
	
	while (*p1) {
		if (*p1 == MASK_LITERAL)
			*p2++ = *(++p1);
		else if ((unsigned char) *p1 < MASK_MAX  &&  cMaskVal[(unsigned char) *p1])
			*p2++ = cMaskVal[(unsigned char) *p1];
		else if ((unsigned char) *p1 >= MASK_BASE)
			*p2++ = ' ';
		else
			*p2++ = *p1;
		if (*p1)
			p1++;
	}
	*p2 = '\0';

	return cMaskBuf;
}

imeth	gApplyMask(char *inmask, char *intext)
{
	char	mask[MASK_MAX];
	char	*text = intext  &&  *intext ? intext : iStr;	/*  NULL or "":  the current value  */
	char	*p1;
	char	*p2;
	char	*p3;
	int	right, inc;
	char	buf[MASK_MAX];
	int	loadMask = 1;

	if (!inmask  ||  !*inmask)
		return text == iStr ? self : gChangeStrValue(self, text);
	if (strlen(inmask) >= MASK_MAX)
		gError(Object, "gApplyMask: mask too long");
	right = *inmask == MASK_RIGHT;
	inc = right ? -1 : 1;

	for (p1 = inmask; *p1 && loadMask; p1++)
		if ((unsigned char) *p1 >= MASK_BASE)
			loadMask = 0;
	
	strcpy(mask, loadMask ? gLoadMask(String, inmask) + 1 : inmask + 1);

	if (right) {
		p1 = mask + (strlen(mask) - 1);
		p2 = buf + (strlen(mask));
		*p2-- = '\0';
		p3 = strlen(text) ? text + (strlen(text) - 1) : text;
		
	} else {
		p1 = mask;
		p2 = buf;
		p3 = text;
	}
	
	while (!right && *p1 || right && p1 >= mask) {
		if ((unsigned char) *p1 >= MASK_BASE)
			*p2 = getNextCharacter(iv, &p3, text, right, cMaskFun[(unsigned char) *p1 - MASK_BASE]);
		else {
			*p2 = *p1;
			if ((!right && *p3 || right && p3 >= text) && *p2 == *p3)
				p3 += inc;
		}
		p1 += inc;
		p2 += inc;
	}
	if (!right)
		*p2 = '\0';

	return gChangeStrValue(self, buf);
}

static	char	getNextCharacter(ivType *iv, char **p, char *text, int right, int (*fun)(char))
{
	char	ch;
	int	inc = right ? -1 : 1;

	if (fun)
		for ( ; (!right && **p || right && *p >= text) && **p != ' ' && !fun(**p); *p += inc);
	ch = !right && **p || right && *p >= text ? **p != ' ' ? **p : iFiller : iFiller;
	if (!right && **p || right && *p >= text)
		*p += inc;

	return ch;
}

imeth	gRemoveMask(char *inmask, char *text)
{
	char	mask[MASK_MAX];
	char	buf[MASK_MAX];
	char	*p1 = mask;
	char	*p2 = text  &&  *text ? text : iStr;	/*  NULL or "":  the current value  */
	char	*p3 = buf;
	int	loadMask = 1;

	if (!inmask || !*inmask)
		return p2 == iStr ? self : gChangeStrValue(self, text);
	if (strlen(inmask) >= MASK_MAX)
		gError(Object, "gRemoveMask: mask too long");

	for (p1 = inmask; *p1 && loadMask; p1++)
		if ((unsigned char) *p1 >= MASK_BASE)
			loadMask = 0;
	
	strcpy(mask, loadMask ? gLoadMask(String, inmask) + 1 : inmask + 1);

	p1 = mask;
	*p3 = '\0';
	
	while (*p1) {
		if ((unsigned char) *p1 >= MASK_BASE)
			*p3++ = *p2 && *p2 != iFiller ? *p2 : ' ';
		p1++;
		if (*p2)
			p2++;
	}
	*p3 = '\0';

	return gChangeStrValue(self, buf);
}

cmeth	ifun	gMaskFunction(char ch)
{
	/*  the table is indexed by the mask character's internal code; a
	    character that isn't a mask character has no function  */
	unsigned char	c = (unsigned char) ch;
	unsigned char	v = c < MASK_MAX ? cMaskVal[c] : c;

	return v >= MASK_BASE ? (ifun) cMaskFun[v - MASK_BASE] : (ifun) NULL;
}

imeth	char	gSetMaskFiller(char ch)
{
	char	pf = iFiller;

	iFiller = ch;
	return pf;
}

imeth	gUpdateLength()
{
	iLen = strlen(iStr);
	return self;
}

imeth	int	gBufferSize()
{
	return iSize;
}





