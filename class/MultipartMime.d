

defclass MultipartMime {
	iBodyParts;
	iStr;
	char	iBoundaryString[256];
	char	iSubType[32];
	char	iContentType[64];
};

private	imeth	initParseInstance(object self, char *content, char *boundary);
private	imeth	initNewInstance(object self, char *subType, char *boundaryString);
private	cmeth	void	resetString(object *pobj, char *initValue);
static	char	*find_delimiter(char *content, char *from, char *delim, int dlen);

cmeth	gNewMultipartMime(char *subType, char *boundaryString)
{
	if (!boundaryString || !subType)
		return NULL;
	return initNewInstance(gNew(super), subType, boundaryString);
}

cmeth	gParseMultipartFromString(char *content, char *boundary)
{
	object newDoc;
	if (!content || !boundary || *content == '\0' || *boundary == '\0')
		return NULL;
	newDoc = gNew(super);
	if (!initParseInstance(newDoc, content, boundary))
		newDoc = gDispose(newDoc);
	return newDoc;
}

private	imeth	initParseInstance(object self, char *content, char *boundary)
{
	char *curPos = NULL, *endPos, boundaryBuf[256], *buf;
	int boundaryLen, lineBreakCharCnt = 0, headerErr = 0;
	object bodyPart;
	
	strncpy(iBoundaryString, boundary, sizeof(iBoundaryString) - 1);
	iBodyParts = gNew(LinkObject);
	*boundaryBuf = boundaryBuf[1] = '-';
	boundaryBuf[2] = '\0';
	strncat(boundaryBuf, boundary, sizeof(boundaryBuf) - 4);
	boundaryLen = strlen(boundaryBuf);
	while (!headerErr) {
		object headerNames, headerVals, lastVal, bodyPart, seq, seq2, val;
		int contentLen;
		char *bufPos;
		
		if (!curPos) {
			curPos = find_delimiter(content, content, boundaryBuf, boundaryLen);
			if (!curPos)
				return NULL;
			curPos += boundaryLen;
		}
		endPos = find_delimiter(content, curPos, boundaryBuf, boundaryLen);
		
		if (!endPos)
			return NULL;

		/*  skip transport padding and the line break ending the boundary line  */
		while (*curPos == ' ' || *curPos == '\t')
			curPos++;
		if (*curPos == '\r' && curPos[1] == '\n')
			curPos += 2;
		else if (*curPos == '\n')
			curPos++;

		/*  the line break before the next boundary belongs to the boundary  */
		contentLen = endPos - curPos;
		if (contentLen >= 2 && endPos[-2] == '\r' && endPos[-1] == '\n')
			contentLen -= 2;
		else if (contentLen >= 1 && endPos[-1] == '\n')
			contentLen--;
		buf = malloc(contentLen + 1);
		if (!buf)
			return NULL;
		memcpy(buf, curPos, contentLen);
		buf[contentLen] = '\0';

		//process headers
		bufPos = buf;
		headerNames = gNew(LinkObject);
		headerVals = gNew(LinkObject);
		lastVal = NULL;
		while (1) {
			char *headerEndPos, *headerVal, headerEndPosChar;

 			if (*bufPos == '\r' || *bufPos == '\n') {
				if (*bufPos == '\r' && bufPos[1] == '\n')
					bufPos += 2;
				else
					bufPos++;
				break;
			}
			/*  A part may end with its headers and have no body.  The
			    line break after them then belonged to the boundary
			    and is gone, so the headers end at the end of the
			    text, or the last header line does.  */
			if (!*bufPos)
				break;
			headerEndPos = strpbrk(bufPos, "\r\n");
			if (!headerEndPos) {
				if (!strchr(bufPos, ':')  &&  !((*bufPos == ' '  ||  *bufPos == '\t')  &&  lastVal)) {
					headerErr = 1;
					break;
				}
				headerEndPos = bufPos + strlen(bufPos);
			}
			headerEndPosChar = *headerEndPos;
			
			*headerEndPos = '\0';
			if ((*bufPos == ' '  ||  *bufPos == '\t')  &&  lastVal) {
				/*  a folded header:  the line continues the one before  */
				while (*bufPos == ' '  ||  *bufPos == '\t')
					bufPos++;
				if (*bufPos) {
					if (gSize(lastVal))
						gAppend(lastVal, (object) " ");
					gAppend(lastVal, (object) bufPos);
				}
			} else if (headerVal = strchr(bufPos, ':')) {
				*headerVal++ = '\0';
				while (*headerVal == ' ')
					headerVal++;
				/*  each header keeps its own value, also when a
				    name is repeated  */
				gAddLast(headerNames, gNewWithStr(String, bufPos));
				gAddLast(headerVals, lastVal = gNewWithStr(String, headerVal));
			}
			bufPos = headerEndPosChar ? headerEndPos + 1 : headerEndPos;
			if (headerEndPosChar == '\r' && *bufPos == '\n')
				bufPos++;
		}
		
		if (!headerErr) {
			//process body content
			bodyPart = gNewMimeBodyPart(MimeBodyPart, bufPos);
			for (seq=gSequence(headerNames), seq2=gSequence(headerVals) ; val = gNext(seq) ; ) {
				object	v = gNext(seq2);

				if (gSize(v))	/*  a header with no value is dropped  */
					gAddHeader(bodyPart, gStringValue(val), gStringValue(v));
			}
			gDispose(seq2);
			
			gAddLast(iBodyParts, bodyPart);
			curPos = endPos + boundaryLen;
		}
		
		free(buf);
		gDeepDispose(headerNames);
		gDeepDispose(headerVals);
		
		if (!headerErr && *curPos == '-' && curPos[1] == '-')
			break;
	}
	
	return headerErr ? NULL : self;
}

/*  Find the next delimiter line at or after from: "--boundary" (delim) at
    the start of a line, or of the content, followed by "--" (the close
    delimiter) or by optional white space and the end of the line.  The
    same text elsewhere in a line is part of the body.  */

static	char	*find_delimiter(char *content, char *from, char *delim, int dlen)
{
	char	*p, *e;

	for (p=from ; p = strstr(p, delim) ; p++) {
		if (p != content  &&  p[-1] != '\n')
			continue;
		e = p + dlen;
		if (e[0] == '-'  &&  e[1] == '-')
			return p;
		while (*e == ' '  ||  *e == '\t')
			e++;
		if (!*e  ||  *e == '\n'  ||  *e == '\r'  &&  e[1] == '\n')
			return p;
	}
	return NULL;
}

private	imeth	initNewInstance(object self, char *subType, char *boundaryString)
{
	iBodyParts = gNew(LinkObject);
	strncpy(iBoundaryString, boundaryString, sizeof(iBoundaryString) - 1);
	strncpy(iSubType, subType, sizeof(iSubType)-1);
	snprintf(iContentType, sizeof(iContentType), "multipart/%s", subType);
	return self;
}

imeth	gDispose, gDeepDispose ()
{
	if (iStr)
		gDispose(iStr);
	if (iBodyParts)
		gDeepDispose(iBodyParts);
	return gDispose(super);
}

imeth	gAddBodyPart(object bodyPart)
{
	gAddLast(iBodyParts, bodyPart);
	return self;
}

imeth	char	*gGetContentType()
{
	return iContentType;
}

imeth	char	*gGetBoundaryString()
{
	return iBoundaryString;
}

imeth	gGetBodyParts()
{
	return iBodyParts;
}

imeth	char	*gStringValue()
{
	object bodyPart, seq;
	resetString(MultipartMime, &iStr, "");
	for (seq=gSequence(iBodyParts) ; bodyPart = gNext(seq) ; ) {
		gAppend(iStr, (object)"--");
		gAppend(iStr, (object)iBoundaryString);
		gAppend(iStr, (object)"\r\n");
		gAppend(iStr, (object)gStringValue(bodyPart));
		gAppend(iStr, (object)"\r\n");
	}
	gAppend(iStr, (object)"--");
	gAppend(iStr, (object)iBoundaryString);
	gAppend(iStr, (object)"--");
	return gStringValue(iStr);
}

private	cmeth	void	resetString(object *pobj, char *initValue) 
{
	if (IsObj(*pobj))
		gDispose(*pobj);
	*pobj = gNewWithStr(String, initValue ? initValue : "");
}



