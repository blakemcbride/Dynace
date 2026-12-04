
#include <stdlib.h>
#include <ctype.h>
#include <string.h>
#include <unistd.h>
#include <curl/curl.h>

#define INTERNET_OPTION_CLIENT_CERT_CONTEXT      84

defclass HttpRequest {
	iUrl;
	char		*iResponseStr;
	iHeaders;
	iContent;
	iVerb;
	iUser;
	iPass;
	iOutputFileName;
	iErrorMessage;
	iResponseHeaders;
	int	iSecure;
	int	iTimeoutSeconds;
	void	*iCertificate;
	iInternetOpenOptions;

 class:
	 cLogger;	

 init:	class_init;
};


private	imeth	initInstance(object self, char *url, char *verb);
private imeth	int	restCall();

static char *strlwr(char *p);
static size_t header_callback(char *buf, size_t size, size_t nitems, void *userp);
static int my_trace(CURL *handle, curl_infotype type, char *data, size_t size, void *userp);

struct data {
	char trace_ascii; /* 1 or 0 */
};
 

cmeth	gNewHttpRequest(char *url, char *verb)
{
	if (!url || !verb)
		return NULL;
	return initInstance(gNew(super), url, verb);
}

cmeth	gSetLogger(logger)
{
	cLogger = logger;
	return self;
}

private	imeth	initInstance(object self, char *url, char *verb)
{
	iVerb = gNewWithStr(String, verb);
	iUrl = gNewWithStr(String, url);
	iHeaders = gNew(LinkObject);
	iInternetOpenOptions = gNew(IntegerDictionary);
	iTimeoutSeconds = 60;
	return self;
}

imeth	gDispose, gDeepDispose ()
{
	if (iResponseStr)
		free(iResponseStr);
	if (iErrorMessage)
		gDispose(iErrorMessage);
	if (iUser)
		gDispose(iUser);
	if (iPass)
		gDispose(iPass);
	if (iVerb)
		gDispose(iVerb);
	if (iContent)
		gDispose(iContent);
	if (iUrl)
		gDispose(iUrl);
	if (iHeaders)
		gDeepDispose(iHeaders);
	if (iResponseHeaders)
		gDeepDispose(iResponseHeaders);
	if (iOutputFileName)
		gDispose(iOutputFileName);
	if (iInternetOpenOptions)
		gDeepDispose(iInternetOpenOptions);
	return gDispose(super);
}

imeth	gSetSecure(int secure)
{
	iSecure = secure;
	return self;
}

imeth	gSetOutputFileName(char *name) 
{
	if (iOutputFileName)
		iOutputFileName = gDispose(iOutputFileName);
	if (!name)
		return self;
	iOutputFileName = gNewWithStr(String, name);
	return self;
}

imeth	gAddHeader(char *name, char *value)
{
	if (!name || !value)
		return NULL;
	gAddLast(iHeaders, vBuild(String, name, ": ", value, END));
	return self;
}

imeth void gInternetSetOption(int option, char *buffer, int buflen) 
{
	object bufferObj = gNew(String);
	if (buflen <= 0)
		buflen = strlen(buffer);
	gWrite(bufferObj, buffer, buflen);
	gAddInt(iInternetOpenOptions, option, bufferObj);
}

imeth void gInternetSetOptionDirect(int option, void* buffer, int buflen)
{
	(void) option;
	(void) buffer;
	(void) buflen;
	gTraceCall(StackTracer);
	return;
}

/*  On this (libcurl) implementation cert is the name of a client certificate
    file (char *), used as CURLOPT_SSLCERT.  It is not copied.  */
imeth	void	gSetCertificate(void *cert)
{
	iCertificate = cert;
}

imeth	gSetContent(char *content)
{
	if (iContent)
		iContent = gDispose(iContent);
	if (!content)
		return self;
	iContent = gNewWithStr(String, content);
	return self;
}

imeth	gSetContentFromFile(char *filename)
{
	FILE	*fbuf;
	char	buf[256];
	int		readCnt;
	if (iContent)
		iContent = gDispose(iContent);
	if (!filename)
		return NULL;
	fbuf = fopen(filename, "rb");
	if (fbuf == NULL)
		return NULL;
	iContent = gNewWithStr(String, "");
	while ((readCnt = fread(buf, 1, sizeof(buf), fbuf)) > 0)
		gWrite(iContent, buf, readCnt);
	if (ferror(fbuf)) {
		iContent = gDispose(iContent);
		fclose(fbuf);
		return NULL;
	}
	fclose(fbuf);
	return self;
}

imeth	gSetAuth(char *user, char *pass) 
{
	if (!user || !pass)
		return NULL;
	
	if (iUser)
		iUser = gDispose(iUser);
	iUser = gNewWithStr(String, user);
	
	if (iPass)
		iPass = gDispose(iPass);
	iPass = gNewWithStr(String, pass);
	return self;
}

cmeth	int	gPostAndSaveResponseAsFile(char *url, char *contentType, char *content, int flags, char *outputFileName)
{
	object req = gNewHttpRequest(HttpRequest, url, "POST");
	int	res;
	if (content) {
		gSetContent(req, content);
		gAddHeader(req, "Content-Type", contentType ? contentType : "text/plain");
	}
	gSetOutputFileName(req, outputFileName);
	res = gSendRequest(req, flags);
	gDispose(req);
	return res;
}

/*  connFlags are WinINet INTERNET_FLAG_* values on Windows and are ignored here.
    Returns 0 on success, a CURLcode on a transfer error, the HTTP status code
    if the server responded with a status >= 300, or -1 if the output file
    can't be opened.  The error text is available from gGetErrorMessage.  */
imeth	int	gSendRequest(int connFlags)
{
	(void) connFlags;
	return restCall(self);
}

imeth	char	*gGetErrorMessage()
{
	if (!iErrorMessage)
		return NULL;
	return gStringValue(iErrorMessage);
}

imeth	char	*gGetResponse()
{
	return iResponseStr;
}

imeth	void	gSetResponseTimeoutSeconds(int seconds)
{
	iTimeoutSeconds = seconds;
}

imeth	gGetResponseHeaders()
{
	return iResponseHeaders;
}

imeth	char	*gGetResponseHeader(char *headerName)
{
	object val;
	char tmpbuf[256];
	if (!iResponseHeaders)
		return NULL;
	strncpy(tmpbuf, headerName, sizeof(tmpbuf) - 1);
	tmpbuf[sizeof(tmpbuf) - 1] = '\0';
	val = gFindValueStr(iResponseHeaders, strlwr(tmpbuf));
	return val ? gStringValue(val) : NULL;
}


static char *strlwr(char *p)
{
	char *r = p;
	for (; *p ; ++p)
		*p = tolower(*p);
	return r;
}

/* holder for curl fetch */
struct curl_fetch_st {
	char *payload;
	size_t size;
};

/* callback for curl fetch */
static size_t curl_callback (void *contents, size_t size, size_t nmemb, void *userp)
{
	size_t realsize = size * nmemb;                             /* calculate buffer size */
	struct curl_fetch_st *p = (struct curl_fetch_st *) userp;   /* cast pointer to fetch struct */

	/* expand buffer using a temporary pointer to avoid memory leaks */
	char * temp = realloc(p->payload, p->size + realsize + 1);

	/* check allocation */
	if (temp == NULL) {
		/* this isn't good */
		LOG_ERROR(cLogger, "ERROR: Failed to expand buffer in curl_callback");
		/* free buffer */
		free(p->payload);
		p->payload = NULL;
		p->size = 0;
		/* return */
		return 1;
	}

	/* assign payload */
	p->payload = temp;

	/* copy contents to buffer */
	memcpy(&(p->payload[p->size]), contents, realsize);

	/* set new buffer size */
	p->size += realsize;

	/* ensure null termination */
	p->payload[p->size] = 0;

	/* return size */
	return realsize;
}

/*  CURLOPT_HEADERFUNCTION: called with each response header line.  The
    headers go in a StringDictionary keyed by lower-cased name (see
    gGetResponseHeader), and a repeated header's values are joined with
    ", ".  A status line starts a new response (as after a redirect), whose
    headers replace those collected so far.  */

static size_t header_callback(char *buf, size_t size, size_t nitems, void *userp)
{
	size_t	len = size * nitems;
	object	*hp = (object *) userp, val;
	char	*line, *v, *e;

	if (len >= 5  &&  !strncmp(buf, "HTTP/", 5)) {
		if (*hp)
			*hp = gDeepDispose(*hp);
		return len;
	}
	if (!(line = (char *) malloc(len + 1)))
		return len;	/*  skip the header, keep the transfer  */
	memcpy(line, buf, len);
	line[len] = '\0';
	for (e = line + len ; e > line  &&  isspace((unsigned char) e[-1]) ; )
		*--e = '\0';
	if ((v = strchr(line, ':'))  &&  v != line) {
		for (e = v ; e > line  &&  isspace((unsigned char) e[-1]) ; e--);
		*e = '\0';
		for (v++ ; *v == ' '  ||  *v == '\t' ; v++);
		strlwr(line);
		if (!*hp)
			*hp = gNew(StringDictionary);
		if (val = gFindValueStr(*hp, line)) {
			gAppend(val, (object) ", ");
			gAppend(val, (object) v);
		} else
			gAddStr(*hp, line, gNewWithStr(String, v));
	}
	free(line);
	return len;
}

/* fetch and return url body via curl */
static CURLcode fetch_url(CURL *ch, const char *url, struct curl_fetch_st *fetch, FILE *outputFile, long timeoutSeconds)
{
	CURLcode rcode;                   /* curl result code */
	struct data config;

	config.trace_ascii = 1;
	curl_easy_setopt(ch, CURLOPT_DEBUGFUNCTION, my_trace);
	curl_easy_setopt(ch, CURLOPT_DEBUGDATA, &config);
 	curl_easy_setopt(ch, CURLOPT_VERBOSE, 1L);


	/* init payload */
	fetch->payload = (char *) calloc(1, sizeof(fetch->payload));

	/* check payload */
	if (fetch->payload == NULL) {
		/* log error */
		LOG_ERROR(cLogger, "ERROR: Failed to allocate payload in fetch_url");
		/* return error */
		return CURLE_FAILED_INIT;
	}

	/* init size */
	fetch->size = 0;

	/* set url to fetch */
	curl_easy_setopt(ch, CURLOPT_URL, url);

	if (outputFile) {
		/* default write function - fwrite to outputFile */
		curl_easy_setopt(ch, CURLOPT_WRITEFUNCTION, NULL);
		curl_easy_setopt(ch, CURLOPT_WRITEDATA, (void *) outputFile);
	} else {
		/* set calback function */
		curl_easy_setopt(ch, CURLOPT_WRITEFUNCTION, curl_callback);

		/* pass fetch struct pointer */
		curl_easy_setopt(ch, CURLOPT_WRITEDATA, (void *) fetch);
	}

	/* set default user agent */
	curl_easy_setopt(ch, CURLOPT_USERAGENT, "libcurl-agent/1.0");

	/* set timeout */
	curl_easy_setopt(ch, CURLOPT_TIMEOUT, timeoutSeconds);

	/* enable location redirects */
	curl_easy_setopt(ch, CURLOPT_FOLLOWLOCATION, 1L);

	/* set maximum allowed redirects */
	curl_easy_setopt(ch, CURLOPT_MAXREDIRS, 1L);

	LOG_DEBUG(cLogger, "About to run curl_easy_perform()");
	/* fetch the url */
	rcode = curl_easy_perform(ch);
	LOG_DEBUG(cLogger, (char *) curl_easy_strerror(rcode));

	/* return */
	return rcode;
}

private imeth int restCall()
{
	CURL *ch;                                               /* curl handle */
	CURLcode rcode;                                         /* curl result code */

	struct curl_fetch_st curl_fetch;                        /* curl fetch struct */
	struct curl_fetch_st *cf = &curl_fetch;                 /* pointer to fetch struct */
	struct curl_slist *headers = NULL;                      /* http headers to send with request */
	char *verb = gStringValue(iVerb);
	object header, seq;
	FILE *outputFile = NULL;
	char *tmpName = NULL;	/*  the output goes here until the transfer succeeds  */
	long httpCode = 0;
	int ret;

	curl_fetch.payload = NULL;
	curl_fetch.size = 0;

	/*  the headers of this request's response replace any earlier ones  */
	if (iResponseHeaders)
		iResponseHeaders = gDeepDispose(iResponseHeaders);

	/*  The output file is written under a temporary name and renamed over
	    the target only when the transfer succeeds, so a failed request
	    leaves any previous file alone.  */
	if (iOutputFileName) {
		char	*name = gStringValue(iOutputFileName);

		if (tmpName = (char *) malloc(strlen(name) + 9)) {
			sprintf(tmpName, "%s.httptmp", name);
			outputFile = fopen(tmpName, "wb");
		}
		if (!outputFile) {
			if (tmpName)
				free(tmpName);
			if (iErrorMessage)
				gDispose(iErrorMessage);
			iErrorMessage = vBuild(String, "Unable to open output file - ", name, END);
			return -1;
		}
	}

	/* init curl handle */
	if ((ch = curl_easy_init()) == NULL) {
		if (iErrorMessage)
			gDispose(iErrorMessage);
		iErrorMessage = gNewWithStr(String, "ERROR: Failed to create curl handle in fetch_session");
		/* log error */
		LOG_ERROR(cLogger, "Failed to create curl handle in fetch_session");
		if (outputFile) {
			fclose(outputFile);
			remove(tmpName);
			free(tmpName);
		}
		/* return error */
		return CURLE_FAILED_INIT;
	}
	
	for (seq=gSequence(iHeaders) ; header = gNext(seq) ; )
		headers = curl_slist_append(headers, gStringValue(header));
	headers = curl_slist_append(headers, "Expect:");
	
	/* set curl options */
	if (!strcmp(verb, "GET"))
		curl_easy_setopt(ch, CURLOPT_HTTPGET, 1L);
	else if (!strcmp(verb, "HEAD"))
		curl_easy_setopt(ch, CURLOPT_NOBODY, 1L);
	else {
		/* body always comes from iContent, never from the default read callback (stdin) */
		if (iContent || !strcmp(verb, "POST") || !strcmp(verb, "PUT")) {
			curl_easy_setopt(ch, CURLOPT_POSTFIELDSIZE, (long) (iContent ? gSize(iContent) : 0));
			curl_easy_setopt(ch, CURLOPT_POSTFIELDS, iContent ? gStringValue(iContent) : "");
		}
		if (strcmp(verb, "POST"))
			curl_easy_setopt(ch, CURLOPT_CUSTOMREQUEST, verb);
	}

	curl_easy_setopt(ch, CURLOPT_HTTPHEADER, headers);

	if (iUser)
		curl_easy_setopt(ch, CURLOPT_USERNAME, gStringValue(iUser));
	if (iPass)
		curl_easy_setopt(ch, CURLOPT_PASSWORD, gStringValue(iPass));
	if (iCertificate)
		curl_easy_setopt(ch, CURLOPT_SSLCERT, (char *) iCertificate);

	curl_easy_setopt(ch, CURLOPT_HEADERFUNCTION, header_callback);
	curl_easy_setopt(ch, CURLOPT_HEADERDATA, (void *) &iResponseHeaders);

	/* fetch page and capture return code */
	rcode = fetch_url(ch, gStringValue(iUrl), cf, outputFile, (long) iTimeoutSeconds);
	ret = rcode;

	if (rcode != CURLE_OK) {
		if (iErrorMessage)
			gDispose(iErrorMessage);
		iErrorMessage = gNewWithStr(String, (char *) curl_easy_strerror(rcode));
		LOG_DEBUG(cLogger, (char *) curl_easy_strerror(rcode));
	} else {
		curl_easy_getinfo(ch, CURLINFO_RESPONSE_CODE, &httpCode);
		if (httpCode >= 300) {
			char codebuf[32];
			sprintf(codebuf, "%ld", httpCode);
			if (iErrorMessage)
				gDispose(iErrorMessage);
			iErrorMessage = vBuild(String, "HTTP Error Response - ", codebuf, END);
			ret = (int) httpCode;
		} else {
			if (iErrorMessage)
				iErrorMessage = gDispose(iErrorMessage);
			LOG_DEBUG(cLogger, "HttpRequestLinux - succeeded");
		}
	}

	if (outputFile && fclose(outputFile) && ret == CURLE_OK) {
		if (iErrorMessage)
			gDispose(iErrorMessage);
		iErrorMessage = vBuild(String, "Error writing output file - ", gStringValue(iOutputFileName), END);
		ret = CURLE_WRITE_ERROR;
	}
	if (tmpName) {
		if (ret == CURLE_OK  &&  rename(tmpName, gStringValue(iOutputFileName))) {
			if (iErrorMessage)
				gDispose(iErrorMessage);
			iErrorMessage = vBuild(String, "Unable to replace output file - ", gStringValue(iOutputFileName), END);
			ret = CURLE_WRITE_ERROR;
		}
		if (ret != CURLE_OK)
			remove(tmpName);
		free(tmpName);
	}

	/* cleanup curl handle */
	curl_easy_cleanup(ch);

	/* free headers */
	curl_slist_free_all(headers);

	if (iResponseStr)
		free(iResponseStr);
	iResponseStr = cf->payload;

	return ret;
}

static	void	class_init()
{
	char	logbuf[256];
	CURLcode r = curl_global_init(CURL_GLOBAL_ALL);
	if (r != CURLE_OK) {
		sprintf(logbuf, "curl_global_init() failed %s", curl_easy_strerror(r));
		LOG_ERROR(cLogger, logbuf);
	}
	sprintf(logbuf, "curl version %s", curl_version());
	LOG_INFO(cLogger, logbuf);
}

static void dump(const char *text, FILE *stream, unsigned char *ptr, size_t size, char nohex)
{
	size_t i;
	size_t c;
 
	unsigned int width = 0x10;
	int logLevel;
	int fd;
	
	if (!cLogger)
		return;
	logLevel = gGetLogLevel(cLogger);
	if (logLevel < LOG_LEVEL_DEBUG)
		return;
	fd = gOpenLogFile(cLogger);
	if (fd == -1)
		return;
	if (fd == STDOUT_FILENO)
		stream = stdout;
	else if (fd == STDERR_FILENO)
		stream = stderr;
	else if (!(stream = fdopen(fd, "a"))) {
		gCloseLogFile(cLogger, fd);
		return;
	}
 
	if (nohex)
		/* without the hex output, we can fit more on screen */
		width = 0x40;
 
	fprintf(stream, "%s, %10.10lu bytes (0x%8.8lx)\n",
		text, (unsigned long)size, (unsigned long)size);
 
	for (i = 0; i<size; i += width) {
 
		fprintf(stream, "%4.4lx: ", (unsigned long)i);
 
		if (!nohex) {
			/* hex not disabled, show it */
			for (c = 0; c < width; c++)
				if (i + c < size)
					fprintf(stream, "%02x ", ptr[i + c]);
				else
					fputs("   ", stream);
		}
 
		for (c = 0; (c < width) && (i + c < size); c++) {
			/* check for 0D0A; if found, skip past and start a new line of output */
			if (nohex && (i + c + 1 < size) && ptr[i + c] == 0x0D &&
			    ptr[i + c + 1] == 0x0A) {
				i += (c + 2 - width);
				break;
			}
			fprintf(stream, "%c",
				(ptr[i + c] >= 0x20) && (ptr[i + c]<0x80)?ptr[i + c]:'.');
			/* check again for 0D0A, to avoid an extra \n if it's at width */
			if (nohex && (i + c + 2 < size) && ptr[i + c + 1] == 0x0D &&
			    ptr[i + c + 2] == 0x0A) {
				i += (c + 3 - width);
				break;
			}
		}
		fputc('\n', stream); /* newline */
	}
	fflush(stream);
	gUnlockLogFile(cLogger, fd);
	if (fd != STDOUT_FILENO && fd != STDERR_FILENO)
		fclose(stream);
}
 
static int my_trace(CURL *handle, curl_infotype type, char *data, size_t size, void *userp)
{
  struct data *config = (struct data *)userp;
  const char *text;
  (void)handle; /* prevent compiler warning */
 
  switch(type) {
  case CURLINFO_TEXT:
    /* data is not null terminated */
    if (cLogger) {
      char *msg = malloc(size + 1);
      if (msg) {
        memcpy(msg, data, size);
        msg[size] = '\0';
        LOG_DEBUG(cLogger, msg);
        free(msg);
      }
    }
    /* FALLTHROUGH */
  default: /* in case a new one is introduced to shock us */
    return 0;
 
  case CURLINFO_HEADER_OUT:
    text = "=> Send header";
    break;
  case CURLINFO_DATA_OUT:
    text = "=> Send data";
    break;
  case CURLINFO_SSL_DATA_OUT:
    text = "=> Send SSL data";
    break;
  case CURLINFO_HEADER_IN:
    text = "<= Recv header";
    break;
  case CURLINFO_DATA_IN:
    text = "<= Recv data";
    break;
  case CURLINFO_SSL_DATA_IN:
    text = "<= Recv SSL data";
    break;
  }
 
  dump(text, stderr, (unsigned char *)data, size, config->trace_ascii);
  return 0;
}

/*  A copy would share the curl handle, the header list and the buffers, and
    each would free them.  */

imeth	gCopy, gDeepCopy ()
{
	return gShouldNotImplement(self, "Copy/DeepCopy");
}
