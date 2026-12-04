

#ifdef	PLAN9
#include "plan9.h"
#endif

#include <stdio.h>
#ifdef	PLAN9
/*  Plan 9's own C library has no stat, chmod or mkstemp.  A file's kind and
    mode come from dirstat, and the mode is set with dirwstat.  */
struct	stat  {
	ulong	st_mode;
};
#define	S_IFMT	DMDIR
#define	S_IFREG	0

static	int	stat(char *file, struct stat *sb)
{
	Dir	*d = dirstat(file);

	if (!d)
		return -1;
	sb->st_mode = d->mode;
	free(d);
	return 0;
}

static	int	chmod(char *file, ulong mode)
{
	Dir	d;

	nulldir(&d);
	d.mode = mode;
	return dirwstat(file, &d);
}
#else
#include <sys/stat.h>
#endif

#ifndef PLAN9
#include <string.h>
#include <stdlib.h>
#if defined(__minix) ||  !defined(_MSC_VER)
#include <unistd.h>
#endif
#endif


#ifdef	unix
#define RMODE	"r"
#define WMODE	"w"
#else
#define RMODE	"rb"
#define WMODE	"wb"
#endif

static	int	copy(FILE *ffp, FILE *tfp);
static	int	replace(char *tfile, char *ffile, struct stat *sb);

int main(int argc, char *argv[])
{
	FILE	*ffp, *tfp;
	char	*ffile, tfile[20];
	int	fd, r, err = 0;
	struct	stat	sb;

	while (--argc)  {
		ffile = *++argv;
		/*  a missing file (an unmatched pattern in the makefile) or a
		    directory is skipped, as before, without failing  */
		if (stat(ffile, &sb)  ||  (sb.st_mode & S_IFMT) != S_IFREG)  {
			fprintf(stderr, "Can't open %s\n", ffile);
			continue;
		}
		if (NULL == (ffp = fopen(ffile, RMODE)))  {
			fprintf(stderr, "Can't open %s\n", ffile);
			continue;
		}
#ifdef	PLAN9
		strcpy(tfile, "tfdelcr.tmp");
		fd = 0;
		if (NULL == (tfp = fopen(tfile, WMODE)))  {
#else
		strcpy(tfile, "tfXXXXXX");
		fd = mkstemp(tfile);
		if (fd == -1  ||  NULL == (tfp = fdopen(fd, WMODE)))  {
#endif
			fprintf(stderr, "Can't create %s\n", tfile);
			fclose(ffp);
			err = 1;
			continue;
		}
		r = copy(ffp, tfp);
		fclose(ffp);
		if (fclose(tfp))
			r = -1;
		if (r)  {	/*  the original is left as it was  */
			fprintf(stderr, "Error converting %s\n", ffile);
			unlink(tfile);
			err = 1;
		} else if (replace(tfile, ffile, &sb))
			err = 1;
	}
	exit(err);
#ifdef PLAN9
	return 0; /* never reached but needed by Plan-9  */
#endif
}

/*  copy without CRs and ^Zs; -1 on a read or write error  */

static	int	copy(FILE *ffp, FILE *tfp)
{
	int	c;

	while (EOF != (c = getc(ffp)))
		if (c != '\r'  &&  c != 26  &&  EOF == putc(c, tfp))
			return -1;
	return ferror(ffp) ? -1 : 0;
}

/*  Put the converted tfile in place of ffile, with ffile's permissions.  */

static	int	replace(char *tfile, char *ffile, struct stat *sb)
{
	chmod(tfile, sb->st_mode & 07777);
#if	!defined(unix)  &&  !defined(__unix__)  &&  !defined(__APPLE__)
	unlink(ffile);		/*  rename may not replace a file here  */
#endif
	if (rename(tfile, ffile))  {
		fprintf(stderr, "Can't replace %s (the converted file is %s)\n", ffile, tfile);
		return -1;
	}
	return 0;
}

