

#include <stdio.h>
#include <string.h>
#include <stdlib.h>
#include <sys/stat.h>
#if	!defined(_MSC_VER)
#include <unistd.h>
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
		strcpy(tfile, "tfXXXXXX");
		fd = mkstemp(tfile);
		if (fd == -1  ||  NULL == (tfp = fdopen(fd, WMODE)))  {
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
}

/*  copy with a CR before each LF that lacks one; -1 on a read or write error  */

static	int	copy(FILE *ffp, FILE *tfp)
{
	int	c, pc;

	for (pc=0 ; EOF != (c = getc(ffp)) ; pc = c)  {
		if (c == '\n'  &&  pc != '\r'  &&  EOF == putc('\r', tfp))
			return -1;
		if (EOF == putc(c, tfp))
			return -1;
	}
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

