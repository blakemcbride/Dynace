
 /*  Nothing in this file has been changed from the previous example.  */

#include <string.h>

defclass  Class1  {
	char	iName[30];
	int	iCode;
	iData;
};

imeth	gSetName(char *name)
{
	/*  iName is a fixed-size array, so the copy is limited to what it holds  */
	strncpy(iName, name, sizeof(iName) - 1);
	iName[sizeof(iName) - 1] = '\0';
	return self;
}

imeth	char	* gGetName : get_name ()
{
	return iName;
}

