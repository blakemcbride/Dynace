
include ../makefile.inc

DPPOPTS += $(STRAT)

ifdef	GC
CFLAGS += -DUSE_GC
endif

TARGET = dpp$(EXE)

CLASSES = Prototype.d InputStream.d OutputStream.d Token.d ArgumentList.d OutputStream2.d

CFILES = dpp.c

OBJS = $(CFILES:.c=.o) $(CLASSES:.d=.o)

$(TARGET) : generics.1 generics.h generics.o $(OBJS)
	$(CC) $(OPT) -o $(TARGET) $(OBJS) generics.o $(LIBDIR)/dynace.a $(LDFLAGS)

install : $(TARGET)
ifeq ($(CC),$(HCC))
	cp $(TARGET) $(BINDIR)
else
	: do nothing
endif

generics.h : $(CLASSES)
	$(DPP) $(DPPOPTS) -g -t -h -p $?

generics.c : generics.h
	$(DPP) $(DPPOPTS) -g -c

generics.o : generics.c 
	$(CC) $(GFLAGS) -c $<

$(OBJS) generics.o : $(OPTSTAMP) $(INCDIR)/dynl.h

$(OBJS) : dpp.h

generics.1 newgens:
	-rm -f generics.*
	$(DPP) $(DPPOPTS) -g $(INCDIR)/generics.h -p $(CLASSES) -h
	touch generics.1

clean realclean:
	-rm -f *.obj *.exe $(TARGET) *.o *~

