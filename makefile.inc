
# The directory holding this file, as the including makefile sees it
# ("./" or "../"); taken before any other file is included.
TOPDIR := $(dir $(lastword $(MAKEFILE_LIST)))

ifdef DEBUG
OPT = -g
else
OPT = -O3
endif

# AddressSanitizer + UndefinedBehaviorSanitizer build (see "make asan")
ifdef ASAN
OPT = -g -O1 -fno-omit-frame-pointer -fsanitize=address,undefined
endif

.SUFFIXES: .d .iv
.PRECIOUS : %.c %.iv
BINDIR = ../bin
LIBDIR = ../lib
INCDIR = ../include

# 32 bit ARM processor with software float
# I had to use -D_FORTIFY_SOURCE=0 because the target system had an old GLIBC
ifdef ARM32SF  
CC = arm-linux-gnueabi-gcc -U_FORTIFY_SOURCE -D_FORTIFY_SOURCE=0
HCC = gcc # for the host
else
CC = gcc
HCC = gcc
endif

DPP = $(BINDIR)/dpp
DPPOPTS = -C

ifdef THIRTYTWOBIT
OPT += -m32
endif

ifdef	BOEHM_GC
OPT += -DBOEHM_GC
endif

ifdef CYGWIN
EXE = .exe
endif

# -fPIC required by WINE
CFLAGS = -I$(INCDIR) $(OPT) -Wno-parentheses -fPIC

LDFLAGS = -lm

ifdef	BOEHM_GC
LDFLAGS += -lgc
endif

ifdef NATIVE_THREADS
CFLAGS += -DNATIVE_THREADS
LDFLAGS += -lpthread
endif

ifdef NO_CYGWIN
EXE = .exe
CFLAGS += -mno-cygwin
endif

ifdef CPLUS
CFLAGS += -x c++
endif

ifdef FASTWIDE
DPPOPTS += -F
endif

ifdef INLINE
DPPOPTS += -S4
endif

ifdef OVERLOADS
DPPOPTS += -X
endif

DPPOPTS += $(STRAT)
GFLAGS = $(CFLAGS) -Wno-return-type -fPIC

# Every object depends on OPTSTAMP, which holds the build options.  It is
# rewritten (and so dated now) only when they change, so building with a
# different DEBUG, NATIVE_THREADS, BOEHM_GC, THIRTYTWOBIT, ASAN, CC, ...
# rebuilds the objects.  A new stamp is dated in the past, so that it
# doesn't rebuild what is already there.
OPTSTAMP := $(TOPDIR)lib/buildopts
BUILDOPTS := $(CC) $(CFLAGS) $(LDFLAGS) $(DPPOPTS) $(GC)
_OPTSTAMP := $(shell mkdir -p $(TOPDIR)lib; \
	if [ ! -f $(OPTSTAMP) ]; then \
		echo '$(BUILDOPTS)' > $(OPTSTAMP); touch -t 200001010000 $(OPTSTAMP); \
	elif [ "`cat $(OPTSTAMP)`" != '$(BUILDOPTS)' ]; then \
		echo '$(BUILDOPTS)' > $(OPTSTAMP); \
	fi)

%.c: %.d
	$(DPP) $(DPPOPTS) -p $<
