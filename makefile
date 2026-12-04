# Makefile for Linux, Mac, BSD, Cygwin, Solaris, etc.   	-*-Makefile-*-
# "make debug" builds with DEBUG=1.  makefile.inc records the build options
# (lib/buildopts), so it has to see the ones the debug target will use;
# otherwise the record changes twice on every run and everything is rebuilt.
ifneq ($(filter debug,$(MAKECMDGOALS)),)
DEBUG = 1
endif
include makefile.inc
all : setup.unx
	cd kernel   ; $(MAKE) -f makefile
	cd class    ; $(MAKE) -f makefile
	cd threads  ; $(MAKE) -f makefile
ifeq ($(CC),$(HCC))  # no need to make on cross-compile
	cd dpp      ; $(MAKE) -f makefile install
endif
	cd generics ; $(MAKE) -f makefile
base : makegens
	cd kernel   ; $(MAKE) -f makefile
	cd class    ; $(MAKE) -f makefile
	cd threads  ; $(MAKE) -f makefile
	cd generics ; $(MAKE) -f makefile
# rebuilds the entire system from scratch
all-scratch :
	$(MAKE) realclean
	$(MAKE) all
debug : setup.unx
	cd kernel   ; $(MAKE) -f makefile DEBUG=1
	cd class    ; $(MAKE) -f makefile DEBUG=1
	cd threads  ; $(MAKE) -f makefile DEBUG=1
ifeq ($(CC),$(HCC))  # no need to make on cross-compile
	cd dpp      ; $(MAKE) -f makefile DEBUG=1 install
endif
	cd generics ; $(MAKE) -f makefile DEBUG=1
# AddressSanitizer/UBSan build, then run all examples under it.
# Replaces lib/dynace.a and bin/dpp; run "make clean all" afterwards to restore a normal build.
asan :
	$(MAKE) clean
	$(MAKE) ASAN=1
	examples/asan-run.sh

clean :
	cd kernel   ; $(MAKE) $@ -f makefile
	cd class    ; $(MAKE) $@ -f makefile
	cd threads  ; $(MAKE) $@ -f makefile
	cd generics ; $(MAKE) $@ -f makefile
	cd dpp      ; $(MAKE) $@ -f makefile
	find . -name '*~' -exec rm \{\} \;
	find . -name '*.o' -exec rm \{\} \;
	find . -name '*.obj' -exec rm \{\} \;
	find . -name '*.tmp' -exec rm \{\} \;
	find . -name '*.{*' -exec rm \{\} \;
	find . -name '--linux-.---' -exec rm - \{\} \;
	find examples -name '*.exe' -exec rm \{\} \;
	find examples -name 'main' -exec rm \{\} \;
realclean : clean
	rm -f setup.unx setup.dos setup.p9
ifeq ($(CC),$(HCC))  # keep host dpp if we are cross compiling
	rm -f bin/dpp
	rm -f bin/dpp.exe
	rm -f bin/delcr
	rm -f bin/delcr.exe
	rm -f bin/addcr
endif
	rm -rf lib/dynace.a lib/wds.a lib/dynlcm.lib lib/dynm32.pdb lib/buildopts
ship-unix : realclean
	find . -name '*.exe' -exec rm \{\} \;
setup.unx :
	@-mkdir lib
	cd bin ; $(HCC) -o delcr -O delcr.c
	cd kernel   ; ../bin/delcr makefile README *.d
	cd class    ; ../bin/delcr makefile README *.d
	cd threads  ; ../bin/delcr makefile README *.d
	cd dpp      ; ../bin/delcr makefile README *.d
#  Times associated with .c files must be after the .d files for make's sake
	sleep 2
	cd kernel   ; ../bin/delcr *.h *.iv *.c
	cd class    ; ../bin/delcr *.h *.c
	cd threads  ; ../bin/delcr *.c
	cd dpp      ; ../bin/delcr *.h
	sleep 2
	cd dpp      ; ../bin/delcr *.c
	cd docs     ; ../bin/delcr *.txt
	cd generics ; ../bin/delcr makefile README makegens mkgens3 mkgens4 mkgens4f mkgensx
	cd include  ; ../bin/delcr *.h
	cd generics ; chmod 775 makegens mkgens3 mkgens4 mkgens4f mkgensx
	find examples -name 'makefile' -exec bin/delcr \{\} \;
	find examples -name 'readme'       -exec bin/delcr \{\} \;
	find examples -name 'README'       -exec bin/delcr \{\} \;
	find examples -name '*.h'          -exec bin/delcr \{\} \;
	find examples -name '*.d'          -exec bin/delcr \{\} \;
	find examples -name '*.c'          -exec bin/delcr \{\} \;
	bin/delcr examples/list.txt makefile makefile.inc
#	find multhead -type f -exec bin/delcr \{\} \;
	rm -f setup.dos
	touch setup.unx
setup.dos :
	cd bin ; $(CC) -o addcr -O addcr.c
	cd include  ; ../bin/addcr *.h
	cd kernel   ; ../bin/addcr  README *.d *.h *.iv *.c
	cd class    ; ../bin/addcr  README *.d *.h *.c
	cd threads  ; ../bin/addcr  README *.d     *.c
	cd dpp      ; ../bin/addcr  README *.d *.h *.c
	cd docs     ; ../bin/addcr *.txt
	cd generics ; ../bin/addcr  README
	find examples -name 'readme'       -exec bin/addcr \{\} \;
	find examples -name 'README'       -exec bin/addcr \{\} \;
	find examples -name '*.h'          -exec bin/addcr \{\} \;
	find examples -name '*.d'          -exec bin/addcr \{\} \;
	find examples -name '*.c'          -exec bin/addcr \{\} \;
	bin/addcr examples/list.txt
	rm -f setup.unx
	touch setup.dos

# rebuilds generics.h from scratch
makegens:
	cd kernel ; rm -f generics.* ; $(DPP) $(DPPOPTS) -h -i -s *.d ; mv generics.h ../include
	cd class ; $(DPP) $(DPPOPTS) -h -i -g ../include/generics.h -s *.d ; mv generics.h ../include
	cd threads ; $(DPP) $(DPPOPTS) -h -i -g ../include/generics.h -s *.d ; mv generics.h ../include

# rebuilds generics.h from scratch and pre-processes all .d files
newgens : makegens
	cd kernel   ;  $(MAKE) -f makefile reallynewgens
	cd class    ;  $(MAKE) -f makefile newgens
	cd threads  ;  $(MAKE) -f makefile newgens
ifeq ($(CC),$(HCC))  # not on cross-compile
	cd dpp      ;  $(MAKE) -f makefile newgens  ;  $(MAKE) -f makefile generics.c
endif
# Regenerates generics.h (from scratch) and every generated .c file from the
# .d files, with the default strategy, so that the tree can be built without
# a dpp (as the committed files are).  dpp is first built from the files
# there now.
bootable: all
	$(MAKE) -f makefile STRAT=-S2 newgens
