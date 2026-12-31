# Define these 3 lines to use GMP for Integer.
#MHSGMPCCFLAGS=-DWANT_GMP=1
#MHSGMP=-ilib/gmp
#MCABALGMP=-fgmp
# AND, for MacOS with homebrew (after brew install gmp):
#MHSGMPCCLIBS= -L/opt/homebrew/lib -lgmp -I/opt/homebrew/include
# OR, for Ubuntu Linux (after apt-get install -y libgmp-dev):
#MHSGMPCCLIBS=-lgmp
#
# Define one of these lines to use mimalloc instead of the system malloc.
# For MacOS on Apple Silicon with homebrew (after brew install mimalloc):
#MHSMIMALLOCLIBS= -L/opt/homebrew/lib -lmimalloc
# For MacOS on Intel with homebrew, or FreeBSD (after pkg install mimalloc):
#MHSMIMALLOCLIBS= -L/usr/local/lib -lmimalloc
# For Ubuntu/Debian Linux (after apt-get install -y libmimalloc-dev):
#MHSMIMALLOCLIBS= -lmimalloc
#

#
# installation prefix
PREFIX=/usr/local
# Unix-like system, 32/64 bit words
CONF=unix
#
RTS=src/runtime
RTSINC=-I$(RTS) -I$(RTS)/$(CONF)
MAINC= $(RTS)/main.c
#

CCWARNS= -Wall
CCOPTS= -O3
# CCOPTS+=  -flto             # useful, but generates harmless warning with gcc
# CCOPTS+=  -march=native     # useful on x86, but breaks on some platforms
# -pthread: the runtime starts OS threads for foreign calls (WANT_THREADS), and some C libraries need the flag.
CCLIBS_SANE= $(MHSGMPCCLIBS) -lm -pthread
CCLIBS= $(MHSGMPCCLIBS) $(MHSMIMALLOCLIBS) -lm -pthread
CCSANITIZE= -fsanitize=undefined -fsanitize=address -fsanitize=pointer-compare -fsanitize=pointer-subtract
CCEVAL= $(CC) $(CCWARNS) $(CCOPTS) $(MHSGMPCCFLAGS) $(RTSINC) $(MAINC) $(RTS)/eval.c $(RTS)/eval_asm.S
#
GHC= ghc
GHCINCS= -ighc -isrc -ilib/libmhs
GHCWARNS= -Wall -Wno-unrecognised-warning-flags -Wno-x-partial -Wno-deprecations
GHCOPTS= -O
GHCEXTS= -XScopedTypeVariables -XTypeSynonymInstances -XMultiParamTypeClasses -XFlexibleInstances
GHCPKGS= -package mtl -package pretty -package haskeline -package process -package time -package ghc-prim -package containers -package deepseq -package directory -package text -package bytestring -package filepath -package array
GHCTOOL= # -F -pgmF Tools/convertX.sh
GHCOUTDIR= ghc-out
GHCOUT= -outputdir $(GHCOUTDIR)
GHCPROF= # -prof -fprof-late #-prof -fprof-auto
GHCFLAGS= $(GHCEXTS) $(GHCINCS) $(GHCWARNS) $(GHCOPTS) $(GHCTOOL) $(GHCPKGS) $(GHCOUT) $(GHCPROF) -main-is MicroHs.Main
#
# Hugs
HUGS= runhugs
FFIHUGS= ffihugs
HUGSINCS= '+Phugs:mhs:src:lib/libmhs:{Hugs}/packages/*:hugs/obj' -98 +o +w
#
TIME=time

#
NODE=node
#NODEFLAGS=--stack_size=8192
#
# The modules of base that the compiler uses too
LIBMHS= $(wildcard lib/libmhs/*/*.hs lib/libmhs/*/*/*.hs lib/libmhs/*/*/*/*.hs)
MHSINCNP= -i $(MHSGMP) -imhs -isrc -ilib -ilib/libmhs
MHSINC=$(MHSINCNP)
MAINMODULE=MicroHs.Main
#
.PHONY:	clean bootstrap bootstrapjit gen-asm-defs install ghcgen newmhs newmhsz cachelib timecompile exampletest cachetest runtest runtestmhs everytest everytestmhs nfibtest info install minstall installmsg upload

all:	bin/mhs libexec/cpphs bin/mcabal

newmhs:	ghcgen mhs.conf
	$(CCEVAL) generated/mhs.c $(CCLIBS) -o bin/mhs
	$(CC) $(CCWARNS) $(MHSGMPCCFLAGS) -g $(RTSINC) $(RTS)/eval.c $(RTS)/eval_asm.S $(MAINC) generated/mhs.c $(CCLIBS) -o bin/mhsgdb

newmhsz:	newmhs
	@rm -f generated/mhs.c
	$(MAKE) generated/mhs.c
	$(CCEVAL) generated/mhs.c $(CCLIBS) -o bin/mhs

sanitizemhs:	ghcgen mhs.conf
	$(CCEVAL) $(CCSANITIZE) generated/mhs.c $(CCLIBS_SANE) -o bin/mhssane

bin/cmhs:	$(RTS)/*.c $(RTS)/*.h $(RTS)/*.S $(RTS)/*/*.h mhs.conf #generated/mhs.c
	@mkdir -p bin
	$(CCEVAL) generated/mhs.c $(CCLIBS) -DWANT_ASM=0 -o bin/cmhs

# Compile mhs from distribution, with C compiler
bin/mhs:	$(RTS)/*.c $(RTS)/*.h $(RTS)/*.S $(RTS)/*/*.h mhs.conf #generated/mhs.c
	@mkdir -p bin
	$(CCEVAL) generated/mhs.c $(CCLIBS) -o bin/mhs

# Compile cpphs from distribution, with C compiler.
# It is in libexec, next to bin, where mhs looks for it,
# so it does not have to be in the PATH.
libexec/cpphs:	$(RTS)/*.c $(RTS)/*.h $(RTS)/*.S $(RTS)/*/*.h #generated/cpphs.c
	@mkdir -p libexec
	$(CCEVAL) generated/cpphs.c $(CCLIBS) -o libexec/cpphs

# Compile mcabal from distribution, with C compiler
bin/mcabal:	$(RTS)/*.c $(RTS)/*.h $(RTS)/*.S $(RTS)/*/*.h #generated/mcabal.c
	@mkdir -p bin
	$(CCEVAL) generated/mcabal.c $(CCLIBS) -o bin/mcabal

# Compile install from distribution, with C compiler
bin/install:	$(RTS)/*.c $(RTS)/*.h $(RTS)/*.S $(RTS)/*/*.h #generated/install.c
	@mkdir -p bin
	$(CCEVAL) generated/install.c $(CCLIBS) -o bin/install

# Compile tester from distribution, with C compiler
bin/tester:	$(RTS)/*.c $(RTS)/*.h $(RTS)/*.S $(RTS)/*/*.h #generated/tester.c
	@mkdir -p bin
	$(CCEVAL) generated/tester.c $(CCLIBS) -o bin/tester

# Compile combinator evaluator
bin/mhseval:	$(RTS)/*.c $(RTS)/*.h $(RTS)/*.S $(RTS)/*/*.h
	@mkdir -p bin
	$(CCEVAL) $(RTS)/comb.c $(CCLIBS) -o bin/mhseval
	size bin/mhseval

bin/mhsevalgdb:	$(RTS)/*.c $(RTS)/*.h $(RTS)/*.S $(RTS)/*/*.h
	@mkdir -p bin
	$(CC) $(CCWARNS) $(MHSGMPCCFLAGS) $(RTSINC) -g $(RTS)/eval.c $(RTS)/eval_asm.S $(RTS)/comb.c $(MAINC) $(CCLIBS) -o bin/mhsevalgdb

bin/mhsevalsane:	$(RTS)/*.c $(RTS)/*.h $(RTS)/*.S $(RTS)/*/*.h
	@mkdir -p bin
	$(CCEVAL) $(CCSANITIZE) $(RTSINC) $(RTS)/comb.c $(CCLIBS_SANE) -o bin/mhsevalsane

#######################
# mhseval, compiled with emscripten. Use in the browser!
#EMCC=emcc
#EMCCFLAGS=-O3 -sEXPORTED_RUNTIME_METHODS=stringToNewUTF8 -sALLOW_MEMORY_GROWTH -sTOTAL_STACK=5MB -sNODERAWFS -sSINGLE_FILE -DUSE_SYSTEM_RAW -sEXIT_RUNTIME
EMCCOPTS= -O3 -sEXPORTED_FUNCTIONS=_apply_sp,_main -sEXPORTED_RUNTIME_METHODS=stringToNewUTF8 -sALLOW_MEMORY_GROWTH -sTOTAL_STACK=5MB -sSINGLE_FILE -DUSE_SYSTEM_RAW -Wno-address-of-packed-member
EMCCLIBS= $(MHSGMPCCLIBS) -lm
EMCCEVAL= emcc $(EMCCOPTS) $(RTSINC) $(MAINC) $(RTS)/eval.c
generated/mhseval.js:	$(RTS)/*.c $(RTS)/*.h $(RTS)/*/*.h
	@mkdir -p bin
	$(EMCCEVAL) $(RTS)/comb.c $(EMCCLIBS) -o generated/mhseval.js

bin/mhs.js:	mhs.js
	@mkdir -p bin
	echo '#! /usr/bin/env node' > bin/mhs.js
	cat mhs.js >> bin/mhs.js
	rm mhs.js
	chmod +x bin/mhs.js

#######################
# Compile mhs with ghc
bin/gmhs:	src/*/*.hs ghc/*.hs ghc/*/*.hs ghc/*/*/*.hs $(LIBMHS)
	@mkdir -p bin
	$(GHC) $(GHCFLAGS) $(RTSINC) $(MAINMODULE) -o bin/gmhs

# Compile mhs with ghc, with code coverage
bin/covmhs:	src/*/*.hs ghc/*.hs ghc/*/*.hs $(LIBMHS)
	@mkdir -p bin
	$(GHC) $(GHCFLAGS) $(RTSINC) -fhpc $(MAINMODULE) -o bin/covmhs

# Generate distribution C file
generated/mhs.c:	bin/mhs src/*/*.hs $(LIBMHS)
	@mkdir -p generated
	bin/mhs -z $(MHSINC) $(MAINMODULE) -ogenerated/mhs.c

generated/install.c:	bin/mhs Tools/Install.hs
	@mkdir -p generated
	bin/mhs -z $(MHSINC) -iTools Install -ogenerated/install.c

generated/tester.c:	bin/mhs Tools/Tester.hs
	@mkdir -p generated
	bin/mhs -z $(MHSINC) -iTools Tester -ogenerated/tester.c

generated/mhs-lsp.c:	bin/mhs src/*/*.hs $(LIBMHS)
	@mkdir -p generated
	bin/mhs -z $(MHSINC) LSP.Main -ogenerated/mhs-lsp.c

ghcgen:	bin/gmhs src/*/*.hs lib/*.hs lib/*/*.hs lib/*/*/*.hs $(LIBMHS)
	bin/gmhs $(MHSINC) $(MAINMODULE) -ogenerated/mhs.c

# This doesn't keep MicroCabal updated.  I'm not sure how to do it
#generated/mcabal.c: MicroCabal/.git
#	bin/mhs -z -iMicroCabal/src -ilib -ogenerated/mcabal.c MicroCabal.Main
#
#MicroCabal/.git:
#	git submodule update --init --depth 1 MicroCabal
generated/mcabal.c:
	bin/mhs -z -i../MicroCabal/src -ilib -ogenerated/mcabal.c MicroCabal.Main

# Flags to read local file system, generate a single .js file, and to avoid ioctl()
mhs.js:	src/*/*.hs $(RTS)/*.h $(RTS)/*/*.h mhs.conf
	bin/mhs $(MHSINC) -temscripten $(MAINMODULE) -o mhs.js

# Make sure boottrapping works
bootstrap:	bin/mhs-stage2
	@echo "*** copy stage2 to bin/mhs"
	cp bin/mhs-stage2 bin/mhs
	cp generated/mhs-stage2.c generated/mhs.c

# Make sure bootstrapping works with the JIT enabled (+RTS -j -RTS).
# On platforms without the JIT, +RTS -j -RTS is a no-op for code generation
# and still exercises sampling.
bootstrapjit:	bin/mhs-stage1 src/*/*.hs $(LIBMHS)
	@echo "*** Build stage2 compiler with JIT (+RTS -j -RTS)"
	bin/mhs-stage1 +RTS -j -RTS -z $(MHSINC) $(MAINMODULE) -ogenerated/mhs-stage2-jit.c
	cmp generated/mhs-stage1.c generated/mhs-stage2-jit.c
	@echo "*** JIT stage2 equal to stage1"
	rm -f generated/mhs-stage2-jit.c

# Build stage1 compiler with existing compiler
bin/mhs-stage1:	bin/mhs src/*/*.hs $(LIBMHS)
	@mkdir -p generated
	@echo "*** Build stage1 compiler, using bin/mhs"
	bin/mhs -z $(MHSINC) $(MAINMODULE) -ogenerated/mhs-stage1.c
	$(CCEVAL) generated/mhs-stage1.c $(CCLIBS) -o bin/mhs-stage1

# Build stage2 compiler with stage1 compiler, and compare
bin/mhs-stage2:	bin/mhs-stage1 src/*/*.hs $(LIBMHS)
	@mkdir -p generated
	@echo "*** Build stage2 compiler, with stage1 compiler"
	bin/mhs-stage1 -z $(MHSINC) $(MAINMODULE) -ogenerated/mhs-stage2.c
	cmp generated/mhs-stage1.c generated/mhs-stage2.c
	@echo "*** stage2 equal to stage1"
	$(CCEVAL) generated/mhs-stage2.c $(CCLIBS) -o bin/mhs-stage2

# Fetch cpphs submodule
cpphssrc/malcolm-wallace-universe/.git:
	git submodule update --init --depth 1 cpphssrc/malcolm-wallace-universe

# Use this cpphs for bootstrapping
USECPPHS=libexec/cpphs

bootstrapcpphs: bin/mhs cpphssrc/malcolm-wallace-universe/.git
	MHSCPPHS=$(USECPPHS) bin/mhs -z -XCPP '-DMIN_VERSION_base(x,y,z)=((x)<4||(x)==4&&(y)<19||(x)==4&&(y)==19&&(z)<=1)' -icpphscompat -icpphssrc/malcolm-wallace-universe/polyparse-1.12/src -icpphssrc/malcolm-wallace-universe/cpphs-1.20.9 cpphssrc/malcolm-wallace-universe/cpphs-1.20.9/cpphs.hs -ogenerated/cpphs.c

mhs.conf: mhs.conf.in
	sed -e "s,%GMPFLAGS,$(MHSGMPCCFLAGS)," -e "s,%GMPLIBS,$(MHSGMPCCLIBS)," -e "s,%MIMALLOCLIBS,$(MHSMIMALLOCLIBS)," mhs.conf.in > mhs.conf

# Run test examples with ghc-compiled compiler
runtest:	tests/*.hs
	cd tests; $(MAKE) alltest

# Run test examples with mhs-compiled compiler
runtestmhs: bin/mhseval bin/mhs
	cd tests; $(MAKE) CACHEMHS=../bin/mhs MHS="../bin/mhs +RTS -H4M -RTS -CR" alltest

# Run test examples with sanitized mhs-compiled compiler
runtestsan: bin/mhsevalsane sanitizemhs
	cd tests; $(MAKE) CACHEMHS=../bin/mhssane MHS="../bin/mhssane +RTS -H4M -RTS -CR" EVAL="../bin/mhsevalsane +RTS -H1M -RTS" info test errtest

runtestgsan: bin/mhsevalsane bin/gmhs
	cd tests; $(MAKE) EVAL="../bin/mhsevalsane +RTS -H1M -RTS" info test errtest

# Run test examples going via JavaScript
runtestemscripten: bin/mhseval bin/mhs libexec/cpphs bin/tester
	cd tests; MHSDIR=.. $(MAKE) XTESTER="../bin/tester -temscripten" CACHEMHS=../bin/mhs MHSTARGET="-temscripten" MHS="../bin/mhs -CR -oout.js" EVAL="$(NODE) $(NODEFLAGS) out.js" cache info test testpipenonblockioem testjsflag testjsbits testforimpjs testjsval testbrowserrts testjscallback testjsdeadlock testjsdeadlockfree testjswebinput testjsrnf testjsshowyield testjsslice testjsdeepdie testjsblockedcallback testjsexportblocked testjsexittimer testjsexitcallback testjsfinalizedead testjstrap testjsstopbare
	cd tests; $(MAKE) MHS=../bin/mhs testforexpjs

runtestinstemscripten:
	cd tests; $(MAKE) XTESTER="../bin/tester -temscripten" MHSTARGET="-temscripten" MHS="mhs.js -oout.js" EVAL="$(NODE) $(NODEFLAGS) out.js" test

# Run test examples going with tcc
runtesttcc: bin/mhseval bin/mhs libexec/cpphs
	cd tests; MHSDIR=.. $(MAKE) XTESTER="../bin/tester -ttcc" MHSTARGET="-ttcc" MHSOUTPUT="-oa.out" EVAL="./a.out" test


# Compress the binary (broken on MacOS)
bin/umhs: bin/mhs
	rm -f bin/umhs
	upx -q -q -obin/umhs bin/mhs

#
timecompile: bin/mhs
	@date
	@git rev-parse HEAD
	$(TIME) bin/mhs +RTS -v -RTS $(MHSINC) $(MAINMODULE)

#
timecachecompile: bin/mhs
	@-rm -f .mhscache
	$(TIME) bin/mhs +RTS -v -RTS -CW AllOfLib
	$(TIME) bin/mhs +RTS -v -RTS -CR -s $(MHSINC) $(MAINMODULE)

#
timemhscompile:
	@date
	@git rev-parse HEAD
	$(TIME) mhs +RTS -v -RTS -z -imhs -isrc $(MAINMODULE)

timejmhscompile:
	@date
	@git rev-parse HEAD
	$(TIME) mhs +RTS -j -v -RTS -z -imhs -isrc $(MAINMODULE)

timecmhscompile: bin/cmhs
	@date
	@git rev-parse HEAD
	@cp bin/cmhs $(MCABALBIN)
	$(TIME) cmhs +RTS -v -RTS -z -imhs -isrc $(MAINMODULE)

timegmhscompile:
	@date
	@git rev-parse HEAD
	$(TIME) bin/gmhs $(MHSINC) $(MAINMODULE)

timeghccompile:
	@date
	@git rev-parse HEAD
	$(TIME) $(GHC) -fforce-recomp $(GHCFLAGS) -O0 $(MAINMODULE) -o bin/gmhs

#
cachelib:
	@-rm -f .mhscache
	bin/mhs -CW AllOfLib

#
clean:
	rm -rf src/*/*.hi src/*/*.o *.comb *.js *.tmp *~ bin/* libexec/* a.out $(GHCOUTDIR) Tools/*.o Tools/*.hi dist-newstyle generated/*-stage* .mhscache .mhscache dist-mcabal Interactive.hs .mhsi lib/*.pkg lib/dist-mcabal mhs.conf *.gcda *.gcno *.profraw
	cd tests; $(MAKE) clean
	-cabal clean
	-git submodule deinit cpphssrc/malcolm-wallace-universe
	-git submodule deinit MicroCabal

oldinstall:
	mkdir -p $(PREFIX)/bin $(PREFIX)/libexec
	cp bin/mhs $(PREFIX)/bin
	-cp libexec/cpphs $(PREFIX)/libexec
	mkdir -p $(PREFIX)/lib/mhs/$(RTS)
	cp -r lib $(PREFIX)/lib/mhs
	cp -r $(RTS)/* $(PREFIX)/lib/mhs/$(RTS)
	cp mhs.conf $(PREFIX)/lib/mhs/mhs.conf
	@echo "***"
	@echo "*** Installation complete"
	@echo "*** Set environment variable MHSDIR to $(PREFIX)/lib/mhs"
	@echo "***"

everytest:	bin/mhs libexec/cpphs bin/mhseval bin/tester exampletest cachetest runtest bootstrap bootstrapjit nfibtest

#everytestmhs:	bin/mhs libexec/cpphs bin/mhseval exampletest info cachetest bootstrap runtestmhs nfibtest
everytestmhs:	everytest

bootcombtest:	bin/gmhs bin/mhseval
	bin/gmhs $(MHSINC) -ogmhs.comb $(MAINMODULE)
	bin/mhseval +RTS -v -rgmhs.comb -RTS $(MHSINC) -omhs.comb $(MAINMODULE)
	cmp gmhs.comb mhs.comb

exampletest:	bin/mhs bin/mhseval Example.hs
	bin/mhs -r Example
	bin/mhs Example && bin/mhseval
	bin/mhs Example -oEx && ./Ex && rm Ex

examplejs: bin/mhs Example.hs
	bin/mhs -temscripten Example -oEx.js
	$(NODE) $(NODEFLAGS) Ex.js
	rm Ex.js

info:	bin/mhs
	bin/mhs -r -itests Info

cachetest:	bin/mhs libexec/cpphs bin/mhseval Example.hs
	rm -f .mhscache
	bin/mhs -CW AllOfLib
	bin/mhs -CR Example && bin/mhseval
	bin/mhs +RTS -v -RTS $(MHSINC) -CR $(MAINMODULE)
	rm -f .mhscache

nfibtest: bin/mhs bin/mhseval
	bin/mhs -itests Nfib && bin/mhseval

######

VERSION=0.18.9.0
HVERSION=0,18,9,0
MCABAL=$(HOME)/.mcabal
MCABALMHS=$(MCABAL)/mhs-$(VERSION)
MDATA=$(MCABALMHS)/packages/mhs-$(VERSION)/data
MRUNTIME=$(MDATA)/$(RTS)
MCABALBIN=$(MCABAL)/bin
MCABALLIBEXEC=$(MCABAL)/libexec
BASE=base-$(VERSION)
$(MCABALBIN)/mhs: bin/mhs $(RTS)/*.[chS] mhs.conf machdep
	@mkdir -p $(MCABALBIN)
	bin/mhs -z $(MHSINCNP) $(MAINMODULE) -o$(MCABALBIN)/mhs

$(MCABALLIBEXEC)/cpphs: libexec/cpphs
	@mkdir -p $(MCABALLIBEXEC)
	cp libexec/cpphs $(MCABALLIBEXEC)

$(MCABALBIN)/mcabal: bin/mcabal
	@mkdir -p $(MCABALBIN)
	cp bin/mcabal $(MCABALBIN)

preparedist:	newmhsz bootstrapcpphs
	rm -f generated/mcabal.c generated/mhseval.js generated/base.pkg
	$(MAKE) generated/mcabal.c
	$(MAKE) generated/install.c
	$(MAKE) generated/tester.c
	$(MAKE) generated/mhs-lsp.c
	$(MAKE) generated/mhseval.js
	$(MAKE) generated/base.pkg

generated/base.pkg: bin/mhs bin/mcabal
	cd lib; PATH=../bin:"$$PATH" mcabal $(MCABALGMP) build
	cp lib/dist-mcabal/base-$(VERSION).pkg generated/base.pkg

install:	installmsg minstall

installmsg:
	@echo '***************************************************'
	@echo "* Installing MicroHs $(VERSION)"
	@echo "*  Binaries (in $(MCABALBIN)):"
	@echo '*    mhs     - MicroHs compiler'
	@echo '*    mcabal  - cabal for MicroHs'
	@echo '*    mhs-lsp - language server'
	@echo "*  Programs run by mhs (in $(MCABALLIBEXEC)):"
	@echo '*    cpphs   - C preprocessor'
	@echo '*  Libraries:'
	@echo '*    base (array, bytestring, deepseq, directory, hashable, text, stm)'
	@echo '*  Configuration (in $(MDATA)):'
	@echo '*    mhs.conf  – package path and build targets'
	@echo '***************************************************'
	@echo ''

minstall: bin/install
	bin/install -i$(MCABAL) GMPFLAGS="$(MHSGMPCCFLAGS)" GMPLIBS="$(MHSGMPCCLIBS)" MIMALLOCLIBS="$(MHSMIMALLOCLIBS)"

oldminstall:	bin/mhs libexec/cpphs bin/mcabal machdep
	@mkdir -p $(MCABALBIN)
	@mkdir -p $(MCABALLIBEXEC)
	@mkdir -p $(MRUNTIME)
	cp bin/mhs bin/mcabal $(MCABALBIN)
	cp libexec/cpphs $(MCABALLIBEXEC)
	cp mhs.conf $(MDATA)
	cp -r $(RTS)/* $(MRUNTIME)
	@mkdir -p $(MCABALMHS)
	bin/mhs -Q generated/base.pkg $(MCABALMHS)
	@echo $$PATH | tr ':' '\012' | grep -q $(MCABALBIN) || echo '***' Add $(MCABALBIN) to the PATH

install-pgo: bin/install
	bin/install --pgo -i$(MCABAL) GMPFLAGS="$(MHSGMPCCFLAGS)" GMPLIBS="$(MHSGMPCCLIBS)" MIMALLOCLIBS="$(MHSMIMALLOCLIBS)"

machdep:
	$(CC) Tools/machdep.c -o machdep.exe && ./machdep.exe > $(RTS)/MachDeps.h && rm machdep.exe

# Regenerate checked-in architecture-specific assembly evaluator constants (src/runtime/eval_asm_defs_<arch>.h).
# Run manually whenever struct layouts, enum node_tag values, or pointer tags in eval.c change.
gen-asm-defs:
	$(CC) $(CCWARNS) $(MHSGMPCCFLAGS) $(RTSINC) $(RTS)/gen_asm_defs.c $(RTS)/comb.c $(CCLIBS) -o gen_asm_defs.exe
	./gen_asm_defs.exe --write $(RTS)
	rm -f gen_asm_defs.exe

# Install with recompiling
slowinstall:	libexec/cpphs bin/mcabal bin/mhs machdep
	@mkdir -p $(MCABALBIN)
	@mkdir -p $(MCABALLIBEXEC)
	@mkdir -p $(MRUNTIME)
	cp bin/mcabal $(MCABALBIN)
	cp libexec/cpphs $(MCABALLIBEXEC)
	cp mhs.conf $(MDATA)
	cp -r $(RTS)/* $(MRUNTIME)
	bin/mhs -z $(MHSINCNP) $(MAINMODULE) -o$(MCABALBIN)/mhs
	cd lib; PATH=$(MCABALBIN):"$$PATH" mcabal $(MCABALGMP) install
	@echo $$PATH | tr ':' '\012' | grep -q $(MCABALBIN) || echo '***' Add $(MCABALBIN) to the PATH

#####

# Profile Guided Optimization for LLVM on MacOS
# This gives about a 5% speedup on my M4 MacMini
llvmpgo:
	rm -f *.profraw
	$(CCEVAL) -flto -fprofile-generate generated/mhs.c $(CCLIBS) -o $(MCABALBIN)/mhs.gen
	mhs.gen -imhs -isrc MicroHs.Main
	xcrun llvm-profdata merge -output=code.profdata *.profraw
	$(CCEVAL) -flto -fprofile-use=code.profdata generated/mhs.c $(CCLIBS) -o $(MCABALBIN)/mhs.pgo

#####
# Hugs
HUGS= runhugs
HUGSINCS= '+Phugs:src:lib/libmhs:{Hugs}/packages/*:hugs/obj' -98 +o +w -h100m

generated/hmhs.c:
	@mkdir -p generated
	$(HUGS) $(HUGSINCS) hugs/Main.hs $(MHSINC) $(MAINMODULE) -ogenerated/hmhs.c

bin/hmhs: generated/hmhs.c
	@mkdir -p bin
	$(CCEVAL) generated/hmhs.c $(CCLIBS) -o bin/hmhs

testhugs: newmhs
	rm -f generated/hmhs.c
	make bin/hmhs
	bin/hmhs $(MHSINC) $(MAINMODULE) -ohugs-mhs.comb
	bin/mhs  $(MHSINC) $(MAINMODULE) -omhs-mhs.comb
	cmp hugs-mhs.comb mhs-mhs.comb

upload:
	rm -rf ~/.mcabal
	make clean
	make USECPPHS=cpphs preparedist
	make install
	mcabal install canvhs
	(cd web-mhs; make clean; make)
	git commit -a -m Regen
	git push
