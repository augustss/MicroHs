MHSTARGET=
MHSOUTPUT=
MHS=../bin/mhs
CACHEMHS=$(MHS)
TMHS=$(MHS) $(MHSTARGET) $(MHSOUTPUT)
EVAL=../bin/mhseval +RTS -H1M -RTS
TESTER=../bin/tester
XTESTER=../bin/tester
.PHONY: test nfib clean errtest alltest cache info
.PHONY: testpreprocessorpaths testcpphost testcacheinstance testcombffi testjsbadparam testffithread testfficallback testengine testprocess testgcsoft testnoimppreludecold testdieexn

alltest: info cache test errtest testforimp testfordynamic testforimpforall testjsnative testcombffi testjsbadparam testffiname testffithread testfficallback testengine testforexp testforimpexp testapplysp testpipenonblockio testprocess testpreprocessorpaths testcpphost testcacheinstance teststaticcache testgcsoft testnoimppreludecold testdieexn

cache:
	rm -f .mhscache
	MHSDIR=.. $(CACHEMHS) -CW AllOfLib

info:
	MHSDIR=.. $(TMHS) -r Info

test:	cache
	MHSDIR=.. $(XTESTER) all.tests

errtest: cache
	MHSDIR=.. $(TESTER) err.tests

testpreprocessorpaths:
	sh preprocessor-paths.sh $(TMHS)

# As in GHC, the preprocessor defines os_HOST_OS and arch_HOST_ARCH.
testcpphost:
	MHSCPPHS=../libexec/cpphs $(TMHS) CppHost -oCppHost.exe && ./CppHost.exe > CppHost.out && diff CppHost.ref CppHost.out

testcacheinstance:
	sh cache-instance.sh $(TMHS)

testnoimppreludecold:
	sh noimpprelude-cold.sh $(TMHS)

testdieexn:
	sh die-exn.sh $(TMHS)

teststaticcache:
	sh static-cache.sh $(TMHS)

testgcsoft:
	sh gc-soft.sh $(TMHS)

# The foreign imports listed in a .combffi file (the JavaScript imports get a number in their name).
# The file is not text: in the C locale sed (on macOS) takes any bytes.
testcombffi:
	MHSDIR=.. $(TMHS) CombFFI -oCombFFI.combffi && export LC_ALL=C && sed -n '/^#####FFI/,/^#####Names/p' CombFFI.combffi | grep -a -E '_CombFFI = |^abs = |^labs = ' | sed 's/^[0-9]*_CombFFI/CombFFI/' | sort > CombFFI.out && diff CombFFI.ref CombFFI.out && rm -f CombFFI.combffi

testforimp:
	$(TMHS) ForeignC -of.exe && ./f.exe > ForeignC.out && diff ForeignC.ref ForeignC.out

# `foreign import ccall "dynamic"`: calls through C function pointers of several types.
testfordynamic:
	$(TMHS) -optc -I. Dynamic dynamic.c -oDynamic.exe && ./Dynamic.exe > Dynamic.out && diff Dynamic.ref Dynamic.out

# Imports marked safe, whose calls the runtime can make on other OS threads (WANT_THREADS).
testffithread:
	$(TMHS) -optc -I. FFIThread ffithread.c -oFFIThread.exe && ./FFIThread.exe > FFIThread.out && diff FFIThread.ref FFIThread.out

# Callbacks into Haskell from C running on pool threads and external pthreads.
testfficallback:
	$(TMHS) -optc -I. FFICallback fficallback.c -oFFICallback.exe && ./FFICallback.exe > FFICallback.out && diff FFICallback.ref FFICallback.out

# Concurrent MicroHs engines (Mhs.Engine, WANT_ENGINES).
testengine:
	MHSDIR=.. $(TMHS) Engine -oEngine.exe && ./Engine.exe > Engine.out 2> Engine.err && diff Engine.ref Engine.out && grep -q "child boom" Engine.err && grep -q "stack overflow" Engine.err && grep -q "heap exhausted" Engine.err && grep -q "Bad LZMA signature" Engine.err && rm -f Engine.err

testforimpforall:
	$(TMHS) ForImpForall -of.exe && ./f.exe > ForImpForall.out && diff ForImpForall.ref ForImpForall.out

# A program that creates JavaScript callbacks also compiles (and runs, as long as it
# does not use them) for a native target.
testjsnative:
	$(TMHS) JSNative -of.exe && ./f.exe > JSNative.out && diff JSNative.ref JSNative.out

# Imports in different modules whose C names come from their position in the module.
testffiname:
	$(TMHS) -optc -I. FFIName -of.exe && ./f.exe > FFIName.out && diff FFIName.ref FFIName.out

# An error in the JavaScript code of an import is reported when the C code is generated.
testjsbadparam:
	{ MHSDIR=.. $(TMHS) JSBadParam -oJSBadParam_c.c 2> JSBadParam.out; test $$? -eq 1; } && diff JSBadParam.ref JSBadParam.out && rm -f JSBadParam_c.c

testforimpjs:
	$(TMHS) -temscripten ForImpJS -of.js && node f.js > ForImpJS.out && diff ForImpJS.ref ForImpJS.out

# `foreign export javascript`: the exports are EMSCRIPTEN_KEEPALIVE, so only
# mhs_init needs listing; the program is compiled as a library (no main).
testforexpjs:
	$(TMHS) -c ForExpJS -oForExpJS_c.c
	emcc -O1 -I../src/runtime -I../src/runtime/unix -DUSE_SYSTEM_RAW -Wno-address-of-packed-member ForExpJS_c.c ../src/runtime/eval.c -lm -sEXPORTED_FUNCTIONS=_mhs_init -sALLOW_MEMORY_GROWTH -sTOTAL_STACK=5MB -sSINGLE_FILE -sMODULARIZE=1 -sEXPORT_NAME=FEJS -ofejs.mjs
	node ForExpJS.mjs > ForExpJS.out && diff ForExpJS.ref ForExpJS.out && rm -f fejs.mjs ForExpJS_c.c

testjsval:
	MHSDIR=.. $(TMHS) -temscripten JSVal -of.js && node f.js > JSVal.out && diff JSVal.ref JSVal.out

# The browser runtime (target browser_rts) is built once, from JSVal (so its
# FFI table has the JavaScript imports of JSVal), and then runs combinator
# programs: JSVal.comb, and a program that is not compiled into it.  In node
# rts-web.js reads the program named by MHS_COMB instead of fetching it.
testbrowserrts:
	MHSDIR=.. $(TMHS) -tbrowser_rts -optc -sENVIRONMENT=web,node JSVal ../src/runtime/web/rts-web.js -orts.js
	MHSDIR=.. $(TMHS) JSVal -oJSVal.comb && MHS_COMB=JSVal.comb node rts.js > JSVal.out && diff JSVal.ref JSVal.out
	MHSDIR=.. $(TMHS) BrowserRtsOther -oBrowserRtsOther.comb && MHS_COMB=BrowserRtsOther.comb node rts.js > BrowserRtsOther.out && diff BrowserRtsOther.ref BrowserRtsOther.out
	rm -f rts.js JSVal.comb BrowserRtsOther.comb

testjscallback:
	MHSDIR=.. $(TMHS) -temscripten JSCallback -of.js && node f.js > JSCallback.out 2>&1 && diff JSCallback.ref JSCallback.out

# A deadlock is detected (BlockedIndefinitelyOnMVar) once the only callback has been freed.
testjsdeadlock:
	MHSDIR=.. $(TMHS) -temscripten JSDeadlock -of.js && node f.js > JSDeadlock.out 2>&1 && diff JSDeadlock.ref JSDeadlock.out

# As testjsdeadlock, but the callback is freed from the JavaScript event loop, while main is blocked.
testjsdeadlockfree:
	MHSDIR=.. $(TMHS) -temscripten JSDeadlockFree -of.js && node f.js > JSDeadlockFree.out 2>&1 && diff JSDeadlockFree.ref JSDeadlockFree.out

# The program ends when main does (exit status 0, right away): the timer armed for a
# thread still in threadDelay must not fire into the stopped runtime.
testjsexittimer:
	MHSDIR=.. $(TMHS) -temscripten JSExitTimer -of.js && node f.js > JSExitTimer.out 2>&1 && diff JSExitTimer.ref JSExitTimer.out

# When the last callback is freed after main has finished, the program ends.
testjsexitcallback:
	MHSDIR=.. $(TMHS) -temscripten JSExitCallback -of.js && node f.js > JSExitCallback.out 2>&1 && diff JSExitCallback.ref JSExitCallback.out

# A callback collected by the JavaScript garbage collector after exit is not freed in the stopped runtime.
testjsfinalizedead:
	MHSDIR=.. $(TMHS) -temscripten JSFinalizeDead -of.js && { node --expose-gc f.js > JSFinalizeDead.out 2>&1; test $$? -eq 1; } && diff JSFinalizeDead.ref JSFinalizeDead.out

# A wasm trap while main runs (an out of bounds read) stops the runtime: a callback
# called later is refused instead of running on the wreckage (exit status 1).
testjstrap:
	cp JSTrap.pre jstrap.js
	MHSDIR=.. $(TMHS) -temscripten jstrap.js JSTrap -of.js && { node f.js > JSTrap.out 2>&1; test $$? -eq 1; } && diff JSTrap.ref JSTrap.out && rm -f jstrap.js

# So does an exception from an unsafe import, also one that cannot be shown.
testjsstopbare:
	cp JSTrap.pre jstrap.js
	MHSDIR=.. $(TMHS) -temscripten jstrap.js JSStopBare -of.js && { node f.js > JSStopBare.out 2>&1; test $$? -eq 1; } && diff JSStopBare.ref JSStopBare.out && rm -f jstrap.js

# The emscripten_web target sleeps with ASYNCIFY while it waits for input.  ASSERTIONS
# makes emscripten check that no JavaScript frame is on the C stack that is unwound
# (and warn on stderr that the runtime is not exited, which that target never does).
# The statistics of +RTS -v show that the end of the program is reached (main_finish).
testjswebinput:
	MHSDIR=.. $(TMHS) -temscripten_web -optc -sASSERTIONS=1 -optc --pre-js -optc JSWebInput.pre JSWebInput -ofw.js && node fw.js +RTS -v -RTS | grep -a -e '^waiting' -e '^got' -e 'GCs$$' | sed 's/^ *[0-9,]* GCs/the end of the program: statistics/' > JSWebInput.out && diff JSWebInput.ref JSWebInput.out && rm -f fw.js fw.wasm

# An exception in a callback does not free the rnf() state of the thread that called
# JavaScript.  AddressSanitizer reports the use after free (and exits with status 1).
testjsrnf:
	MHSDIR=.. $(TMHS) -temscripten -optc -fsanitize=address JSRnf -of.js && node f.js > JSRnf.out 2>&1 && diff JSRnf.ref JSRnf.out

# Showing the uncaught exception of a callback may yield.
testjsshowyield:
	MHSDIR=.. $(TMHS) -temscripten JSShowYield -of.js && node f.js > JSShowYield.out 2>&1 && diff JSShowYield.ref JSShowYield.out

# Taking the result of a callback does not reschedule.
testjsslice:
	MHSDIR=.. $(TMHS) -temscripten JSSlice -of.js && node f.js > JSSlice.out 2>&1 && diff JSSlice.ref JSSlice.out

# The stack of a callback thread that dies of an uncaught exception is not left behind.
testjsdeepdie:
	MHSDIR=.. $(TMHS) -temscripten JSDeepDie -of.js && node f.js > JSDeepDie.out 2>&1 && diff JSDeepDie.ref JSDeepDie.out

# A callback thread that gets BlockedIndefinitelyOnMVar dies silently.
testjsblockedcallback:
	MHSDIR=.. $(TMHS) -temscripten JSBlockedCallback -of.js && node f.js > JSBlockedCallback.out 2>&1 && diff JSBlockedCallback.ref JSBlockedCallback.out

testjsexportblocked:
	MHSDIR=.. $(TMHS) -temscripten JSExportBlocked -of.js && node f.js > JSExportBlocked.out 2>&1 && diff JSExportBlocked.ref JSExportBlocked.out

testforexp:
	$(TMHS) -c -optc --shared -optc -fPIC ForExp -oForExpHs.so && $(CC) -lm ForExp.c ForExpHs.so -Wl,-rpath,'$$ORIGIN' -o ForExp.exe && ./ForExp.exe > ForExp.out && diff ForExp.ref ForExp.out

testforimpexp:
	$(TMHS) -optc -I. Callback hsimp.c -oCallback.exe && ./Callback.exe > Callback.out && diff Callback.ref Callback.out

testapplysp:
	$(TMHS) -optc -I. ApplySP hsasp.c -oApplySP.exe && ./ApplySP.exe > ApplySP.out && diff ApplySP.ref ApplySP.out

testpipenonblockio:
	MHSDIR=.. $(TMHS) -oPipeNonBlockIO.exe PipeNonBlockIO && ./PipeNonBlockIO.exe > PipeNonBlockIO.out && diff PipeNonBlockIO.ref PipeNonBlockIO.out

testprocess:
	MHSDIR=.. $(TMHS) -CR -r Process > Process.out && diff Process.ref Process.out

testpipenonblockioem:
	$(TMHS) PipeNonBlockIO && $(EVAL) > PipeNonBlockIO.out && diff PipeNonBlockIO.ref PipeNonBlockIO.out

# A FILE.js argument embeds a JavaScript file in the output (--pre-js for emscripten)
testjsflag:
	cp JSFlag.pre jsflag.js
	$(TMHS) jsflag.js JSFlag && $(EVAL) > JSFlag.out && diff JSFlag.ref JSFlag.out && rm -f jsflag.js

# The .js files in the jsbits directory of a package are embedded too.
# Install JSBitsLib as package JSBits, with jsbits as MicroCabal installs js-sources.
testjsbits:
	rm -rf jsbitsdb
	$(MHS) -ijsbitspkg -PJSBits-1.0 -oJSBits-1.0.pkg JSBitsLib && $(MHS) -Q JSBits-1.0.pkg jsbitsdb
	mkdir -p jsbitsdb/packages/JSBits-1.0/jsbits && cp jsbitspkg/jsbitslib.pre jsbitsdb/packages/JSBits-1.0/jsbits/jsbitslib.js
	$(TMHS) -ajsbitsdb JSBits && $(EVAL) > JSBits.out && diff JSBits.ref JSBits.out && rm -rf jsbitsdb JSBits-1.0.pkg

nfib:
	$(TMHS) Nfib && $(EVAL)

clean:
	rm -rf cdtest.tmp
	rm -f *.out *.tmp *.js *.exe *.so a.out *_stub.h .mhscache
