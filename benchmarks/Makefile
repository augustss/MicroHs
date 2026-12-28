# Build and run the benchmark suite.
#
#   make build          -- compile every benchmark + the harness
#   make bench          -- build, then run the harness (writes benchmarks/results/run-<ts>.json)
#   make bench RUNS=10  -- same, but run each benchmark's executable 10 times instead of the default 5
#   make clean          -- remove compiled executables (keeps .hs/.out/results)
#   make compare REVS="v0.16.9.0 ."
#                       -- compare versions with compare.sh, see README.md
#   make jit            -- time the JIT compilers with jit.sh, see README.md
#   make nofib          -- setup, build, calibrate, and benchmark GHC nofib (see README.md)
#
MHS        = bin/mhs
MHSFLAGS   = -ilib -ibenchmarks -CR
RUNS       = 5
NOFIB_RUNS = 3
REVS       = .

BENCHMARKS = NFib TightIntLoop NumericIntegration FibInteger FibInt FibTail PrimesSieve MergeSort ExprEval ForkJoin ListFusion

.PHONY: build bench clean cachelib compare jit nofib nofib-setup

# Each benchmark below is a separate mhs invocation, and every one of them
# pulls in the base library. Priming ../.mhscache once up front
# means the -CR in MHSFLAGS lets them all reuse that compiled base instead
# of each recompiling it from scratch.
cachelib:
	cd .. && rm -f .mhscache && $(MHS) -ilib -CW AllOfLib

build: cachelib $(BENCHMARKS:%=%.exe) BenchHarness.exe

%.exe: Loads/%.hs
	cd .. && $(MHS) $(MHSFLAGS) Loads.$* -o benchmarks/$@

BenchHarness.exe: Util/BenchHarness.hs Util/RunStats.hs Util/Json.hs
	cd .. && $(MHS) $(MHSFLAGS) Util.BenchHarness -o benchmarks/BenchHarness.exe

bench: build
	cd .. && benchmarks/BenchHarness.exe $(RUNS)

compare:
	./compare.sh -n $(RUNS) $(REVS)

jit:
	./jit.sh -m $(MHS) -n $(RUNS)

nofib-setup:
	./nofib.py setup -m $(MHS)

nofib:
	./nofib.py all -m $(MHS) -n $(NOFIB_RUNS)

clean:
	rm -f *.exe
