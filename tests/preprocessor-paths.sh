#!/bin/sh
# Run from tests, with the compiler (and optional compiler flags) as arguments.
set -eu
root=$(cd .. && pwd)
compiler=$1
shift
work=$(mktemp -d)
savedpath=$PATH
unset MHSCPPHS
trap 'rm -rf "$work"' EXIT HUP INT TERM

for name in 'installed mhs' "installed mhs's"; do
    inst=$work/$name
    mkdir -p "$inst/bin" "$inst/libexec" "$inst/path" "$inst/src" "$inst/tmp" "$inst/input files"
    cp "$compiler" "$inst/bin/mhs"
    # The compiler finds cpphs in libexec, next to its own bin directory.
    # It must not use the one in the PATH, which fails.
    cp "$root/libexec/cpphs" "$inst/libexec/cpphs"
    printf '#!/bin/sh\nexit 1\n' > "$inst/path/cpphs"
    chmod +x "$inst/path/cpphs"
    cp "$root/mhs.conf" "$inst/mhs.conf"
    cp -R "$root/src/runtime" "$inst/src/runtime"
    ln -s "$root/lib" "$inst/lib"
    export MHSDIR="$inst" TMPDIR="$inst/tmp"
    PATH="$inst/path:$savedpath"
    # Resolve this header through the compiler's generated runtime -I argument.
    echo '#define PATH_VALUE 42' > "$inst/src/runtime/path-test.h"
    cat > "$inst/input files/CppPath.hs" <<'EOF'
{-# LANGUAGE CPP #-}
module CppPath where
#include "path-test.h"
main = do
  print PATH_VALUE
  putStrLn PATH_TEXT
EOF
    "$inst/bin/mhs" "$@" "-DPATH_TEXT=\"$name\"" \
        "$inst/input files/CppPath.hs" "-o$work/result.comb"
    "$root/bin/mhseval" +RTS "-r$work/result.comb" -RTS > "$work/result"
    printf '42\n%s\n' "$name" > "$work/expected"
    diff "$work/expected" "$work/result"

    # Locations must keep the whole file name, including spaces, when the
    # source goes through the preprocessor and comes back with #line directives.
    cat > "$inst/input files/CppLine.hs" <<'EOF'
{-# LANGUAGE CPP #-}
module CppLine where
x :: Int
x = "not an int"
EOF
    if "$inst/bin/mhs" "$@" "$inst/input files/CppLine.hs" "-o$work/result.comb" 2> "$work/error"; then
        echo 'expected CppLine.hs to fail to compile'; exit 1
    fi
    grep -F "$inst/input files/CppLine.hs:4:5" "$work/error" > /dev/null
    # A bare #line directive keeps the current file name.
    cat > "$inst/input files/CppBareLine.hs" <<'EOF'
{-# LANGUAGE CPP #-}
module CppBareLine where
x :: Int
#line 7
x = "not an int"
EOF
    if "$inst/bin/mhs" "$@" "$inst/input files/CppBareLine.hs" "-o$work/result.comb" 2> "$work/error"; then
        echo 'expected CppBareLine.hs to fail to compile'; exit 1
    fi
    grep -F "$inst/input files/CppBareLine.hs:7:5" "$work/error" > /dev/null

    # CPP is found after a comma in a LANGUAGE pragma.
    cat > "$inst/input files/CppComma.hs" <<'EOF'
{-# LANGUAGE ScopedTypeVariables,CPP #-}
module CppComma where
#define COMMA_VALUE 17
main = print COMMA_VALUE
EOF
    "$inst/bin/mhs" "$@" "$inst/input files/CppComma.hs" "-o$work/result.comb"
    "$root/bin/mhseval" +RTS "-r$work/result.comb" -RTS > "$work/result"
    echo 17 | diff - "$work/result"

    # Check the custom preprocessor's positional arguments, including an empty one.
    cat > "$inst/bin/preprocessor" <<'EOF'
#!/bin/sh
set -eu
test "$#" = 5
test -f "$1"
test "$4" = "space and single ' quote"
test -z "$5"
cp "$2" "$3"
EOF
    chmod +x "$inst/bin/preprocessor"
    "$inst/bin/mhs" "$@" -F -pgmF "$inst/bin/preprocessor" \
        -optF "space and single ' quote" -optF '' \
        "-DPATH_TEXT=\"$name\"" "$inst/input files/CppPath.hs" "-o$work/result.comb"
    "$root/bin/mhseval" +RTS "-r$work/result.comb" -RTS > "$work/result"
    diff "$work/expected" "$work/result"

    # A stand-in for hsc2hs checks its arguments without requiring that tool.
    cat > "$inst/bin/hsc2hs" <<'EOF'
#!/bin/sh
set -eu
test "$#" = 10
test "$1" = -o
test "$3" = -D__MHS__
case "$4" in -D*_HOST_OS) ;; *) exit 1;; esac
case "$5" in -D*_HOST_ARCH) ;; *) exit 1;; esac
case "$6" in -D*_BUILD_OS) ;; *) exit 1;; esac
case "$7" in -D*_BUILD_ARCH) ;; *) exit 1;; esac
test "$8" = "-I$MHSDIR/src/runtime"
test "$9" = "-I$MHSDIR/src/runtime/unix"
printf '{-# LINE 1 "%s" #-}\n' "${10}" > "$2"
cat "${10}" >> "$2"
EOF
    chmod +x "$inst/bin/hsc2hs"
    export MHSHSC2HS="$inst/bin/hsc2hs"
    printf 'module HscPath where\nmain = print (42 :: Int)\n' > "$inst/input files/HscPath.hsc"
    "$inst/bin/mhs" "$@" "-i$inst/input files" HscPath "-o$work/result.comb"
    "$root/bin/mhseval" +RTS "-r$work/result.comb" -RTS > "$work/result"
    printf '42\n' > "$work/expected"
    diff "$work/expected" "$work/result"
    printf 'module HscLine where\nx :: Int\nx = "not an int"\n' > "$inst/input files/HscLine.hsc"
    if "$inst/bin/mhs" "$@" "-i$inst/input files" HscLine "-o$work/result.comb" 2> "$work/error"; then
        echo 'expected HscLine.hsc to fail to compile'; exit 1
    fi
    grep -F "$inst/input files/HscLine.hsc:3:5" "$work/error" > /dev/null

    # Without a cpphs in libexec the compiler uses the one in the PATH.
    mv "$inst/libexec/cpphs" "$inst/path/cpphs"
    "$inst/bin/mhs" "$@" "$inst/input files/CppComma.hs" "-o$work/result.comb"
    "$root/bin/mhseval" +RTS "-r$work/result.comb" -RTS > "$work/result"
    echo 17 | diff - "$work/result"
done
echo 'Preprocessor path tests passed'
