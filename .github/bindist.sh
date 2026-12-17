#!/bin/sh
# Make a binary distribution of MicroHs, and test it.  Used by workflows/bindist.yml.
#   sh .github/bindist.sh PLATFORM [TAG]
# Run it in the top directory after 'make install'.
# The distribution is a tarball of the contents of the install directory,
# $MCABAL (default ~/.mcabal), called dist/mhs-VERSION-PLATFORM.tar.gz,
# with its sha256 next to it.  If TAG is given, it must be vVERSION.
# The test removes $MCABAL, unpacks the tarball in bindist-test/inst, and
# compiles and runs Example.hs in bindist-test/work, unless $NOCOMPILE is set.
# Then it checks that mhs-lsp reports a type error in a small module.
set -eu

platform="$1"
tag="${2:-}"
mcabal="${MCABAL:-$HOME/.mcabal}"

version=$("$mcabal/bin/mhs" --numeric-version | tr -d '\r')
if [ -n "$tag" ] && [ "$tag" != "v$version" ]; then
  echo "Tag $tag does not match mhs version $version"
  exit 1
fi
name="mhs-$version-$platform"

mkdir -p dist
tar -C "$mcabal" -czf "dist/$name.tar.gz" .
(
  cd dist
  if command -v sha256sum > /dev/null; then
    sha256sum "$name.tar.gz"
  elif command -v shasum > /dev/null; then
    shasum -a 256 "$name.tar.gz"
  else
    printf '%s  %s\n' "$(sha256 -q "$name.tar.gz")" "$name.tar.gz"
  fi > "$name.tar.gz.sha256"
  cat "$name.tar.gz.sha256"
)

# Check that the unpacked distribution works somewhere else than in $MCABAL.
rm -rf "$mcabal" bindist-test
mkdir -p bindist-test/inst bindist-test/work
tar -C bindist-test/inst -xzf "dist/$name.tar.gz"
cp Example.hs bindist-test/work
if [ -z "${NOCOMPILE:-}" ]; then
  cd bindist-test/work
  ../inst/bin/mhs Example -oEx
  ./Ex
  # An LSP session: the messages are ASCII, so the length in characters is the Content-Length.
  lsp() { printf 'Content-Length: %d\r\n\r\n%s' "${#1}" "$1"; }
  {
    lsp '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}'
    lsp '{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"file://'"$PWD"'/Lsp.hs","languageId":"haskell","version":1,"text":"main :: IO ()\nmain = putStrLn True\n"}}}'
    lsp '{"jsonrpc":"2.0","id":2,"method":"shutdown"}'
    lsp '{"jsonrpc":"2.0","method":"exit"}'
  } | ../inst/bin/mhs-lsp > lsp.out
  grep -q 'type mismatch' lsp.out
fi
