#!/bin/sh
# Make the ghcup metadata entry for the MicroHs binary distributions of a release.
# Used by workflows/bindist.yml.
#   sh .github/ghcup-entry.sh VERSION URL DIR > entry.yaml
# URL is where the tarballs are downloaded from, and DIR has their .sha256
# files, as made by .github/bindist.sh.
# The entry is for the ghcupDownloads of the 3rdparty channel of ghcup,
# ghcup-3rdparty-*.yaml in https://github.com/haskell/ghcup-metadata.
set -eu

version="$1"
url="$2"
dir="$3"
changelog=$(echo "$url" | sed 's|/releases/download/|/releases/tag/|')

cat <<EOF
ghcupDownloads:
  mhs:
    toolDetails:
      toolHomepage: "https://github.com/augustss/MicroHs"
      toolRepository: "https://github.com/augustss/MicroHs"
      toolDescription: "MicroHs, a small compiler for Haskell"
      toolAuthor: "Lennart Augustsson"
      toolLicense: "Apache-2.0"
    toolVersions:
      $version:
        viTags:
          - Latest
          - Recommended
        viReleaseDay: '$(date -u +%Y-%m-%d)'
        viChangeLog: $changelog
        viPostInstall: |
          MicroHs compiles via C, so it needs a C compiler:
          cc on Linux, macOS, and FreeBSD, and MSVC's cl in the PATH on Windows.
        viArch:
EOF

# The install spec, with the anchor $2, for executables with suffix $1.
spec() {
  echo "                dlInstallSpec: &$2"
  echo "                  exeRules:"
  echo "                    # mhs runs libexec/cpphs, next to its bin directory, so it is not linked"
  echo "                    - installPattern: [\"bin/*\", \"libexec/*\"]"
  echo "                  dataRules:"
  echo "                    - installPattern: [\"mhs-*/**\"]"
  echo "                  exeSymLinked:"
  for b in mhs mcabal mhs-lsp; do
    echo "                    - linkName: \"$b-\${PKGVER}$1\""
    echo "                      pVPMajorLinks: false"
    echo "                      setName: \"$b$1\""
    echo "                      target: \"bin/$b$1\""
  done
  echo "                  # mhs uses the precompiled eval.o only when it is not older than eval.c"
  echo "                  preserveMtimes: true"
}

# ghcup architectures and platforms, and the corresponding parts of the
# names of the tarballs.
used=0
unix_spec=
windows_spec=
for arch in A_64 A_32 A_ARM64; do
  case $arch in
    A_64)    cpu=x86_64;;
    A_32)    cpu=i386;;
    A_ARM64) cpu=aarch64;;
  esac
  first=1
  for platform in Linux_UnknownLinux Linux_Alpine Darwin FreeBSD Windows; do
    case $platform in
      Linux_UnknownLinux) os=linux;;
      Linux_Alpine)       os=linux-musl;;
      Darwin)             os=darwin;;
      FreeBSD)            os=freebsd;;
      Windows)            os=windows;;
    esac
    file="mhs-$version-$cpu-$os.tar.gz"
    [ -f "$dir/$file.sha256" ] || continue
    used=$((used + 1))
    if [ $first = 1 ]; then
      echo "          $arch:"
      first=0
    fi
    echo "            $platform:"
    echo "              unknown_versioning:"
    echo "                dlUri: $url/$file"
    echo "                dlHash: $(cut -d' ' -f1 < "$dir/$file.sha256")"
    if [ $platform = Windows ]; then
      if [ -n "$windows_spec" ]; then
        echo "                dlInstallSpec: *mhs-windows-install-spec"
      else
        spec .exe mhs-windows-install-spec
        windows_spec=1
      fi
    else
      if [ -n "$unix_spec" ]; then
        echo "                dlInstallSpec: *mhs-unix-install-spec"
      else
        spec "" mhs-unix-install-spec
        unix_spec=1
      fi
    fi
  done
done

# Every tarball should be in the entry.
total=$(ls "$dir"/*.sha256 | wc -l | tr -d ' ')
if [ "$used" -ne "$total" ]; then
  echo "ghcup-entry.sh: $total tarballs in $dir, but only $used have a ghcup platform" >&2
  exit 1
fi
