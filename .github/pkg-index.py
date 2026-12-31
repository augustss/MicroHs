#!/usr/bin/env python3
"""Generate index.json and index.txt for a directory of MicroHs .pkg files.

Usage:
  python3 .github/pkg-index.py <mhs-exe> <pkg-dir> [<install-pkg-dir>]

If <install-pkg-dir> is given (defaults to <pkg-dir>), sidecar directories
(<pkg-id>/include, cbits, jsbits, data) are checked there to detect packages
that require extra files not carried in the .pkg file.
"""

import hashlib
import json
import os
import subprocess
import sys


def has_sidecar_files(install_pkg_dir, pkg_id):
    pkg_subdir = os.path.join(install_pkg_dir, pkg_id)
    for sub in ("include", "cbits", "jsbits", "data"):
        d = os.path.join(pkg_subdir, sub)
        if os.path.isdir(d) and any(os.scandir(d)):
            return True
    return False


def inspect_pkg(mhs_exe, pkg_path, install_pkg_dir):
    out = subprocess.check_output([mhs_exe, "-L" + pkg_path], text=True)
    fname = os.path.basename(pkg_path)
    pkg_id = fname[:-len(".pkg")] if fname.endswith(".pkg") else fname
    meta = {
        "file": fname,
        "name": "",
        "version": "",
        "compiler": "",
        "size": os.path.getsize(pkg_path),
        "sha256": sha256_file(pkg_path),
        "depends": [],
        "linkerOpts": [],
        "exposedModules": [],
        "hasC": False,
    }
    section = None
    for raw in out.splitlines():
        line = raw.rstrip("\r\n")
        if line.startswith("name: "):
            meta["name"] = line[len("name: "):].strip()
            section = None
        elif line.startswith("version: "):
            meta["version"] = line[len("version: "):].strip()
            section = None
        elif line.startswith("compiler: "):
            meta["compiler"] = line[len("compiler: "):].strip()
            section = None
        elif line.startswith("depends:"):
            rest = line[len("depends:"):].strip()
            meta["depends"] = rest.split() if rest else []
            section = None
        elif line.startswith("linker opts:"):
            rest = line[len("linker opts:"):].strip()
            meta["linkerOpts"] = rest.split() if rest else []
            section = None
        elif line == "exposed-modules:":
            section = "exposed"
        elif line == "other-modules:":
            section = "other"
        elif section == "exposed" and line.startswith("  "):
            mod = line.strip()
            if mod:
                meta["exposedModules"].append(mod)
    # Linker options (pkgOptl) are carried inside the .pkg file itself; only
    # sidecar directories (include, cbits, jsbits, data) are missing from .pkg.
    meta["hasC"] = has_sidecar_files(install_pkg_dir, pkg_id)
    return meta


def sha256_file(path):
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(65536), b""):
            h.update(chunk)
    return h.hexdigest()


def main():
    if len(sys.argv) not in (3, 4):
        sys.exit("Usage: pkg-index.py <mhs-exe> <pkg-dir> [<install-pkg-dir>]")
    mhs_exe, pkg_dir = sys.argv[1], sys.argv[2]
    install_pkg_dir = sys.argv[3] if len(sys.argv) == 4 else pkg_dir

    pkg_files = sorted(f for f in os.listdir(pkg_dir) if f.endswith(".pkg"))
    if not pkg_files:
        sys.exit(f"No .pkg files found in {pkg_dir}")

    packages = [inspect_pkg(mhs_exe, os.path.join(pkg_dir, f), install_pkg_dir) for f in pkg_files]
    compiler = packages[0]["compiler"]

    index_json = os.path.join(pkg_dir, "index.json")
    with open(index_json, "w", encoding="utf-8") as f:
        json.dump(
            {
                "compiler": compiler,
                "packages": [
                    {
                        "file": p["file"],
                        "name": p["name"],
                        "version": p["version"],
                        "size": p["size"],
                        "sha256": p["sha256"],
                        "depends": p["depends"],
                        "linkerOpts": p["linkerOpts"],
                        "hasC": p["hasC"],
                        "exposedModules": p["exposedModules"],
                    }
                    for p in packages
                ],
            },
            f,
            indent=2,
        )
        f.write("\n")

    # Plain-text index: "<pkg-file> [+c] <dep1> <dep2> ..." per line (easy to parse in Haskell/sh).
    # "+c" marks packages that require sidecar files (include, cbits, jsbits, data) not carried in .pkg.
    index_txt = os.path.join(pkg_dir, "index.txt")
    with open(index_txt, "w", encoding="utf-8") as f:
        for p in packages:
            parts = [p["file"]] + (["+c"] if p["hasC"] else []) + p["depends"]
            f.write(" ".join(parts) + "\n")

    print(f"Indexed {len(packages)} packages for {compiler} in {pkg_dir}")


if __name__ == "__main__":
    main()
