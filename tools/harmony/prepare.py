#!/usr/bin/env python3
"""Stage a standalone Mezzano Harmony installer. Never modify the source checkouts."""
import argparse
import hashlib
from pathlib import Path
import shutil
import subprocess
import tarfile
import tempfile
import urllib.request

HERE = Path(__file__).resolve().parent
RELEASES = {
    "atomics": "04203c47ff34e98944931a587a3b6da73a604dbae7a77b141a89c1711224384a",
    "cffi": "c4935fbb8ed96a062e9f2315f6566b53d3ec90a1d00c001cac908d242a8d84e6",
    "cl-mixed": "9ec09440ea4614291ac56b934550180dc79875b1d57442a61e20839d10f1f6c1",
    "harmony": "1834f5d098d2c8903f6a4cfddd424af78eb6176165d6d6f5a1df389f29759900",
    "documentation-utils": "a2318cd2da66a7761f5ac389955563d127d70366491bd3e3f26413d1f8503ad8",
    "trivial-indent": "3f1e99a46fbb00dad37bb5f34ce5057901c1ceaf8f224dcfdfe9cebe136d3961",
    "stealth-mixin": "40d5ce12b9716ab6239c25bf6bc7eff68705eba3de7a70800add96f113c71404",
    "text-draw": "e0da115971f86e1a66c50bb5d89f790de051d4aa1d0616cce2ad5382fe00ab8e",
    "yason": "b086540d23e97d9898e3b0bb56b339d1ea55eef04d8407bc7db0a31b50aa5f5b",
}
XMP_SHA256 = "0871421a5ac54e7eefe4a5afc89f6411f6382aa7bbff8b916a9f243abe77e85f"
MAD_SHA256 = "e32320a010e3cc00bfa66e0cde523a969313cddfd81e07ec4e3ef06d10ad3fe0"


def unpack(url, digest, cache, work):
    name = url.rsplit("/", 1)[1]
    archive = cache / name
    if not archive.is_file():
        archive = work / name
        print("Downloading", url, flush=True)
        with urllib.request.urlopen(url, timeout=90) as response, archive.open("wb") as out:
            shutil.copyfileobj(response, out)
    if hashlib.sha256(archive.read_bytes()).hexdigest() != digest:
        raise ValueError(f"Checksum mismatch for {archive}")
    with tarfile.open(archive) as source:
        source.extractall(work, filter="data")


def build(args, work):
    deps = work / "stage" / "deps"
    deps.mkdir(parents=True)
    for project, digest in RELEASES.items():
        date = ("2021-10-20" if project == "stealth-mixin"
                else "2025-06-22" if project == "yason"
                else "2026-01-01")
        directory = f"{project}-{date.replace('-', '')}-git"
        unpack(f"https://beta.quicklisp.org/archive/{project}/{date}/{directory}.tgz",
               digest, args.archives, work)
        shutil.copytree(work / directory, deps / directory,
                        ignore=shutil.ignore_patterns("lib", "static", "docs", ".git"))
    unpack("https://codeload.github.com/libxmp/libxmp/tar.gz/refs/tags/libxmp-4.6.3",
           XMP_SHA256, args.archives, work)
    unpack("https://codeberg.org/tenacityteam/libmad/archive/0.16.5.tar.gz",
           MAD_SHA256, args.archives, work)
    subprocess.run(["patch", "--batch", "-p1", "-i", HERE / "dependencies.patch"],
                   cwd=deps, check=True)
    shutil.copy(HERE / "cffi-mezzano.lisp", deps / "cffi-20260101-git/src")
    shutil.copy(HERE / "wasm-buffers.lisp", deps / "cl-mixed-20260101-git")
    shutil.copy(HERE / "setup.lisp", deps)
    shutil.copy(HERE / "smoke.lisp", deps)
    shutil.copy(HERE / "install.lisp", deps.parent)
    shutil.copytree(HERE.parent.parent / "applications/music", deps / "mezzano-music",
                    ignore=shutil.ignore_patterns("*.llf"))
    translator = work / "translator"
    shutil.copytree(args.wasm2cl / "src", translator / "src")
    for filename in ("Cargo.lock", "Cargo.toml"):
        shutil.copy(args.wasm2cl / filename, translator)
    subprocess.run(["patch", "--batch", "-p1", "-i", HERE / "wasm2cl-if.patch"],
                   cwd=translator, check=True)
    subprocess.run(["cargo", "build", "--release", "--locked"], cwd=translator, check=True)
    subprocess.run(["bash", HERE / "build-audio.sh", work / "cl-mixed-20260101-git/lib",
                    work / "libxmp-libxmp-4.6.3", work / "libmad",
                    translator / "target/release/wasm2cl"],
                   cwd=work, check=True)
    shutil.move(work / "mezzano-audio-wasm", deps)
    shutil.copy(work / "libxmp-libxmp-4.6.3/README", deps.parent / "libxmp-README")
    shutil.copy(work / "libxmp-libxmp-4.6.3/docs/COPYING", deps.parent / "libxmp-COPYING")
    shutil.copy(work / "libmad/COPYING", deps.parent / "libmad-COPYING")
    shutil.copy(work / "libmad/COPYRIGHT", deps.parent / "libmad-COPYRIGHT")
    shutil.copy(work / "cl-mixed-20260101-git/lib/LICENSE", deps.parent / "libmixed-LICENSE")
    shutil.copytree(deps.parent, args.destination)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("destination", type=Path, help="new directory visible to the Mezzano file server")
    parser.add_argument("--wasm2cl", type=Path, required=True, help="wasm2cl source checkout")
    parser.add_argument("--archives", type=Path,
                        default=Path.home() / "quicklisp/dists/quicklisp/archives")
    options = parser.parse_args()
    if options.destination.exists():
        parser.error("Choose a new destination directory")
    with tempfile.TemporaryDirectory(prefix="mezzano-harmony-") as tmp:
        build(options, Path(tmp))
    print("Installer staged in", options.destination)
