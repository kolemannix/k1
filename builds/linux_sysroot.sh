#!/bin/bash
# Runs inside the manylinux image; see `just linux-sysroot`. Copies what a Linux
# link and a C compile against this image's glibc need into $1, at the image's own paths
set -euo pipefail

DST=$1
GCC=$(dirname "$(gcc -print-libgcc-file-name)")

rm -rf "$DST"
mkdir -p "$DST/lib64" "$DST/usr/lib64" "$DST/usr/lib/gcc"

# === shared objects programs load at run time; the linker reads their symbols ===
for f in ld-linux-x86-64.so.2 libc.so.6 libm.so.6 libmvec.so.1 libgcc_s.so.1; do
  cp -L "/lib64/$f" "$DST/lib64/"
done

# === start files, linker scripts and the archives glibc keeps for -lpthread and friends ===
for f in Scrt1.o crti.o crtn.o libc.so libm.so libc_nonshared.a libpthread.a libdl.a librt.a libutil.a; do
  cp -L "/usr/lib64/$f" "$DST/usr/lib64/"
done

# === gcc's side: init/fini frames, compiler builtins, the unwinder, static C++ ===
for f in crtbeginS.o crtendS.o libgcc.a libgcc_s.so libstdc++.a; do
  cp -L "$GCC/$f" "$DST/usr/lib/gcc/"
done

# === libc and kernel headers ===
rpm -ql glibc-headers glibc-devel kernel-headers | while read -r f; do
  case "$f" in
    /usr/include/*) if [ -f "$f" ]; then mkdir -p "$DST$(dirname "$f")" && cp "$f" "$DST$f"; fi ;;
  esac
done

# === what the copies are and the terms they ship under ===
rpm -q glibc glibc-devel glibc-headers kernel-headers libgcc libstdc++-devel > "$DST/packages"
for pkg in glibc libgcc; do
  mkdir -p "$DST/licenses/$pkg"
  rpm -qL "$pkg" | xargs cp -t "$DST/licenses/$pkg"
done

ldd --version | awk 'NR == 1 {print $NF}' > "$DST/glibc-version"
