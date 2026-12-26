#!/bin/sh
# Builds libmongoc as static libraries, once per machine and version of this script, and prints where it is installed.
#
# From source, so that a program depends on nothing that is not on every machine, and with the TLS of the system (Secure Transport
# on macOS, OpenSSL on Linux), so that it trusts the certificates that the system trusts. Without snappy and zstd, which would be
# two more libraries: servers know zlib too, and what one of the two does not know is not used. Kerberos would need a library as well.
# Without counters, which every program would leave behind as a file in /dev/shm.
set -eu

version=2.6.1
sha256=3bf874a0c3070c5fb2790182cf556404244f51f77290f936618ac18cd99383b0
name=mongo-c-driver-$version.tar.gz

os=$(uname -s)
case $os in
  Darwin) ssl=DARWIN join=-Wl,-keep_private_externs ;;
  *) ssl=OPENSSL join= ;;
esac
libc=$os
if ldd --version 2>&1 | grep -qi musl; then libc=musl; fi

checksum() { if command -v sha256sum >/dev/null; then sha256sum "$1"; else shasum -a 256 "$1"; fi | cut -d' ' -f1; }

# opam builds in a sandbox that may not write to the home directory
cache=${BURROW_MONGOC_CACHE:-${XDG_CACHE_HOME:-$HOME/.cache}/burrow-mongoc}
mkdir -p "$cache" 2>/dev/null && [ -w "$cache" ] || cache=$PWD/libmongoc
prefix=$cache/$version-$libc-$(uname -m)-$(checksum "$0" | cut -c1-8)
done_=$prefix/.done

if [ -f "$done_" ]; then echo "$prefix"; exit 0; fi

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

# opam has fetched it already, as it does for every package
tarball=
dir=$PWD
while [ "$dir" != / ]; do
  if [ -f "$dir/$name" ]; then tarball=$dir/$name; break; fi
  dir=$(dirname "$dir")
done
if [ -z "$tarball" ]; then
  tarball=$work/$name
  curl -fsSL "https://github.com/mongodb/mongo-c-driver/releases/download/$version/$name" -o "$tarball"
fi
if [ "$(checksum "$tarball")" != $sha256 ]; then echo "$tarball is not the $name it should be" >&2; exit 1; fi

mkdir "$work/src"
tar xzf "$tarball" -C "$work/src" --strip-components=1

cmake -S "$work/src" -B "$work/build" -G "Unix Makefiles" \
  -DCMAKE_BUILD_TYPE=Release -DCMAKE_INSTALL_PREFIX="$prefix" -DCMAKE_INSTALL_LIBDIR=lib \
  -DENABLE_STATIC=ON -DENABLE_SHARED=OFF -DENABLE_PIC=ON -DENABLE_SSL=$ssl -DENABLE_SRV=ON -DENABLE_ZLIB=BUNDLED \
  -DENABLE_SASL=OFF -DENABLE_SNAPPY=OFF -DENABLE_ZSTD=OFF -DENABLE_CLIENT_SIDE_ENCRYPTION=OFF -DENABLE_MONGODB_AWS_AUTH=ON -DENABLE_SHM_COUNTERS=OFF \
  -DENABLE_TESTS=OFF -DENABLE_EXAMPLES=OFF -DENABLE_MAN_PAGES=OFF -DENABLE_HTML_DOCS=OFF -DENABLE_UNINSTALL=OFF >&2
cmake --build "$work/build" --parallel "$(getconf _NPROCESSORS_ONLN)" >&2
cmake --install "$work/build" >&2

# Both libraries as one object, which the package takes along into its own: where opam builds, this folder is gone once it is installed.
mkdir "$work/bson" "$work/mongoc"
cd "$work/bson" && ar x "$prefix/lib/libbson2.a" && rm common-oid.c.o # the other one has it too
cd "$work/mongoc" && ar x "$prefix/lib/libmongoc2.a"
cc -r -nostdlib $join "$work"/bson/*.o "$work"/mongoc/*.o -o "$prefix/libmongoc.o"
cp "$work/src/COPYING" "$prefix/LICENSE"
cp "$work/src/THIRD_PARTY_NOTICES" "$prefix/NOTICES"

touch "$done_"
echo "$prefix"
