#!/bin/sh
# Builds libmongoc as static libraries, once per version and machine, and prints where it is installed.
#
# From source, so that a program depends on nothing that is not on every machine, and with the TLS of the system (Secure Transport
# on macOS, OpenSSL on Linux), so that it trusts the certificates that the system trusts.
set -eu

version=2.3.0
sha256=0ef2c33345482d444ef766ebf3f066b4596bd6867a24ab6889b76dd51cb23878
name=mongo-c-driver-$version.tar.gz

os=$(uname -s)
case $os in
  Darwin) ssl=DARWIN ;;
  *) ssl=OPENSSL ;;
esac
libc=$os
if ldd --version 2>&1 | grep -qi musl; then libc=musl; fi

# opam builds in a sandbox that may not write to the home directory
cache=${BURROW_MONGOC_CACHE:-${XDG_CACHE_HOME:-$HOME/.cache}/burrow-mongoc}
mkdir -p "$cache" 2>/dev/null && [ -w "$cache" ] || cache=$PWD/libmongoc
prefix=$cache/$version-$libc-$(uname -m)
done_=$prefix/.done

if [ -f "$done_" ]; then echo "$prefix"; exit 0; fi

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

checksum() { if command -v sha256sum >/dev/null; then sha256sum "$1"; else shasum -a 256 "$1"; fi | cut -d' ' -f1; }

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
  -DENABLE_SASL=OFF -DENABLE_SNAPPY=OFF -DENABLE_ZSTD=OFF -DENABLE_CLIENT_SIDE_ENCRYPTION=OFF -DENABLE_MONGODB_AWS_AUTH=OFF \
  -DENABLE_TESTS=OFF -DENABLE_EXAMPLES=OFF -DENABLE_MAN_PAGES=OFF -DENABLE_HTML_DOCS=OFF -DENABLE_UNINSTALL=OFF >&2
cmake --build "$work/build" --parallel "$(getconf _NPROCESSORS_ONLN)" >&2
cmake --install "$work/build" >&2

touch "$done_"
echo "$prefix"
