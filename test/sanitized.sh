#!/bin/sh
# The tests once more, with each read, write and calculation of the C code checked while it runs: test/sanitized.sh [target ...]
# A compiler that adds the checks stands in front of the real one, in a build folder of its own.

set -eu
cd "$(dirname "$0")/.."
build=$PWD/_build/sanitized
mkdir -p "$build/bin"
for name in cc gcc clang; do
  real=$(command -v $name) || continue
  printf '#!/bin/sh\nexec %s "$@" -fsanitize=address,undefined -fno-sanitize=alignment -fno-omit-frame-pointer -g\n' "$real" > "$build/bin/$name"
  chmod +x "$build/bin/$name"
done
export PATH="$build/bin:$PATH" DUNE_CACHE=disabled HUNT_SLOWNESS="${HUNT_SLOWNESS:-20}"
# what OCaml still holds at its end is no leak; its fibers have stacks of their own, and so have its signals
export ASAN_OPTIONS=detect_leaks=0:detect_stack_use_after_return=0:use_sigaltstack=0 UBSAN_OPTIONS=print_stacktrace=1
[ $# -gt 0 ] || set -- @lib/runtest @test/raw/runtest @test/engine/runtest @test/db/runtest @test/durability/runtest
status=0
dune build --build-dir "$build/dune" "$@" > "$build/log" 2>&1 || status=$?
if grep -n "runtime error\|AddressSanitizer" -A 12 "$build/log"; then exit 1; fi
[ $status = 0 ] || cat "$build/log"
exit $status
