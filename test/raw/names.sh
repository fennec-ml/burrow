#!/bin/sh
# names.sh <archive>…: whether all that they give to a program has a name that says whose it is. The program can have functions in C
# of its own. What test/sanitized.sh adds is no name of ours.

others=$(nm -g "$@" | awk '$2 ~ /^[A-TV-Z]$/ && $3 !~ /^_?((burrow|mdb|_odr_asan\.burrow)_|___asan_)/ { print $3 }')
[ -z "$others" ] || { echo "without burrow_ before it (see lib/raw/names.h):" $others; exit 1; }
