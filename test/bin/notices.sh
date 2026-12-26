#!/bin/sh
# Names every package that is linked into the program and that its notices do not name: notices.sh burrow.opam NOTICES
set -eu
# ppxlib is only there while a program is compiled
needed=$(sed -nE 's/^  "([^"]+)" \{>= "[^"]+"\}$/\1/p' "$1" | grep -vxE 'dune|ocaml|ppxlib')
missing=
for package in $(ocamlfind query -recursive -format '%p' $needed | sed 's/\..*//' | sort -u); do
  case $package in seq | threads | unix | runtime_events) continue ;; esac # OCaml's own
  grep -qE "(^|[:,] )$package(,| |\$)" "$2" || missing="$missing $package"
done
if [ -n "$missing" ]; then echo "bin/NOTICES has to name these, and their licenses:$missing" >&2; exit 1; fi
