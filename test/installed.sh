#!/bin/sh
# Three programs outside of this repository, with the package as it is installed and nothing left of their build: the first one of the README,
# one with a type of its own, and one for a MongoDB server. CI runs it, and it takes a minute or two.

set -eu
cd "$(dirname "$0")/.."
there=$(mktemp -d)
trap 'rm -rf "$there"' EXIT

# what stands first in the README between fences with this word
first() {
  awk -v fence="\`\`\`$1" '$0 == fence { on = 1; next } on && $0 == "```" { exit } on' README.md
}

mkdir "$there/source" "$there/shop" "$there/types" "$there/cluster"
echo '(lang dune 3.17)' | tee "$there/shop/dune-project" "$there/types/dune-project" > "$there/cluster/dune-project"
first dune > "$there/shop/dune"
first ocaml | sed "s|/tmp/shop|$there/data|" > "$there/shop/shop.ml"

# as from the archive of a release, with what is not committed yet
state=$(git stash create)
git archive "${state:-HEAD}" | tar xf - -C "$there/source"
cd "$there/source"
dune build --root . --profile release --workspace release.workspace @install
if grep -n hunt _build/default/META.burrow; then echo "whoever installs burrow would get hunt" >&2; exit 1; fi
dune install --root . --profile release --prefix "$there/prefix" --display quiet
rm -rf "$there/source"
# what a switch of opam knows by itself
export OCAMLPATH="$there/prefix/lib${OCAMLPATH:+:$OCAMLPATH}"
export CAML_LD_LIBRARY_PATH="$there/prefix/lib/stublibs${CAML_LD_LIBRARY_PATH:+:$CAML_LD_LIBRARY_PATH}"

cd "$there/shop"
dune exec --root . ./shop.exe

cd "$there/types"
echo '(executable (name types) (libraries burrow.sift) (preprocess (pps burrow.ppx)))' > dune
cat > types.ml <<'END'
open Burrow_core
open Burrow_sift

module Fox = struct
  type t = { id : string; name : string; [@non_empty] rank : int [@default 1] } [@@deriving collection ~name:"foxes"]
end

module Db = Typed.Make (Memory)

let () =
  let foxes = Db.open_ (fun _ -> Minimongo.create ()) Fox.collection in
  ignore (Db.insert foxes { id = ""; name = "Ada"; rank = 2 });
  print_endline (List.hd (Db.find foxes ~where:Fox.([%q rank > 1]) ())).name
END
[ "$(dune exec --root . ./types.exe)" = Ada ]

cd "$there/cluster"
echo '(executables (names cluster) (modes byte exe) (libraries burrow.db eio_main))' > dune
cat > cluster.ml <<'END'
let () =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let db = Burrow_db.connect ~sw "mongodb://127.0.0.1:1/shop?serverSelectionTimeoutMS=200" in
  print_endline (Burrow_db.insert (Burrow_db.collection db "orders") Burrow_core.Bson.(doc [ ("total", int 40) ]))
END
dune build --root . ./cluster.exe ./cluster.bc
for program in cluster.exe cluster.bc; do
  said=$("_build/default/$program" 2>&1) && status=0 || status=$?
  case $status$said in
    2*"No suitable servers"*) echo "$program looks for a server" ;;
    *) echo "$program ended with $status: $said" >&2; exit 1 ;;
  esac
done
