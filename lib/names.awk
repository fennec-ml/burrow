# names.awk [-v more="<name> …"] <header>…: makes a header that has every function these declare, and [more] that they do not, begin with burrow_.
#
# In a program there is one function for each name, whoever brings it. Beside another LMDB, whose files are not like ours, or another QuickJS, or a function
# of somebody's own that is called [box], one of the two would be called for both, and nobody would say so. test/bin/test_names.ml looks for what has got away.

function give(name) {
  if (name ~ /^burrow_|^__|^[A-Z_]+$/ || name in given) return
  given[name]
  print "#define " name " burrow_" name
}

BEGIN {
  n = split(more, names, " ")
  for (i = 1; i <= n; i++) give(names[i])
}

/^[A-Za-z]/ && !/^(typedef|static)/ {
  while (match($0, /[A-Za-z_][A-Za-z_0-9]*\(/)) { give(substr($0, RSTART, RLENGTH - 1)); $0 = substr($0, RSTART + RLENGTH) }
}
