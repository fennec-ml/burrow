# The text of a script as C has it. Letter by letter, for what gsub makes of a backslash is not the same in each awk.

/^ *\/\// { next }
{
  sub(/^ +/, "")
  line = ""
  for (i = 1; i <= length($0); i++) {
    letter = substr($0, i, 1)
    line = line (letter == "\\" || letter == "\"" ? "\\" letter : letter)
  }
  print "\"" line "\\n\""
}
