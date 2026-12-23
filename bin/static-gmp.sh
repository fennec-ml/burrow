# prints how to link the archive of gmp instead of its shared library, which other Macs do not have
for lib in "$(pkg-config --variable=libdir gmp 2>/dev/null)" "$(brew --prefix gmp 2>/dev/null)/lib" /opt/homebrew/lib /usr/local/lib /opt/local/lib; do
  if [ -f "$lib/libgmp.a" ]; then
    echo "(-ccopt $lib/libgmp.a -ccopt -Wl,-dead_strip_dylibs)"
    exit
  fi
done
echo "there is no libgmp.a" >&2
exit 1
