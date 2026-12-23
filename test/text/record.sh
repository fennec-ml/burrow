#!/bin/sh
# Asks a real mongod for the words and the searches in the *.txt files here, and writes its answers below them. Needs mongod and mongosh.
set -eu
cd "$(dirname "$0")"
dir=$(mktemp -d)
port=${PORT:-28762}
mongod --dbpath "$dir" --port "$port" --bind_ip 127.0.0.1 --logpath "$dir/log" &
pid=$!
trap 'kill $pid; wait $pid || true; rm -r "$dir"' EXIT
mongosh --quiet "mongodb://127.0.0.1:$port" "${1:-record.js}"
