#!/bin/sh
# Asks a real mongod every question in the *.txt files here and writes its answer below it. Needs mongod and mongosh.
#
#   ./record.sh              all topics
#   ./record.sh find expr    only these
set -eu
cd "$(dirname "$0")"
dir=$(mktemp -d)
port=${PORT:-28761}
mongod --dbpath "$dir" --port "$port" --bind_ip 127.0.0.1 --replSet alone --logpath "$dir/log" &
pid=$!
trap 'kill $pid; wait $pid || true; rm -r "$dir"' EXIT
TOPICS="$*" mongosh --quiet --retryWrites=false "mongodb://127.0.0.1:$port/?directConnection=true&serverSelectionTimeoutMS=60000" --eval "const host = '127.0.0.1:$port'" record.js
