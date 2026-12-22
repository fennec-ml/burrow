#!/bin/sh
# Records what a real mongod answers to cases.json. Run it after adding a case; needs mongod and mongosh.
set -eu
cd "$(dirname "$0")"
dir=$(mktemp -d)
port=${PORT:-28761}
mongod --dbpath "$dir" --port "$port" --bind_ip 127.0.0.1 --logpath "$dir/log" &
pid=$!
trap 'kill $pid; wait $pid || true; rm -r "$dir"' EXIT
mongosh --quiet --retryWrites=false "mongodb://127.0.0.1:$port" record.js
