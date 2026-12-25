#!/usr/bin/env bash
# check.sh — run the statements of the SurrealDB store in a real SurrealDB engine:  bash tools/surreal/check.sh
# needs node and npm (the engine is the native addon of @surrealdb/node, installed here) and the .NET SDK.
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "$HERE"
[ -d node_modules/surrealdb ] || npm install --no-audit --no-fund
PORT="${PORT:-8123}"
SURREAL_TOKEN=check-token node shim.mjs "$PORT" > shim.log 2>&1 &
SHIM=$!
trap 'kill $SHIM 2>/dev/null || true' EXIT
for _ in $(seq 1 50); do grep -q "surreal shim on" shim.log 2>/dev/null && break; sleep 0.2; done
SURREAL_URL="http://127.0.0.1:$PORT" dotnet run --project Check -c Release --nologo -v q
