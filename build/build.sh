#!/usr/bin/env bash
# build.sh — compile the SaaS demo to WebAssembly GC:  dist/SaasApp.wasm
#
#   bash build/build.sh [--out dist]
#
# The compiler is the .NET tool of .config/dotnet-tools.json (FSharp.Wasm.Cli, command `fsharp-wasm`), restored here; `wasm-tools` must be on the PATH.
# The page that runs the module: web/index.html (bash build/serve.sh; `npm install` once, for the glue of the runtime).
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
OUT="$ROOT/dist"
while [[ $# -gt 0 ]]; do
  case $1 in
    --out) mkdir -p "$2"; OUT="$(cd "$2" && pwd)"; shift 2 ;;
    *) echo "unknown argument: $1" >&2; exit 1 ;;
  esac
done
command -v wasm-tools >/dev/null || { echo "wasm-tools not found (cargo install wasm-tools)" >&2; exit 1; }

cd "$ROOT"
dotnet tool restore > /dev/null
mkdir -p "$OUT"
# the compiler wants the reference assemblies of the project references on disk
dotnet build src/Saas/Saas.fsproj -c Release --nologo -v q > /dev/null
${FW_WASM:-dotnet fsharp-wasm} src/Saas.Browser --outDir "$OUT" --noCache
wasm-tools validate "$OUT/SaasApp.wasm" --features all
echo "built: $OUT/SaasApp.wasm ($(wc -c < "$OUT/SaasApp.wasm") bytes)"
