#!/usr/bin/env bash
# test.sh — the suites of the SaaS boilerplate under .NET.   bash build/test.sh
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
source "$ROOT/build/env.sh"
dotnet run --project "$ROOT/tests/Saas.Tests/Saas.Tests.fsproj" -c Release --nologo -v q
