#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT="$(git -C "$SCRIPT_DIR" rev-parse --show-toplevel)"
cd "$ROOT"

if [[ -n "${NIX_CONFIG:-}" ]]; then
  NIX_CONFIG+=$'\n'
fi
NIX_CONFIG+='extra-experimental-features = nix-command flakes'
export NIX_CONFIG

JAZZ_CABAL_JOBS="${JAZZ_CABAL_JOBS-1}"
JAZZ_NIX_JOBS="${JAZZ_NIX_JOBS-1}"
JAZZ_NIX_CORES="${JAZZ_NIX_CORES-1}"
for variable_name in JAZZ_CABAL_JOBS JAZZ_NIX_JOBS JAZZ_NIX_CORES; do
  value="${!variable_name}"
  case "$value" in
    "" | 0 | *[!0-9]*)
      printf 'FAIL: %s must be a positive integer\n' "$variable_name" >&2
      exit 2
      ;;
  esac
done
export JAZZ_CABAL_JOBS JAZZ_NIX_JOBS JAZZ_NIX_CORES

: "${JAZZ_RELEASE_VERSION:?JAZZ_RELEASE_VERSION is required}"
if [[ ! "$JAZZ_RELEASE_VERSION" =~ ^0\.[0-9]+\.[0-9]+-alpha\.[0-9]+$ ]]; then
  printf 'FAIL: JAZZ_RELEASE_VERSION must match 0.<minor>.<patch>-alpha.<n>\n' >&2
  exit 1
fi

JAZZ_ARTIFACT_ROOT="${JAZZ_ARTIFACT_ROOT:-artifacts/release-candidate/$JAZZ_RELEASE_VERSION/extended}"
JAZZ_BENCHMARK_LABEL="${JAZZ_BENCHMARK_LABEL:-release-candidate}"
JAZZ_RELEASE_OUTPUT_ROOT="${JAZZ_RELEASE_OUTPUT_ROOT:-artifacts/release/$JAZZ_RELEASE_VERSION}"
JAZZ_RELEASE_SDIST_ROOT="${JAZZ_RELEASE_SDIST_ROOT:-dist-newstyle/sdist}"
JAZZ_NIX_RESULT="${JAZZ_NIX_RESULT:-result}"
export JAZZ_ARTIFACT_ROOT JAZZ_BENCHMARK_LABEL JAZZ_RELEASE_OUTPUT_ROOT

python3 - "$JAZZ_ARTIFACT_ROOT" "$JAZZ_RELEASE_OUTPUT_ROOT" <<'PY'
import os
import sys

evidence_root, release_root = (os.path.realpath(path) for path in sys.argv[1:])
common = os.path.commonpath((evidence_root, release_root))
if evidence_root == release_root or common in (evidence_root, release_root):
    raise SystemExit("release evidence root must be fresh and outside the final release directory")
PY

require_path() {
  local path="$1"
  if [[ ! -e "$path" ]]; then
    printf 'FAIL: release prerequisite output is missing: %s\n' "$path" >&2
    exit 1
  fi
}

pnpm --dir website install --frozen-lockfile
bash scripts/check-docs.sh
find docs website -type f -name .DS_Store -delete
pnpm --dir website run clear
pnpm --dir website run build
bash scripts/check-website.sh

JAZZ_MAIN_PHASE=all bash scripts/ci/main-functional.sh
bash scripts/ci/extended.sh

cabal sdist all --output-directory="$JAZZ_RELEASE_SDIST_ROOT"
nix build .#jazz \
  --out-link "$JAZZ_NIX_RESULT" \
  --max-jobs "$JAZZ_NIX_JOBS" \
  --cores "$JAZZ_NIX_CORES"

require_path website/build/index.html
require_path "$JAZZ_RELEASE_SDIST_ROOT"
require_path "$JAZZ_NIX_RESULT"
python3 scripts/release/verify-artifacts.py --evidence-directory \
  "$JAZZ_ARTIFACT_ROOT" "$JAZZ_BENCHMARK_LABEL"

shopt -s nullglob
sdist_archives=("$JAZZ_RELEASE_SDIST_ROOT"/*.tar.gz)
if (( ${#sdist_archives[@]} != 1 )); then
  printf 'FAIL: cabal sdist did not produce exactly one source archive\n' >&2
  exit 1
fi

printf 'Release candidate %s passed all prerequisite checks.\n' "$JAZZ_RELEASE_VERSION"
