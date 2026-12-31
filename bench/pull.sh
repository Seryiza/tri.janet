#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
export JANET_PATH="$PWD/jpm_tree/lib"
work=$(mktemp -d)
trap 'rm -r -- "$work"' EXIT
mkdir "$work/baseline"
git archive d67d94b tri | tar -xC "$work/baseline"
ln -s "$PWD/tri" "$PWD/bench" "$work/"
cd "$work"
janet -w strict -e '(import ./baseline/tri :as old)
(import ./bench/pull :as bench)
(bench/compare-reads old/run old/scan)'
