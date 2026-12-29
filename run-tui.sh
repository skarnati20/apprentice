#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

if ! command -v sbcl >/dev/null 2>&1; then
  echo "Error: sbcl not found in PATH." >&2
  exit 1
fi

export TERM="${TERM:-xterm-256color}"
export APPRENTICE_DIR="$SCRIPT_DIR"

OLD_STTY=""
if [ -t 0 ]; then
  OLD_STTY="$(stty -g 2>/dev/null || true)"
fi

cleanup() {
  if [ -n "$OLD_STTY" ]; then
    stty "$OLD_STTY" 2>/dev/null || true
  fi
  if [ -t 1 ]; then
    tput cnorm 2>/dev/null || true
  fi
}
trap cleanup EXIT

sbcl --noinform --non-interactive \
  --eval '(asdf:load-asd (merge-pathnames "apprentice.asd" (uiop:ensure-directory-pathname (uiop:getenv "APPRENTICE_DIR"))))' \
  --eval '(ql:quickload :apprentice :silent t)' \
  --eval '(apprentice:start-tui)'
