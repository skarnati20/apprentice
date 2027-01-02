#!/usr/bin/env bash

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "${SCRIPT_DIR}/.." && pwd)"
cd "${REPO_ROOT}"

# Find Quicklisp in common locations (~/.quicklisp or ~/quicklisp)
QL_SETUP=""
for candidate in "${HOME}/.quicklisp/setup.lisp" "${HOME}/quicklisp/setup.lisp"; do
  if [ -f "${candidate}" ]; then
    QL_SETUP="${candidate}"
    break
  fi
done

# If Quicklisp is not present, bootstrap it into ~/quicklisp
if [ -z "${QL_SETUP}" ]; then
  echo "==> Quicklisp not found. Installing Quicklisp..."
  TMP_QL="$(mktemp -d)"
  curl -sSL "https://beta.quicklisp.org/quicklisp.lisp" -o "${TMP_QL}/quicklisp.lisp"
  sbcl --noinform --non-interactive \
       --load "${TMP_QL}/quicklisp.lisp" \
       --eval '(quicklisp-quickstart:install :path "~/quicklisp/")'
  rm -rf "${TMP_QL}"
  QL_SETUP="${HOME}/quicklisp/setup.lisp"
fi

echo "==> Using Quicklisp at: ${QL_SETUP}"
QL_DIR="$(dirname "${QL_SETUP}")"
QL_LOCAL="${QL_DIR}/local-projects/apprentice"

mkdir -p "${QL_DIR}/local-projects"
if [ ! -e "${QL_LOCAL}" ]; then
  ln -sf "${REPO_ROOT}" "${QL_LOCAL}"
fi

rm -f "${REPO_ROOT}/bin/apprentice"

echo "==> Building apprentice with Deploy..."
sbcl --noinform --non-interactive \
     --load "${QL_SETUP}" \
     --eval '(ql:quickload :deploy)' \
     --eval '(asdf:load-asd (truename "apprentice.asd"))' \
     --eval '(ql:quickload :apprentice/bin)' \
     --eval '(asdf:operate :deploy-console-op :apprentice/bin :force t)'

if [ ! -f "${REPO_ROOT}/bin/apprentice" ]; then
  echo "Error: bin/apprentice was not generated!" >&2
  exit 1
fi

chmod +x "${REPO_ROOT}/bin/apprentice"

# Determine version
if [ -n "${APP_VERSION:-}" ]; then
  VERSION="${APP_VERSION}"
elif [ -n "${GITHUB_REF_NAME:-}" ]; then
  VERSION="${GITHUB_REF_NAME}"
elif git describe --tags --exact-match >/dev/null 2>&1; then
  VERSION="$(git describe --tags --exact-match)"
else
  COMMIT="$(git rev-parse --short HEAD 2>/dev/null || echo "")"
  if [ -n "${COMMIT}" ]; then
    VERSION="dev-${COMMIT}"
  else
    VERSION="dev"
  fi
fi

OS_NAME="$(uname -s | tr '[:upper:]' '[:lower:]')"
ARCH_NAME="$(uname -m)"
PACKAGE_NAME="apprentice-${VERSION}-${OS_NAME}-${ARCH_NAME}.tar.gz"

tar -czf "${PACKAGE_NAME}" -C "${REPO_ROOT}" bin/
echo "==> Created release archive: ${PACKAGE_NAME}"
