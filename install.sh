#!/bin/sh
# Apprentice installer script
# Usage:
#   curl -LsSf https://raw.githubusercontent.com/skarnati20/apprentice/main/install.sh | sh
#   wget -qO- https://raw.githubusercontent.com/skarnati20/apprentice/main/install.sh | sh
#
# Environment variables:
#   APPRENTICE_VERSION        Specific release tag to install (e.g. v0.1.0)
#   APPRENTICE_INSTALL_DIR    Directory for the `apprentice` launcher (default: ~/.local/bin)
#   APPRENTICE_DATA_DIR       Directory for bundled binary and libraries (default: ~/.local/share/apprentice)
#   APPRENTICE_NO_MODIFY_PATH Set to 1 to skip updating shell profile files

set -eu

REPO="skarnati20/apprentice"
GITHUB_URL="https://github.com/${REPO}"
API_URL="https://api.github.com/repos/${REPO}"

VERSION="${APPRENTICE_VERSION:-}"
INSTALL_DIR="${APPRENTICE_INSTALL_DIR:-${XDG_BIN_HOME:-${HOME}/.local/bin}}"
DATA_DIR="${APPRENTICE_DATA_DIR:-${XDG_DATA_HOME:-${HOME}/.local/share}/apprentice}"
NO_MODIFY_PATH="${APPRENTICE_NO_MODIFY_PATH:-0}"

TMP_DIR=""

usage() {
  cat <<'EOF'
Install Apprentice from GitHub Releases.

Usage:
  install.sh [options] [version]

Options:
  -v, --version <tag>       Install a specific release version (e.g. v0.1.0)
      --install-dir <dir>   Directory to install the apprentice command (default: ~/.local/bin)
      --no-modify-path      Do not modify shell profile files to add install-dir to PATH
  -h, --help                Show this help message
EOF
}

say() {
  printf '%s\n' "$*"
}

err() {
  printf 'error: %s\n' "$*" >&2
  exit 1
}

cleanup() {
  if [ -n "${TMP_DIR}" ] && [ -d "${TMP_DIR}" ]; then
    rm -rf "${TMP_DIR}"
  fi
}

trap cleanup EXIT INT TERM

need_cmd() {
  if ! command -v "$1" >/dev/null 2>&1; then
    err "required command not found: $1"
  fi
}

shell_quote() {
  printf "'%s'" "$(printf '%s' "$1" | sed "s/'/'\\\\''/g")"
}

# Parse arguments
while [ $# -gt 0 ]; do
  case "$1" in
    -v|--version)
      [ $# -ge 2 ] || err "$1 requires a version argument"
      VERSION="$2"
      shift 2
      ;;
    --install-dir)
      [ $# -ge 2 ] || err "$1 requires a directory argument"
      INSTALL_DIR="$2"
      shift 2
      ;;
    --no-modify-path)
      NO_MODIFY_PATH=1
      shift
      ;;
    -h|--help)
      usage
      exit 0
      ;;
    -*)
      err "unknown option: $1 (run with --help for usage)"
      ;;
    *)
      if [ -z "${VERSION}" ]; then
        VERSION="$1"
        shift
      else
        err "unexpected argument: $1"
      fi
      ;;
  esac
done

# Pick HTTP client
DOWNLOADER=""
if command -v curl >/dev/null 2>&1; then
  DOWNLOADER="curl"
elif command -v wget >/dev/null 2>&1; then
  DOWNLOADER="wget"
else
  err "either curl or wget is required to download Apprentice"
fi

need_cmd uname
need_cmd tar
need_cmd mktemp
need_cmd sed

# Detect OS
RAW_OS="$(uname -s)"
case "${RAW_OS}" in
  Linux)  OS="linux" ;;
  Darwin) OS="darwin" ;;
  *)
    err "unsupported operating system: ${RAW_OS} (supported: Linux, macOS)"
    ;;
esac

# Detect architecture (matching ci/build-apprentice.sh `uname -m`)
RAW_ARCH="$(uname -m)"
case "${RAW_ARCH}" in
  x86_64|amd64)
    ARCH="x86_64"
    # Prefer native arm64 build when running under Rosetta 2 on Apple Silicon
    if [ "${OS}" = "darwin" ] && [ "$(sysctl -n sysctl.proc_translated 2>/dev/null || echo 0)" = "1" ]; then
      ARCH="arm64"
    fi
    ;;
  arm64|aarch64)
    if [ "${OS}" = "darwin" ]; then
      ARCH="arm64"
    else
      ARCH="aarch64"
    fi
    ;;
  *)
    err "unsupported architecture: ${RAW_ARCH}"
    ;;
esac

# Normalize or resolve version
resolve_latest_version() {
  latest_tag=""

  # First try redirect resolution to avoid GitHub API rate limits
  if [ "${DOWNLOADER}" = "curl" ]; then
    effective_url="$(curl -fsSL --connect-timeout 10 -o /dev/null -w '%{url_effective}' "${GITHUB_URL}/releases/latest" 2>/dev/null || true)"
    case "${effective_url}" in
      */releases/tag/*)
        latest_tag="${effective_url##*/releases/tag/}"
        latest_tag="${latest_tag%%\?*}"
        latest_tag="${latest_tag%%\#*}"
        ;;
    esac
  fi

  # Fallback to GitHub Releases API
  if [ -z "${latest_tag}" ]; then
    if [ "${DOWNLOADER}" = "curl" ]; then
      api_body="$(curl -fsSL --connect-timeout 10 -H "Accept: application/vnd.github+json" "${API_URL}/releases/latest" 2>/dev/null || true)"
    else
      api_body="$(wget -qO- --connect-timeout=10 --header="Accept: application/vnd.github+json" "${API_URL}/releases/latest" 2>/dev/null || true)"
    fi
    latest_tag="$(printf '%s' "${api_body}" | sed -n 's/.*"tag_name"[[:space:]]*:[[:space:]]*"\([^"]*\)".*/\1/p' | head -n 1)"
  fi

  if [ -z "${latest_tag}" ]; then
    err "could not determine latest release from ${GITHUB_URL}/releases (set APPRENTICE_VERSION=vX.Y.Z to specify a version)"
  fi

  printf '%s' "${latest_tag}"
}

if [ -z "${VERSION}" ]; then
  VERSION="$(resolve_latest_version)"
else
  case "${VERSION}" in
    v*) ;;
    *)  VERSION="v${VERSION}" ;;
  esac
fi

ARCHIVE_NAME="apprentice-${VERSION}-${OS}-${ARCH}.tar.gz"
DOWNLOAD_URL="${GITHUB_URL}/releases/download/${VERSION}/${ARCHIVE_NAME}"

say "downloading apprentice ${VERSION} (${OS}-${ARCH})"

TMP_DIR="$(mktemp -d)"
ARCHIVE_PATH="${TMP_DIR}/${ARCHIVE_NAME}"

download_file() {
  url="$1"
  dest="$2"
  if [ "${DOWNLOADER}" = "curl" ]; then
    if [ -t 2 ]; then
      curl -fL# --connect-timeout 10 --retry 3 -o "${dest}" "${url}"
    else
      curl -fsSL --connect-timeout 10 --retry 3 -o "${dest}" "${url}"
    fi
  else
    if [ -t 2 ]; then
      wget --connect-timeout=10 -q --show-progress -O "${dest}" "${url}"
    else
      wget --connect-timeout=10 -qO "${dest}" "${url}"
    fi
  fi
}

if ! download_file "${DOWNLOAD_URL}" "${ARCHIVE_PATH}"; then
  err "failed to download ${DOWNLOAD_URL}
No prebuilt release archive was found for ${OS}-${ARCH} (${VERSION}).
Check available assets at ${GITHUB_URL}/releases/tag/${VERSION} or build from source."
fi

EXTRACT_DIR="${TMP_DIR}/extract"
mkdir -p "${EXTRACT_DIR}"
tar -xzf "${ARCHIVE_PATH}" -C "${EXTRACT_DIR}"

if [ ! -f "${EXTRACT_DIR}/bin/apprentice" ]; then
  err "release archive did not contain bin/apprentice"
fi

chmod +x "${EXTRACT_DIR}/bin/apprentice"

# Install full bin/ bundle (executable + bundled shared libraries) into DATA_DIR
mkdir -p "${DATA_DIR}" "${INSTALL_DIR}"

STAGE_DIR="${DATA_DIR}/bin.new.$$"
rm -rf "${STAGE_DIR}"
cp -R "${EXTRACT_DIR}/bin" "${STAGE_DIR}"
chmod +x "${STAGE_DIR}/apprentice"
rm -rf "${DATA_DIR}/bin"
mv "${STAGE_DIR}" "${DATA_DIR}/bin"

# Install lightweight launcher in INSTALL_DIR so Deploy always resolves bundled libs in DATA_DIR/bin
QUOTED_BIN="$(shell_quote "${DATA_DIR}/bin/apprentice")"
LAUNCHER_TMP="${INSTALL_DIR}/.apprentice.tmp.$$"
cat > "${LAUNCHER_TMP}" <<EOF
#!/bin/sh
exec ${QUOTED_BIN} "\$@"
EOF
chmod +x "${LAUNCHER_TMP}"
mv "${LAUNCHER_TMP}" "${INSTALL_DIR}/apprentice"

say "installed apprentice ${VERSION} to ${INSTALL_DIR}/apprentice"

# Display path using $HOME when under HOME
DISPLAY_INSTALL_DIR="${INSTALL_DIR}"
case "${INSTALL_DIR}" in
  "${HOME}"/*)
    DISPLAY_INSTALL_DIR="\$HOME/${INSTALL_DIR#"${HOME}/"}"
    ;;
esac

add_to_path_file() {
  rc_file="$1"
  line="$2"
  if [ -f "${rc_file}" ]; then
    if grep -F "${INSTALL_DIR}" "${rc_file}" >/dev/null 2>&1 || \
       grep -F "${DISPLAY_INSTALL_DIR}" "${rc_file}" >/dev/null 2>&1; then
      return 1
    fi
  fi
  mkdir -p "$(dirname "${rc_file}")"
  {
    printf '\n# apprentice\n'
    printf '%s\n' "${line}"
  } >> "${rc_file}"
  return 0
}

case ":${PATH}:" in
  *":${INSTALL_DIR}:"*)
    say ""
    say "everything's installed! Run 'apprentice' to get started."
    ;;
  *)
    SHELL_NAME="$(basename "${SHELL:-sh}")"
    UPDATED_RC=""

    if [ "${NO_MODIFY_PATH}" != "1" ]; then
      case "${SHELL_NAME}" in
        zsh)
          RC_FILE="${ZDOTDIR:-${HOME}}/.zshrc"
          if add_to_path_file "${RC_FILE}" "export PATH=\"${DISPLAY_INSTALL_DIR}:\$PATH\""; then
            UPDATED_RC="${RC_FILE}"
          fi
          ;;
        bash)
          if [ "${OS}" = "darwin" ] && [ -f "${HOME}/.bash_profile" ]; then
            RC_FILE="${HOME}/.bash_profile"
          else
            RC_FILE="${HOME}/.bashrc"
          fi
          if add_to_path_file "${RC_FILE}" "export PATH=\"${DISPLAY_INSTALL_DIR}:\$PATH\""; then
            UPDATED_RC="${RC_FILE}"
          fi
          ;;
        fish)
          RC_FILE="${XDG_CONFIG_HOME:-${HOME}/.config}/fish/config.fish"
          if add_to_path_file "${RC_FILE}" "fish_add_path \"${DISPLAY_INSTALL_DIR}\""; then
            UPDATED_RC="${RC_FILE}"
          fi
          ;;
        *)
          RC_FILE="${HOME}/.profile"
          if add_to_path_file "${RC_FILE}" "export PATH=\"${DISPLAY_INSTALL_DIR}:\$PATH\""; then
            UPDATED_RC="${RC_FILE}"
          fi
          ;;
      esac
    fi

    say ""
    if [ -n "${UPDATED_RC}" ]; then
      say "added ${INSTALL_DIR} to PATH in ${UPDATED_RC}"
    fi
    say "To add ${INSTALL_DIR} to your PATH in this shell, restart your terminal or run:"
    say ""
    if [ "${SHELL_NAME}" = "fish" ]; then
      say "    fish_add_path \"${DISPLAY_INSTALL_DIR}\""
    else
      say "    export PATH=\"${DISPLAY_INSTALL_DIR}:\$PATH\""
    fi
    ;;
esac
