#!/usr/bin/env bash
set -euo pipefail

GREEN="\033[1;32m"
RED="\033[1;31m"
CYAN="\033[1;36m"
YELLOW="\033[1;33m"
BOLD="\033[1m"
RESET="\033[0m"

ok() { echo -e "  ${GREEN}✔${RESET}  $*"; }
err() {
    echo -e "  ${RED}✘${RESET}  $*" >&2
    exit 1
}
info() { echo -e "  ${CYAN}→${RESET}  $*"; }
warn() { echo -e "  ${YELLOW}!${RESET}  $*" >&2; }

REPO="Miguevrgo/Zeru"
ZERU_HOME="${HOME}/.zeru"
ZERU_BIN="${ZERU_HOME}/bin"
ZERU_STD="${ZERU_HOME}/std"

echo ""
echo -e "  ${BOLD}Zeru Installer${RESET}"
echo ""

info "Setting up ${ZERU_HOME}..."
mkdir -p "${ZERU_BIN}"
ok "Directories ready"

if [ "${1:-}" = "--nightly" ]; then
    LATEST="nightly"
else
    LATEST=$(curl -fsSL -o /dev/null -w '%{url_effective}' \
        "https://github.com/${REPO}/releases/latest" | sed 's|.*/||') ||
        err "Failed to resolve latest release"
fi
ok "Release: ${LATEST}"

BASE_URL="https://github.com/${REPO}/releases/download/${LATEST}"
FRESH="?t=$(date +%s)"

info "Downloading Zeru..."
UNPACKED=$(mktemp -d)
trap 'rm -rf "${UNPACKED}"' EXIT
if ! curl -fsSL --progress-bar "${BASE_URL}/zeru-linux-generic.tar.zst${FRESH}" |
    tar -I zstd -x -C "${UNPACKED}" 2>/dev/null; then
    warn "Could not unpack the zstd archive (is zstd installed?); downloading the gzip one"
    rm -rf "${UNPACKED:?}"/*
    curl -fsSL --progress-bar "${BASE_URL}/zeru-linux-generic.tar.gz${FRESH}" |
        tar -xz -C "${UNPACKED}" ||
        err "Failed to download Zeru"
fi
mv "${UNPACKED}/bin/zeru" "${ZERU_BIN}/zeru"
ok "Binary installed to ${ZERU_BIN}/zeru"
rm -rf "${ZERU_STD}"
cp -r "${UNPACKED}/std" "${ZERU_STD}"
ok "Std library installed to ${ZERU_STD}"

echo ""
echo -e "  ${GREEN}${BOLD}Zeru ${LATEST} installed successfully${RESET}"
echo ""
echo -e "  Add to your shell profile (~/.bashrc, ~/.zshrc, etc.):"
echo ""
echo -e "    ${BOLD}export PATH=\"\${HOME}/.zeru/bin:\${PATH}\"${RESET}"
echo ""
