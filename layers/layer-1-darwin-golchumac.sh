#!/usr/bin/env bash
# env/layers/layer-1-darwin-golchumac.sh — Layer 1 (Host Genesis) for the
# darwin-golchumac envKind.
#
# macOS prep: checks Darwin OS and Command Line Tools, installs Homebrew
# (for GUI casks) and the Determinate Nix installer (multi-user).
# Exits when done. No chaining; the user runs the next layer separately.
#
# Curl-friendly:
#   curl -fsSL <raw-url>/layers/layer-1-darwin-golchumac.sh | bash
#
# --dry-run is honored: logs what would happen, mutates nothing.

set -euo pipefail

log() { printf '==> %s\n' "$*"; }
die() { printf 'ERROR: %s\n' "$*" >&2; exit 1; }

DRY_RUN=0
for arg in "$@"; do
    [[ "$arg" = "--dry-run" ]] && DRY_RUN=1
done

run() {
    if (( DRY_RUN )); then
        printf 'dry-run: %s\n' "$*"
    else
        "$@"
    fi
}

require_darwin() {
    if (( DRY_RUN )); then
        log "dry-run: check Darwin OS ($(uname -s))"
        return
    fi
    [[ "$(uname -s)" = "Darwin" ]] || die "Not macOS (uname='$(uname -s)')"
}

ensure_sudo() {
    log "Checking administrator (sudo) privileges..."
    if (( DRY_RUN )); then
        log "dry-run: verify sudo access"
        return
    fi
    # shellcheck disable=SC2024
    if ! sudo -v </dev/tty 2>/dev/null; then
        cat >&2 <<EOF
ERROR: User '$(whoami)' does not have administrator (sudo) access on this Mac.

Nix and Homebrew both require administrator rights to install system daemons
and create system directories (/nix and /opt/homebrew).

To grant administrator access:
  1. Open System Settings -> Users & Groups on this Mac.
  2. Click the (i) info icon next to your daughter's account ($(whoami)).
  3. Turn ON "Allow this user to administer this computer".
  4. Have her log out and log back in, then re-run this script.
EOF
        exit 1
    fi
    log "Administrator access confirmed."
}

ensure_xcode_tools() {
    if command -v xcode-select >/dev/null 2>&1 && xcode-select -p >/dev/null 2>&1; then
        log "Xcode Command Line Tools present"
        return
    fi
    log "Installing Xcode Command Line Tools..."
    if (( DRY_RUN )); then
        printf 'dry-run: xcode-select --install\n'
        return
    fi
    xcode-select --install || true
    echo "Please complete the Xcode Command Line Tools prompt if it appeared, then re-run."
}

ensure_homebrew() {
    if command -v brew >/dev/null 2>&1; then
        log "Homebrew already installed: $(command -v brew)"
        return
    fi
    if [[ -x "/opt/homebrew/bin/brew" ]] || [[ -x "/usr/local/bin/brew" ]]; then
        log "Homebrew present in filesystem"
        return
    fi
    log "Installing Homebrew..."
    if (( DRY_RUN )); then
        printf 'dry-run: /bin/bash -c curl Homebrew install.sh\n'
        return
    fi
    /bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)" </dev/tty
}

ensure_nix() {
    if command -v nix >/dev/null 2>&1; then
        log "Nix already installed: $(command -v nix)"
        return
    fi
    log "Installing Nix via Determinate installer (multi-user default)..."
    if (( DRY_RUN )); then
        printf 'dry-run: curl … | sh -s -- install --no-confirm\n'
        return
    fi
    local tmp_nix
    tmp_nix="$(mktemp -t nix-install.XXXXXX)"
    curl --proto '=https' --tlsv1.2 -sSf -L \
        https://install.determinate.systems/nix -o "$tmp_nix"
    sh "$tmp_nix" install --no-confirm </dev/tty
    rm -f "$tmp_nix"
}

log "Layer 1 (darwin-golchumac): Host Genesis$( (( DRY_RUN )) && echo ' (dry-run)')"
require_darwin
ensure_sudo
ensure_xcode_tools
ensure_homebrew
ensure_nix
log "Layer 1 (Host Genesis) done. Next: run Layer 2 (Env Repo Genesis)."
