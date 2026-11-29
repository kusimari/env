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
    log "Installing Homebrew (non-interactive)..."
    if (( DRY_RUN )); then
        printf 'dry-run: /bin/bash -c curl Homebrew install.sh\n'
        return
    fi
    NONINTERACTIVE=1 /bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"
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
    curl --proto '=https' --tlsv1.2 -sSf -L \
        https://install.determinate.systems/nix \
        | sh -s -- install --no-confirm
}

log "Layer 1 (darwin-golchumac): Host Genesis$( (( DRY_RUN )) && echo ' (dry-run)')"
require_darwin
ensure_xcode_tools
ensure_homebrew
ensure_nix
log "Layer 1 (Host Genesis) done. Next: run Layer 2 (Env Repo Genesis)."
