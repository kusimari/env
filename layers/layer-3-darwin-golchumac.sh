#!/bin/bash
# env/layers/layer-3-darwin-golchumac.sh — Layer 3 (The Environment Setup)
# for darwin-golchumac. Runs nix-darwin switch with home-manager.

# Platform-specific configuration for layer-3-common.sh
export ENVKIND="golchumac"
export SKIP_GH_AUTH=1
NIX_BIN="$(command -v nix 2>/dev/null || echo /nix/var/nix/profiles/default/bin/nix)"
export SED_INPLACE_FLAG=''  # macOS requires empty string after -i
export NIX_COMMAND="sudo -H $NIX_BIN run nix-darwin -- switch --flake \".#darwin-golchumac\""
export NIX_ECHO_MESSAGE="Running nix-darwin switch for darwin-golchumac..."

# Execute common functionality
# shellcheck disable=SC1091
source "$(dirname "${BASH_SOURCE[0]}")/layer-3-common.sh"
