#!/bin/bash
# env/layers/layer-3-common.sh — shared body for every Layer 3
# entry-point. Sourced by:
#   layer-3-ubuntu-mane.sh
#   layer-3-darwin-kelasa.sh
#   layer-3-al2-kelasa.sh
#   layer-3-al2023-kelasa.sh
#
# Each L3 entry-point must export these before sourcing this file:
#   SED_INPLACE_FLAG  — '' on macOS, unset on Linux
#   NIX_COMMAND       — the nix command to run (platform-specific)
#   NIX_ECHO_MESSAGE  — banner printed before the nix command
#
# Tail: this file sources layer-3-post-nix-common.sh after the nix
# build, providing universal post-nix nudges (PATH fix, gh auth, etc.).

# Not using `set -e`: placeholders must be restored even if nix fails.

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[1]}")" && pwd)"
USER_HOST_FILE="$SCRIPT_DIR/../home/user-host.nix"
FLAKE_DIR="$SCRIPT_DIR/.."

USER_VALUE=$(whoami)
HOSTNAME_VALUE=$(hostname)

replace_placeholders() {
    local from_user="$1" to_user="$2"
    local from_host="$3" to_host="$4"
    if [[ "${SED_INPLACE_FLAG+x}" = "x" ]]; then
        # macOS: SED_INPLACE_FLAG is set (even if empty)
        sed -i "$SED_INPLACE_FLAG" \
            "s|user = \"${from_user}\";|user = \"${to_user}\";|g; s|hostName = \"${from_host}\";|hostName = \"${to_host}\";|g" \
            "$USER_HOST_FILE"
    else
        # Linux
        sed -i \
            "s|user = \"${from_user}\";|user = \"${to_user}\";|g; s|hostName = \"${from_host}\";|hostName = \"${to_host}\";|g" \
            "$USER_HOST_FILE"
    fi
}

# Prime PATH with nix profile locations if present but not yet active in current shell
for d in "/nix/var/nix/profiles/default/bin" "/run/current-system/sw/bin" "$HOME/.nix-profile/bin"; do
    if [[ -d "$d" && ":$PATH:" != *":$d:"* ]]; then
        PATH="$d:$PATH"
    fi
done
export PATH

echo "Replacing placeholders with actual values..."
replace_placeholders "replace-user" "$USER_VALUE" "replace-hostname" "$HOSTNAME_VALUE"

echo "$NIX_ECHO_MESSAGE"
if [[ "$NIX_COMMAND" == *sudo* ]]; then
    echo "Approve sudo (Touch ID or password) when prompted..."
fi

cd "$FLAKE_DIR" || { echo "Error: cannot cd to flake directory: $FLAKE_DIR"; exit 1; }
eval "$NIX_COMMAND"

# Clean up stray target-dir templates from `home-manager init`.
# Passing a flake-ref like `.#al2023-kelasa` as init's positional arg
# makes it create a literal `.#al2023-kelasa/` directory with template
# home.nix and flake.nix inside — the activation uses the repo flake,
# not those templates, so they're cruft.
find "$FLAKE_DIR" -maxdepth 1 -type d -name '.#*' -exec rm -rf {} +

echo "Restoring placeholders..."
replace_placeholders "$USER_VALUE" "replace-user" "$HOSTNAME_VALUE" "replace-hostname"

echo "Done!"

# shellcheck disable=SC1091
source "$(dirname "${BASH_SOURCE[0]}")/layer-3-post-nix-common.sh"
