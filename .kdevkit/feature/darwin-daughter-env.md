# Feature: darwin-daughter-env

## Git Setup

- Branch: feat/darwin-daughter-env
- Base: main

## Feature Brief

Add a new minimal macOS environment kind `golchumac` and machine target `darwin-golchumac` (setting machine hostname `golchumac`, mirroring `kusibantu` on home Ubuntu) for a daughter's MacBook Air. The machine provides a clean, minimal user environment with Nix installed via Determinate installer, declarative applications managed through Nixpkgs (Google Chrome, Visual Studio Code, Alacritty, and Google Antigravity CLI with Google Family account support), and zero personal developer appliance clutter (no Emacs, Tmux, GitTree, SSH keys, or heavy dev overlays). The configuration coexists peacefully with macOS App Store installations without layer interference.

## Handoff

- **Stage:** planning
- **Ready for:** Planning Review Gate (commit and PR opening)
- **Carry forward:** Target is `darwin-golchumac` (platform `darwin`, envKind `golchumac`, machine hostname `golchumac`). GUI apps (Chrome, VS Code) and Alacritty are managed via Nixpkgs in `envKinds/golchumac/` rather than Homebrew, so Homebrew cleanup never runs and App Store apps are completely untouched. Developer appliances (Emacs, Tmux, GitTree, SSH keys, L5/L6) are excluded for `golchumac`.
- **Deliberately left:** Homebrew management omitted for `golchumac` to avoid conflicts with App Store apps; personal developer tools and dotfiles omitted by design.

### Crossings
- planning → planning · INITIAL

## Requirements

### Experience & Apps
- [ ] User logs into MacBook Air with her own local macOS user account.
- [ ] Environment target is `darwin-golchumac` with `envKind = "golchumac"` and hostname `golchumac`.
- [ ] Declared applications available on her machine:
  - Google Chrome (via Nixpkgs `pkgs.google-chrome`)
  - Visual Studio Code (via Nixpkgs `pkgs.vscode`)
  - Alacritty terminal emulator (via `programs.alacritty`)
  - Google Antigravity CLI (`pkgs.google-antigravity-cli`, binary `agy`)
- [ ] Google Antigravity CLI is ready for Google Family authentication (`agy auth login` using her Google Family account).
- [ ] No personal workstation appliances installed or enabled:
  - No Emacs or language modes
  - No Tmux
  - No GitTree / lazygit
  - No personal SSH setup or key requirements (no SSH keys needed to sync/run)
  - No L5 stores (`~/dabba`) or L6 tool workspaces (`~/tool-workplace`)
- [ ] App Store apps installed by the user remain completely unmanaged and preserved (no brew/nix purge or uninstall scripts).

### Host & Layer Management
- [ ] Layer 1 (`layers/layer-1-darwin-golchumac.sh`): Native macOS prep that verifies macOS, ensures curl and git, and installs Nix via Determinate Systems installer if not present.
- [ ] Layer 2 (`layers/layer-2.sh`): Clones or updates `env` repo in `~/env-workplace/env` (supporting HTTPS or existing sync without mandatory SSH keys).
- [ ] Layer 3 (`layers/layer-3-darwin-golchumac.sh`): Runs `nix-darwin switch --flake .#darwin-golchumac` using `layer-3-common.sh`.
- [ ] `layer-run`: Supports `--target darwin-golchumac`, running L1, L2, L3 and gracefully skipping private/unneeded L4, L5, L6.

## Test Strategy

### Evaluation / Test Gate
- `nix flake check`: Validates flake schema, overlays, and all configurations including `darwinConfigurations.darwin-golchumac`.
- `bash layers/test-flake.sh`: Verifies Linux targets (`ubuntu-mane`, `al2-kelasa`) continue building cleanly without regressions from conditional imports.
- `bash -n layers/*.sh`: Syntax checks all layer scripts including new `layers/layer-1-darwin-golchumac.sh` and `layers/layer-3-darwin-golchumac.sh`.
- `shellcheck layers/*.sh`: Linter check passes for all layer scripts.
- Dry-run verification: `layer-run --target darwin-golchumac --dry-run` validates layer resolution and dry-run output.

### Live Machine Verification (Operator)
- Run Layer 1 on MacBook Air: verifies macOS detection and Determinate Nix installation.
- Run Layer 3 on MacBook Air: verifies `nix-darwin switch` activates Chrome, VS Code, Alacritty, hostname `golchumac`, and `agy`.
- Test App Store coexistence: install an app via Mac App Store and confirm subsequent `layer-run` or L3 rebuilds leave it untouched.
- Test `agy auth login` with Google Family account.

## Design

### Rationale
The existing `env` repo supports `mane` (home Ubuntu desktop, hostname `kusibantu`) and `kelasa` (work macOS and Amazon Linux). The daughter's MacBook Air represents a distinct machine identity class:
1. **Platform**: `darwin` (Apple Silicon `aarch64-darwin`).
2. **Class & Hostname**: `golchumac` (target `darwin-golchumac`, hostname `golchumac`, echoing `kusibantu`).
3. **App Philosophy**: Declarative base via Nixpkgs (`google-chrome`, `vscode`, `alacritty`, `google-antigravity-cli`), while letting the user freely use the Mac App Store for personal apps. We do NOT configure Homebrew or Homebrew cask cleanup, eliminating any risk of wiping out App Store or manual installs.
4. **Clean Isolation**: Rather than inheriting personal developer appliances (Emacs, Tmux, custom SSH, GitTree, dev CLI tools), `home/home.nix` conditionally guards these appliances so `golchumac` remains lightweight and clutter-free.
5. **No SSH Key Requirement**: Repo sync and layer execution must not block on GitHub SSH keys since `env` is a public repo and she does not need SSH keys.

### Target & Module Architecture
- `flake.nix`:
  - Declare `darwinConfigurations.darwin-golchumac = nix-darwin.lib.darwinSystem { ... }` with `extraSpecialArgs.envKind = "golchumac"`.
- `envKinds/golchumac/darwin.nix`:
  - macOS system settings (`networking.hostName = "golchumac"`, `nix.enable = false`, `programs.zsh.enable = true`, `nixpkgs.hostPlatform = "aarch64-darwin"`, Touch ID sudo).
- `envKinds/golchumac/home.nix`:
  - Tier-3 packages: `pkgs.google-chrome`, `pkgs.vscode`, `pkgs.google-antigravity-cli`.
- `home/home.nix`:
  - Guard heavy imports (`emacs.nix`, `tmux/tmux.nix`, `gittree-module.nix`, `ssh-setup.nix`) with `lib.optionals (envKind != "golchumac") [...]`.
  - Guard heavy developer packages (`rclone`, `exiftool`, `mise`, `gnupg`, `shellcheck`, `rclone-env`, `nix-init`, `claude-code`) with `lib.optionals (envKind != "golchumac") [...]`.
  - Keep `programs.alacritty` active across envKinds (native on Darwin).
- `layers/layer-1-darwin-golchumac.sh`:
  - Validates macOS, ensures Command Line Tools / curl / git, installs Nix via Determinate Systems installer.
- `layers/layer-3-darwin-golchumac.sh`:
  - Invokes `sudo -H nix run nix-darwin -- switch --flake ".#darwin-golchumac"` via `layer-3-common.sh`.
- `layer-run`:
  - Adds `darwin-golchumac` to `SUPPORTED_TARGETS` with description `family · macOS`.

## Implementation Plan

- [ ] Add `envKinds/golchumac/darwin.nix` (macOS system settings, hostname `golchumac`, Touch ID sudo)
- [ ] Add `envKinds/golchumac/home.nix` (Chrome, VS Code, Antigravity CLI)
- [ ] Update `home/home.nix` to conditionally exclude developer appliances (Emacs, Tmux, GitTree, SSH keys, heavy dev CLI tools) for `envKind == "golchumac"`
- [ ] Declare `darwinConfigurations.darwin-golchumac` in `flake.nix`
- [ ] Add `layers/layer-1-darwin-golchumac.sh` (Host Genesis for macOS)
- [ ] Add `layers/layer-3-darwin-golchumac.sh` (The Environment Setup for darwin-golchumac)
- [ ] Update `layers/layer-2.sh` to allow HTTPS clone / skip SSH requirement when SSH is unreachable or not configured
- [ ] Register `darwin-golchumac` in `layer-run` `SUPPORTED_TARGETS`
- [ ] Update `setup-manual-notes.md` with instructions for Google Family `agy` authentication
- [ ] Run Test Gate checks (`nix flake check`, `bash -n`, `shellcheck`, `test-flake.sh`, `layer-run --dry-run`)

## Session Log

- 2026-11-28: Initial feature planning and grounding pass. Created branch `feat/darwin-daughter-env`.
- 2026-11-28: Clarified requirements with user: target is `darwin-golchumac` (hostname `golchumac`), minimal shell with Alacritty, no SSH keys needed, and Nixpkgs-managed apps (Chrome, VS Code, AGY) without Homebrew mucking. Updated spec.

## Decision Log

- Decision: Name the envKind `golchumac` and the machine target `darwin-golchumac` with hostname `golchumac`.
  Rationale: Matches the user's naming pattern where the home Ubuntu machine hostname is `kusibantu`.
- Decision: Use pure Nixpkgs for applications (Chrome, VS Code, AGY, Alacritty) rather than Homebrew casks.
  Rationale: Pure Nixpkgs allows direct declarative management inside `envKinds/golchumac/`, requires no Homebrew setup, and avoids Homebrew uninstall/cleanup hooks interfering with user's Mac App Store apps.
- Decision: Exclude Emacs, Tmux, GitTree, and SSH keys in `home/home.nix` for `golchumac`.
  Rationale: User explicitly requested a minimal setup with nothing from their personal workstation clutter, only Alacritty + minimal shell + requested apps.
