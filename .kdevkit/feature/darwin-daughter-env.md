# Feature: darwin-daughter-env

## Git Setup

- Branch: feat/darwin-daughter-env
- Base: main

## Feature Brief

Add a new minimal macOS environment kind `golchumac` and machine target `darwin-golchumac` (setting machine hostname `golchumac`, mirroring `kusibantu` on home Ubuntu) for a daughter's MacBook Air. The machine provides a clean, minimal user environment with Nix (via Determinate installer) and Homebrew. Primary GUI applications (Google Chrome, Visual Studio Code, Raycast) are managed declaratively through `nix-darwin` Homebrew casks with cleanup disabled, while Nix manages the system shell, Alacritty terminal, and Google Antigravity CLI (`agy` with Google Family account support). Zero personal developer appliance clutter is installed (no Emacs, Tmux, GitTree, SSH keys, or heavy dev overlays), and Mac App Store apps coexist completely untouched.

## Handoff

- **Stage:** dev
- **Ready for:** implementation of darwin-golchumac target, layers, home.nix guards, and bootstrap guide
- **Carry forward:** Target is `darwin-golchumac` (platform `darwin`, envKind `golchumac`, machine hostname `golchumac`). GUI apps (Chrome, VS Code, Raycast) are declared via `homebrew.casks` in `envKinds/golchumac/darwin.nix` with `cleanup = "none"`, so App Store apps and manual installs are never wiped. Nix manages `alacritty` and `google-antigravity-cli`. Developer appliances (Emacs, Tmux, GitTree, SSH keys, L5/L6) are excluded for `golchumac`.
- **Deliberately left:** Heavy developer tools, personal dotfiles, and automated App Store management omitted by design.

### Crossings
- planning → planning · INITIAL
- planning → dev

## Requirements

### Experience & Apps
- [ ] User logs into MacBook Air with her own local macOS user account.
- [ ] Environment target is `darwin-golchumac` with `envKind = "golchumac"` and hostname `golchumac`.
- [ ] Declared GUI applications available in `/Applications/` (via `nix-darwin` Homebrew casks with auto-updates):
  - Google Chrome (`casks = [ "google-chrome" ]`)
  - Visual Studio Code (`casks = [ "visual-studio-code" ]`)
  - Raycast (`casks = [ "raycast" ]`)
- [ ] Declared CLI & terminal tools managed via Nix:
  - Alacritty terminal emulator (via `programs.alacritty`)
  - Google Antigravity CLI (`pkgs.google-antigravity-cli`, binary `agy`)
- [ ] Google Antigravity CLI is ready for Google Family authentication (`agy auth login` using her Google Family account).
- [ ] No personal workstation appliances installed or enabled:
  - No Emacs or language modes
  - No Tmux
  - No GitTree / lazygit
  - No personal SSH setup or key requirements (no SSH keys needed to sync/run)
  - No L5 stores (`~/dabba`) or L6 tool workspaces (`~/tool-workplace`)
- [ ] App Store apps installed by the user remain completely unmanaged and preserved (`homebrew.onActivation.cleanup = "none"`).
- [ ] A clear step-by-step bootstrap guide is provided to run scripts from a fresh machine setup to full activation.

### Host & Layer Management
- [ ] Layer 1 (`layers/layer-1-darwin-golchumac.sh`): Native macOS prep that verifies macOS, checks Command Line Tools / curl / git, installs Homebrew if missing, and installs Nix via Determinate Systems installer if missing.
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
- Run Layer 1 on MacBook Air: verifies macOS detection, Homebrew installation, and Determinate Nix installation.
- Run Layer 3 on MacBook Air: verifies `nix-darwin switch` activates Chrome, VS Code, Raycast, Alacritty, hostname `golchumac`, and `agy`.
- Test App Store coexistence: install an app via Mac App Store and confirm subsequent `layer-run` or L3 rebuilds leave it untouched.
- Test `agy auth login` with Google Family account.

## Design

### Rationale
The existing `env` repo supports `mane` (home Ubuntu desktop, hostname `kusibantu`) and `kelasa` (work macOS and Amazon Linux). The daughter's MacBook Air represents a distinct machine identity class:
1. **Platform**: `darwin` (Apple Silicon `aarch64-darwin`).
2. **Class & Hostname**: `golchumac` (target `darwin-golchumac`, hostname `golchumac`, echoing `kusibantu`).
3. **App Philosophy**:
   - GUI desktop apps that benefit from native macOS auto-updates and native `/Applications` placement (Google Chrome, VS Code, Raycast) are managed via `homebrew.casks` in `nix-darwin`.
   - `homebrew.onActivation.cleanup = "none"` guarantees that apps installed manually or from the Mac App Store are never deleted.
   - If an app later needs to move from Homebrew to Nixpkgs, it is a simple one-line move from `darwin.nix` (`casks`) to `home.nix` (`home.packages`).
   - CLI tools and terminal (`alacritty`, `google-antigravity-cli`, `zsh`) are managed via Nix.
4. **Clean Isolation**: Rather than inheriting personal developer appliances (Emacs, Tmux, custom SSH, GitTree, dev CLI tools), `home/home.nix` conditionally guards these appliances so `golchumac` remains lightweight and clutter-free.
5. **No SSH Key Requirement**: Repo sync and layer execution must not block on GitHub SSH keys since `env` is a public repo and she does not need SSH keys.

### Target & Module Architecture
- `flake.nix`:
  - Declare `darwinConfigurations.darwin-golchumac = nix-darwin.lib.darwinSystem { ... }` with `extraSpecialArgs.envKind = "golchumac"`.
- `envKinds/golchumac/darwin.nix`:
  - macOS system settings (`networking.hostName = "golchumac"`, `nix.enable = false`, `programs.zsh.enable = true`, `nixpkgs.hostPlatform = "aarch64-darwin"`, Touch ID sudo).
  - Homebrew declaration: `homebrew = { enable = true; onActivation.cleanup = "none"; onActivation.autoUpdate = true; casks = [ "google-chrome" "visual-studio-code" "raycast" ]; }`.
- `envKinds/golchumac/home.nix`:
  - Tier-3 packages: `pkgs.google-antigravity-cli`.
- `home/home.nix`:
  - Guard heavy imports (`emacs.nix`, `tmux/tmux.nix`, `gittree-module.nix`, `ssh-setup.nix`) with `lib.optionals (envKind != "golchumac") [...]`.
  - Guard heavy developer packages (`rclone`, `exiftool`, `mise`, `gnupg`, `shellcheck`, `rclone-env`, `nix-init`, `claude-code`) with `lib.optionals (envKind != "golchumac") [...]`.
  - Keep `programs.alacritty` active across envKinds (native on Darwin).
- `layers/layer-1-darwin-golchumac.sh`:
  - Validates macOS, ensures Command Line Tools / curl / git, installs Homebrew if missing, installs Nix via Determinate Systems installer if missing.
- `layers/layer-3-darwin-golchumac.sh`:
  - Invokes `sudo -H nix run nix-darwin -- switch --flake ".#darwin-golchumac"` via `layer-3-common.sh`.
- `layer-run`:
  - Adds `darwin-golchumac` to `SUPPORTED_TARGETS` with description `family · macOS`.

## Implementation Plan

- [ ] Add `envKinds/golchumac/darwin.nix` (macOS system settings, hostname `golchumac`, Touch ID sudo, Homebrew casks for Chrome, VS Code, Raycast with cleanup=none)
- [ ] Add `envKinds/golchumac/home.nix` (Antigravity CLI)
- [ ] Update `home/home.nix` to conditionally exclude developer appliances (Emacs, Tmux, GitTree, SSH keys, heavy dev CLI tools) for `envKind == "golchumac"`
- [ ] Declare `darwinConfigurations.darwin-golchumac` in `flake.nix`
- [ ] Add `layers/layer-1-darwin-golchumac.sh` (Host Genesis for macOS: installs Homebrew and Determinate Nix)
- [ ] Add `layers/layer-3-darwin-golchumac.sh` (The Environment Setup for darwin-golchumac)
- [ ] Update `layers/layer-2.sh` to allow HTTPS clone / skip SSH requirement when SSH is unreachable or not configured
- [ ] Register `darwin-golchumac` in `layer-run` `SUPPORTED_TARGETS`
- [ ] Update `setup-manual-notes.md` with instructions for Google Family `agy` authentication
- [ ] Provide step-by-step bootstrap guide for the daughter's MacBook Air
- [ ] Run Test Gate checks (`nix flake check`, `bash -n`, `shellcheck`, `test-flake.sh`, `layer-run --dry-run`)

## Session Log

- 2026-11-28: Initial feature planning and grounding pass. Created branch `feat/darwin-daughter-env`.
- 2026-11-28: Clarified requirements with user: target is `darwin-golchumac` (hostname `golchumac`), minimal shell with Alacritty, no SSH keys needed.
- 2026-11-28: Settled app management strategy: GUI apps (Chrome, VS Code, Raycast) managed via `nix-darwin` Homebrew casks with `cleanup = "none"`, Nix manages system, Alacritty, and Antigravity CLI. Documented easy migration path from Homebrew to Nix.
- 2026-11-28: Consolidated spec and crossed boundary to dev loop.

## Decision Log

- Decision: Name the envKind `golchumac` and the machine target `darwin-golchumac` with hostname `golchumac`.
  Rationale: Matches the user's naming pattern where the home Ubuntu machine hostname is `kusibantu`.
- Decision: Use `nix-darwin` Homebrew casks for primary GUI desktop apps (`google-chrome`, `visual-studio-code`, `raycast`) with `cleanup = "none"`.
  Rationale: Mac desktop apps get native background auto-updates and Spotlight integration in `/Applications/`, while `cleanup = "none"` ensures Mac App Store and personal manual installs are never wiped. Apps can easily be migrated to Nixpkgs later if desired.
- Decision: Exclude Emacs, Tmux, GitTree, and SSH keys in `home/home.nix` for `golchumac`.
  Rationale: User explicitly requested a minimal setup with nothing from their personal workstation clutter, only Alacritty + minimal shell + requested apps.
