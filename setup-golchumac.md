# MacBook Air (golchumac) Bootstrap Guide

Step-by-step instructions to bootstrap the minimal personal macOS environment on your daughter's MacBook Air (`darwin-golchumac`).

---

## Prerequisites

1. Mac is powered on and set up with your daughter's local macOS user account.
2. **Administrator Privileges:** Her account must have administrator privileges so Homebrew and the Nix daemon can install system directories (`/opt/homebrew` and `/nix`).
   - If created as a "Standard" user, go to **System Settings → Users & Groups**, click the **(i)** info icon next to her account, and turn on **"Allow this user to administer this computer"**.
   - Have her log out and log back in.
3. Open **Terminal** (from Applications → Utilities → Terminal or via Spotlight).

---

## Quick Start: All Layers in One Run

Once her account is an Administrator, you can run all layers (L1, L2, and L3) from start to finish using `layer-run`:

### 1. Clone the `env` repo:
```bash
git clone -b feat/darwin-daughter-env https://github.com/kusimari/env.git ~/env-workplace/env
```
*(If macOS displays a popup asking to install developer tools, click **Install**, wait for it to finish, then re-run the command above).*

### 2. Run `layer-run`:
```bash
cd ~/env-workplace/env
./layer-run --target darwin-golchumac
```

**That is all!** `layer-run` will automatically:
1. **Layer 1 (Host Genesis):** Installs Homebrew (GUI casks) and Determinate Nix. Enter her macOS password when prompted for sudo.
2. **Layer 2 (Repo Genesis):** Verifies the HTTPS repo clone.
3. **Layer 3 (Environment Setup):** Builds with `nix-darwin` and activates Chrome, VS Code, Raycast, Alacritty, and Antigravity CLI.
4. **Layers 4–6:** Automatically skips enterprise/stores/tools layers.

---

## Alternative: Step-by-Step via Curl

If you prefer running the layers individually via `curl`:

### Step 1: Layer 1 — Host Genesis
```bash
curl -fsSL https://raw.githubusercontent.com/kusimari/env/feat/darwin-daughter-env/layers/layer-1-darwin-golchumac.sh | bash
```

### Step 2: Layer 2 — Env Repo Genesis
```bash
curl -fsSL https://raw.githubusercontent.com/kusimari/env/feat/darwin-daughter-env/layers/layer-2.sh | bash -s -- --https --env-branch feat/darwin-daughter-env
```

### Step 3: Layer 3 — Environment Activation
```bash
cd ~/env-workplace/env
./layer-run --target darwin-golchumac
```

Approve the `sudo` prompt (using Touch ID or password) when requested.

### What `layer-run` completes:
- **Layer 1:** Verifies host prerequisites (Xcode tools, Homebrew, Determinate Nix).
- **Layer 2:** Fetches updates to the `env` repo via HTTPS.
- **Layer 3:** Builds with `nix-darwin` and activates:
  - Sets macOS hostname to `golchumac`.
  - Installs GUI apps: **Google Chrome**, **Visual Studio Code**, **Raycast**.
  - Configures terminal and shell: **Alacritty**, **Zsh**.
  - Installs CLI tools: **Google Antigravity CLI** (`agy`), `git`, `tree`, `htop`, `ripgrep`, `fd`, `jq`.
  - Excludes personal appliances (no Emacs, no Tmux, no GitTree, no custom SSH keys).
  - Preserves all Mac App Store apps without deletion (`cleanup = "none"`).
- **Layers 4–6:** Automatically skipped (not needed for `golchumac`).

---

## Step 4: Google Family Antigravity Setup

Once `layer-run` finishes:

1. In Terminal or Alacritty, run:
   ```bash
   agy auth login
   ```
2. Google Chrome opens automatically. Log in with her Google account (the one added to your Google Family group).
3. Confirm authentication:
   ```bash
   agy status
   ```

---

## Day-2 Updates

To pull updates and re-apply changes in the future, simply run:

```bash
~/env-workplace/env/layer-run --target darwin-golchumac
```

`layer-run` will automatically pull latest changes via Layer 2, rebuild the system via Layer 3, and report status.
