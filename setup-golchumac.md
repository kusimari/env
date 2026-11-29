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

## Step 1: Layer 1 — Host Genesis

Installs Xcode Command Line Tools, Homebrew (for GUI apps), and the Determinate Nix installer.

Run in Terminal:
```bash
curl -fsSL https://raw.githubusercontent.com/kusimari/env/main/layers/layer-1-darwin-golchumac.sh | bash
```

> **Note:**
> - If prompted by macOS to install Xcode Command Line Tools, click **Install** and let it finish, then re-run the command above.
> - When Homebrew and Nix prompt for your macOS password / sudo, enter her account password.
> - After Nix finishes installing, close Terminal and open a fresh Terminal window so the Nix daemon is active on PATH.

---

## Step 2: Layer 2 — Env Repo Genesis

Clones the public `env` repository to `~/env-workplace/env` via HTTPS (no GitHub SSH keys required):

```bash
curl -fsSL https://raw.githubusercontent.com/kusimari/env/main/layers/layer-2.sh | bash -s -- --https
```

*(If testing prior to PR merge into `main`, pass `--env-branch feat/darwin-daughter-env`)*.

---

## Step 3: Layer 3 — The Environment Setup

Builds the environment with `nix-darwin` and activates it:

```bash
cd ~/env-workplace/env
bash layers/layer-3-darwin-golchumac.sh
```

Approve the `sudo` prompt (using Touch ID or password) when requested.

### What Layer 3 completes:
- Configures macOS hostname to `golchumac`.
- Installs GUI apps into `/Applications/`:
  - **Google Chrome**
  - **Visual Studio Code**
  - **Raycast**
- Configures terminal and shell:
  - **Alacritty**
  - **Zsh** with minimal completions
- Installs CLI tools via Nix:
  - **Google Antigravity CLI** (`agy`)
  - `git`, `tree`, `htop`, `ripgrep`, `fd`, `jq`
- Excludes personal appliances (no Emacs, no Tmux, no GitTree, no custom SSH keys).
- Preserves all Mac App Store apps without deletion.

---

## Or: Run Layers 1–3 in One Command via `layer-run`

Once the repo is present at `~/env-workplace/env`:
```bash
cd ~/env-workplace/env
./layer-run --target darwin-golchumac
```
This runs L1, L2, and L3 in sequence and automatically skips unneeded L4–L6 layers.

---

## Step 4: Google Family Antigravity Setup

Once Layer 3 finishes:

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

To pull updates and re-apply changes in the future:

```bash
git -C ~/env-workplace/env pull --ff-only
bash ~/env-workplace/env/layers/layer-3-darwin-golchumac.sh
```
