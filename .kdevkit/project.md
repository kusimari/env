# Project: env

Personal development environment for Darwin, Ubuntu, and Amazon Linux
(2 / 2023), managed through one Nix flake with per-platform home-manager
configs. Designed so a fresh machine reaches a nixified shell in a
fixed, debuggable sequence, and day-2 rebuilds are a single command.

Read this file first — it is the map. Specific files only as needed.

## Hard constraints

- **This repo is public.** Never commit internal names — team,
  product, ticket, CR, internal repo, internal host, or internal
  email — to code, docs, `.kdevkit/`, commit messages, or PR bodies.
  Where the private side must be referenced, use the placeholder
  convention already in use here: `<kelasa-specific env repo>`.
  Content that genuinely needs an internal name belongs in that
  private companion instead.

- **`main` is protected; direct pushes are rejected.** Every change
  lands through a branch plus a pull request — including one-line doc
  fixes. The GitHub ruleset (`push-thru-PR`, active since 2026-03-01)
  enforces pull requests and blocks deletion and non-fast-forward
  pushes on `refs/heads/main`. A push straight to `main` fails with:

  ```
  remote: - Changes must be made through a pull request.
   ! [remote rejected] main -> main (push declined due to
     repository rule violations)
  ```

  This is not overridable from the client side. Branch first; if work
  has already been committed to a local `main`, branch off it and reset
  `main` back before pushing.

- **Four repos form the environment.** "Where does this change land"
  is answered by role, so the split is worth knowing:

  | Role | Owns |
  |---|---|
  | this repo (public) | base env — L1 `mane`, L2, L3, public L5/L6; `flake.nix`; `home/home.nix` |
  | `<kelasa-specific env repo>` (private) | envKind-specific L1, L4, private L5/L6 (each chains the public one), L7 project recipes |
  | AI tooling workspaces (`~/tool-workplace/`) | fast-moving agent tooling — skills, agents, sync |
  | backed-up store (`~/dabba/`) | cross-machine state; cloud stores wired by hand |

  The private companion's `project.md` carries the named map. Anything
  envKind-specific, site-managed, or internal goes there, not here.

## Naming contract — envKind, platform, target

A machine is one **identity class** running on one **OS**. Two
orthogonal axes name it; layer scripts and flake keys derive from them:

| Term | Values | Meaning |
|---|---|---|
| **envKind** | `mane` · `kelasa` · `golchumac` | machine class — personal (`mane`), work (`kelasa`), family minimal (`golchumac`). Drives git identity, what's installed, the L4 post-nix split. |
| **platform** | `ubuntu` · `al2` · `al2023` · `darwin` | the operating system. |
| **target** | `<platform>-<envKind>` | the full machine key = the `flake.nix` attribute name. Fully specifies a machine. `envKind` is the suffix after the last `-`. |

| target | envKind | platform | Where defined | Notes |
|---|---|---|---|---|
| `ubuntu-mane` | `mane` | `ubuntu` | `flake.nix` `homeConfigurations.ubuntu-mane` | Home Ubuntu, graphical (thin host + declarative userland: rofi, thunar, userland apps). |
| `al2-kelasa` | `kelasa` | `al2` | `flake.nix` `homeConfigurations.al2-kelasa` | Work Amazon Linux 2 (headless SSH). |
| `al2023-kelasa` | `kelasa` | `al2023` | `flake.nix` `homeConfigurations.al2023-kelasa` | Work Amazon Linux 2023 (headless SSH). |
| `darwin-kelasa` | `kelasa` | `darwin` | `flake.nix` `darwinConfigurations.darwin-kelasa` | Work macOS. |
| `darwin-golchumac` | `golchumac` | `darwin` | `flake.nix` `darwinConfigurations.darwin-golchumac` | Daughter's MacBook Air (hostname `golchumac`), minimal (Chrome, VS Code, Raycast, Alacritty, Antigravity CLI). |

`flake.nix` passes `envKind` (the short string) into home-manager via
`extraSpecialArgs`; code elsewhere tests `envKind`. The full `target`
appears as the flake attribute key and as the suffix on per-machine
layer scripts.

**Which axis each layer varies on** is encoded in its filename suffix —
a tight contract, so the suffix tells you the axis:

| Suffix shape | Varies by | Layers | Example |
|---|---|---|---|
| `layer-N-<target>.sh` | platform **and** envKind | L1, L3 | `layer-3-al2023-kelasa.sh` |
| `layer-N-<envKind>.sh` | envKind only (shared across that class's OSes) | L4 | `layer-4-kelasa.sh` |
| `layer-N.sh` | nothing (envKind-agnostic) | L5, L6 | `layer-5.sh` |

The `layer-run` driver (below) takes `--target` and derives `envKind`
from it, so it can resolve every layer's filename from one input.

## Layer build system (L0–L7)

Each layer is one script, run independently. No chaining — different
change rates and different trust domains. **L0** is the pre-clone curl
bootstrap (gets the repos onto a fresh machine; on kelasa runs L1 prep
before `env` exists). **L1–L5** are the always-installed base env +
tooling fetch (run in order on a fresh machine, individually on day-2).
**L6** builds the tools and is separable — a bare rebuild stops at L5.
**L7** is per-project, on-demand — never run as part of bootstrap. The
`layer-run` driver runs **L1–L6** in one command (see its row); L0 and
L7 are owned by other entrypoints (curl bootstrap; `workplace-setup.sh`).
See `README.md` for the full discussion; the table below is the
operational summary. Per-machine scripts use the naming contract above
(`<target>` for L1/L3, `<envKind>` for L4).

| Layer | Name | Script | Repo | Runs when | Purpose |
|---|---|---|---|---|---|
| 0 | Curl Bootstrap | curl bootstrap (clone-only `env-setup.sh`) | `<kelasa-specific env repo>` | Brand-new machine | Pre-clone: gets the env repos onto the machine; on kelasa runs L1 prep. Not run by `layer-run`. |
| 1 | Host Genesis | `layer-1-<target>.sh` | `env` (public) or `<kelasa-specific env repo>` | New machine | Native OS prep: auth, certs, sudoers, hardware drivers, package mirrors. Makes machine nix-ready. |
| 2 | Env Repo Genesis | `layers/layer-2.sh` | `env` | New machine | Clones `env` into `~/env-workplace/`, pins git identity. |
| 3 | The Environment Setup | `layers/layer-3-<target>.sh` → sources `layers/layer-3-common.sh`, which tails `layers/layer-3-post-nix-common.sh` | `env` | Every rebuild | `home-manager switch` / `nix-darwin switch`, flanked by host appliance prep and debloat sidecars on `ubuntu-mane`. |
| 4 | Enterprise Overlays | `layer-4-kelasa.sh` | `<kelasa-specific env repo>` | After L3 on kelasa, or any day-2 change to envKind-specific post-nix content | envKind-specific non-nixable post-install. Writes `~/.post-nix-rc`. |
| 5 | Stores | `layers/layer-5.sh` (public) + `desktop-layers/layer-5.sh` (private) | `env` + `<kelasa-specific env repo>` | New machine | **Stores, get only.** Runs one inline `{ ... }` block per store: clone/fetch flat under `~/dabba/<repo>/`. Nothing else — never touches `~/tool-workplace/` (Layer 6) or `~/workplace/` (Layer 7). On kelasa run the private `layer-5.sh`; it chains the public one first. |
| 6 | Tools | `layers/layer-6.sh` (public) + `desktop-layers/layer-6.sh` (private) | `env` + `<kelasa-specific env repo>` | On demand | **Tools, get + build.** Runs one inline `{ ... }` block per tool workspace: clone/fetch under `~/tool-workplace/<name>/<repo>/`, fast-forward to upstream, pin identity, then discover (registry-free `fd` walk) and run each one's own root `install`/`setup` entry-point. **Not part of the base env** — a bare rebuild through L5 leaves `~/tool-workplace/` entirely absent. The normal fast path is running a tool workspace's entry-point from inside it; L6 is the get-them-all-and-build-them-all convenience. On kelasa run the private `layer-6.sh`: it gets its private workspace first, then chains the public one (which gets + builds everything present). |
| 7 | Projects | `projects/workplace-setup.sh` (driver) + `projects/<project>/` (recipes) | `<envKind repo with project recipes>` | On demand, per project | **Projects, bidirectional.** Owns `~/workplace/` end-to-end — no other layer touches it. *Hydrate:* `mkdir -p ~/workplace/<project>` (creates the root on first use), `cd` in, then replay a project recipe (symlinks, `.envrc`, optional per-project `bootstrap.sh`). *Capture:* start tracking an untracked workspace by writing its recipe back under `projects/<project>/`. **Not** part of bootstrap; never mutates the environment. |

**`layer-run` — one-run driver for L1–L6.**
`layer-run --target <target> [--repo <path>] [--layer 1,2,3] [--dry-run]`
runs the selected layers in ascending order; default (no `--layer`) runs
L1–L6. It takes the full `target` (deriving `envKind` for L4) and an
optional `--repo` path to the envKind-specific companion (its private
layers are skipped when `--repo` is absent). L0 and L7 are **not**
runnable through it — they appear in `layer-run --help` for orientation
but are owned by the curl bootstrap (L0) and `workplace-setup.sh` (L7).
For L5/L6 with `--repo` set it invokes the private half, which chains
the public half first. Relies on every layer being idempotent.

**L3 as The Environment Setup (and the L3.1 / L3.2 rationale).**
Layer 3 on graphical Linux (`ubuntu-mane`) acts as "The Environment Setup",
encapsulating the desktop convergence loop in an atomic three-step cycle:
1. *Pre-Nix host hardware prep* (`layer-ubuntu-mane-host-prep.sh`): idempotent
   check and installation of host hardware drivers (HPLIP, CUPS/SANE backend)
   and host libraries (`python3-gi-cairo`). Shared with Layer 1.
2. *Nix userland activation* (`home-manager switch` via `layer-3-common.sh`):
   declarative installation of desktop applications, utilities, and MIME defaults.
3. *Post-Nix host debloat* (`layer-3-ubuntu-mane-debloat.sh`): graceful
   purge of displaced host desktop bloatware.

*Why not split L3 into L3.1 / L3.2 or rename the layers?*
Splitting Layer 3 into decimal sub-layers (L3.1, L3.2) or renumbering the
layers would break the established `layer-run` driver interface (`--layer 1,2,3`),
disrupt the uniform L1–L7 naming contract across platforms (`darwin-kelasa`,
`al2-kelasa`, `al2023-kelasa`), and create artificial layer boundaries for what
is fundamentally an atomic desktop state transition. Instead, Layer 3 acts as
"The Environment Setup" orchestrator on `ubuntu-mane`, delegating to explicit
subordinate sidecar scripts.

**L3 vs L4 post-nix split.** L3's `layer-3-post-nix-common.sh` is
envKind-agnostic; L4 is envKind-specific. If a post-nix step is
useful on every envKind, it belongs in L3. If it's meaningful only
on one envKind, it belongs in L4.

**L5 framework — one root, stores only, get-only.** L5 is not for
nix-managed content. **L5 only clones/fetches stores; it never
touches `~/tool-workplace/`** (Layer 6's root) **or `~/workplace/`**
(Layer 7's root) — each root has exactly one owning layer. L5's one
root is `~/dabba/` — stores. Cross-machine state that must be backed
up off the local disk. Knowledge-persistence repos (notes vaults,
etc.) — they never have a build step, so L5 is their entire lifecycle.
**Two owners, never overlapping:** (1) L5 clones git-backed stores
flat here (personal via the public L5, work via the private companion
L5); (2) the operator manually wires cloud file storage here — an
`rclone-env mount` point or a symlink to an app-owned mount (OneDrive,
Google Drive, …). Layers do the git stores only; cloud storage is
always by hand (see the cloud-storage invariant below).

**Manual setup notes.** Steps the layers deliberately don't automate
(interactive auth, cloud file storage, one-off remotes) live in
`setup-manual-notes.md`. `layer-run` cats it in full at the very end
of every run — after all requested layers, on success or failure —
so the reminder surfaces regardless of which layers ran.

**L6 framework — get and build the tools, separable.** L6 owns tool
workspaces end-to-end: it clones/fetches each declared workspace
under `~/tool-workplace/<name>/<repo>/` (an inline `{ ... }` block per
workspace, same shape as L5's store blocks), fast-forwards the
checked-out branch to its upstream (or, when it can't, uses the
checkout as is), and pins identity, then
discovers and runs each one's own root `install`/`setup` entry-point
(preferring `setup` when both exist). The get step needs a declared
list (you can't discover what to clone by walking a directory that
doesn't exist yet); the build step stays a registry-free `fd` walk of
whatever is actually present under `~/tool-workplace/`, so a workspace
placed there by hand is still discovered and built. The content repo
owns its install; L6 only clones it and invokes it — so every tool
repo L6 gets must ship a root `install`/`setup` (mAId's `./install`
runs its `just install`), or L6 clones it and builds nothing. Graduation (into
L3 or L4) is a deliberate decision once a workspace stabilizes.

L6 is **not part of the base env.** A bare rebuild through L5 leaves
`~/tool-workplace/` entirely absent, not just unbuilt; L6 is an
explicit, separate step that both creates the root and builds what it
clones. The normal fast path is running a tool workspace's entry-point
from inside it (the fast iteration loop); L6 is the get-and-build-
them-all convenience and the layer the rebuild driver targets when
tooling should be fetched and rebuilt.

**L7 framework — projects, bidirectional, on demand.** L7 owns the
`~/workplace/` root and `~/workplace/<project>/` tree end-to-end — no
other layer creates or touches `~/workplace/`. Each project has a
recipe checked into the envKind repo under `projects/<project>/`: a
`workspace.md` (natural-language setup steps), an optional Nix flake,
an optional `bootstrap.sh` (project-specific setup the driver runs
after symlinks/`.envrc`), optional tool configs. The driver
`projects/workplace-setup.sh` is bidirectional:

- **Hydrate (replay)** runs every time the project is needed on a
  machine: `mkdir -p ~/workplace/<project>` (creates the root on
  first use — `mkdir -p` is a no-op on re-run), `cd` in, then run the
  driver. It writes the recipe symlink, generates `.envrc`, runs any
  `bootstrap.sh`, invokes direnv. Idempotent — safe to re-run.
- **Capture** runs when a machine has a workspace not yet tracked.
  The developer (or a coding agent — see
  `env/project-workspace-tools/workspace-capture-instruction.md`) writes
  the recipe back to `projects/<project>/` so future machines can
  hydrate it.

L7 is **not** part of bootstrap and never mutates the environment
(no nix, no rc files, no PATH) — only the `~/workplace/<project>/`
tree. Project workspaces are recreated only when a developer wants to
work on a specific project on this machine. The base env (L1–L4) is
always-installed; tooling (L5 get + L6 build) runs on every machine
but L6 is separable; L7 is per-project and on-demand. Declarations
live in the envKind repos — discovered across whichever are present,
not a single hardcoded path.

**Shell hook bridge.** Layers 1 and 4 are not nix-managed, but they can
inject shell state into the nix-managed zsh by writing to
`~/.pre-nix-rc` (L1) and `~/.post-nix-rc` (L4). These files are the
only supported contract between non-nixable work and the nixified
shell. Writers must be idempotent (diff-check, overwrite on mismatch),
and any PATH manipulation inside them must be idempotent move-to-front
prepend (strip any existing entry, then prepend) so repeated sourcing
across the three hooks is a no-op and ordering is preserved.

`~/.post-nix-rc` is sourced from **all three** home-manager zsh hooks
in `home/home.nix`: `envExtra` (`.zshenv`, every shell), `loginExtra`
(`.zlogin`, login shells), and `initContent` (`.zshrc`, interactive
shells). The three-hook pattern preserves our PATH overlay across the
OS's own shell-init layering — the OS may write its own `.zprofile`
(or other files that fire between `.zshenv` and `.zshrc`) which can
prepend PATH entries after `.zshenv` has run. Re-sourcing
`~/.post-nix-rc` from later hooks with idempotent move-to-front
prepends inside it claims top of PATH in every shell form regardless
of what the OS does in between. See the policy comment above the hook
block in `home/home.nix` for the full ordering table.

`~/.pre-nix-rc` is currently a stub reserved for forward-compat L1-time
shell state; the active toolbox PATH wiring lives in `~/.post-nix-rc`,
which is owned by the kelasa env repo's L4 (a private, envKind-specific
companion to this public repo).

**tmux drop-in bridge.** The tmux config is nix-managed
(`tmux/tmux.conf`, read by `tmux/tmux.nix`), so a later layer cannot
edit it. Its last line sources `~/.config/tmux/local.d/*.conf`, with
`-q` so a machine with no drop-ins is unchanged. That is the contract:
a layer that sets up something tmux should run writes its own file
there, one file per owner, desired-state like the shell rc writers.
This repo never names what goes in. On kelasa, the private companion's
L6 writes one that starts a tool it builds; its `project.md` says
which. The line sits after the plugin `run-shell` lines that
home-manager emits first, so a drop-in can rely on resurrect and
continuum being loaded. A drop-in that starts a background job should
gate on the server (`%if` on `#{socket_path}`), because test harnesses
start extra servers with this same config.

## Tiered package model

Three tiers, documented at the top of `flake.nix` and enforced by
`env-verify.nix`. Every package addition must pick a tier.

| Tier | Where it lives | Install path | Verifier covers? |
|---|---|---|---|
| 1 — always installed via nix | `home/home.nix` unconditional `home.packages` list, or `programs.*.enable` | nix on every envKind | yes |
| 2 — wanted everywhere, nix on some envs only | `home/home.nix`, wrapped in `++ lib.optionals (<envKind-predicate>) [...]` | nix where predicate admits; external tooling (e.g. Layer 4 post-install) elsewhere | yes — checks binary is on PATH regardless of source |
| 3 — per-env differences | `envKinds/<envKind>/home.nix` (user-level) or `envKinds/<envKind>/<platform>.nix` (system-level) | only envs that opt in | no |

**env-verify** (`env-verify.nix`, run via `nix run .#env-verify`) does
not hand-maintain an invariant list. It evaluates the mane + kelasa
home-manager configs, takes the union of `home.packages`, subtracts
tier-3 contributions, maps each package to `meta.mainProgram`, and
checks `command -v` for each resulting binary name. Adding a package to
tier 1 or tier 2 automatically extends coverage; adding to tier 3 does
not.

Implication for tier-2 packages provided by external tooling: the
external tool must drop a binary onto PATH whose name matches the nix
package's `meta.mainProgram` (often the package name, but not always —
e.g. `claude-code` exposes `claude`).

## Workspace runtimes — global or scoped

A tool or project workspace (under `~/tool-workplace/` or
`~/workplace/`) gets its runtimes one of two ways:

1. **Global** — the env provides them, either nix (tiers above) or the
   non-nix layer (L4). Use this when the dependency is wanted across the
   environment anyway.
2. **Scoped to the workspace** — pinned with the workspace and active
   only in its directory, via **either** a `flake.nix` + direnv **or**
   `mise` (`.tool-versions`). The choice between the two is the
   workspace's; both keep the runtime out of the base env (remove the
   workspace, the runtime goes with it).

Only the *manager* a scoped workspace relies on is global: `direnv`
(`programs.direnv`) and `mise` (tier-1 `home.packages`) are installed by
nix on every envKind. The runtimes they pin are never tiered.

## flake.nix structure

Outputs are composed by **stacking modular configurations** from `envKinds/` —
every target pulls `commonConfiguration` plus platform-specific modules plus
`./home/home.nix`. The same `home.nix` file serves all targets; envKind
branching happens inside it.

Modular structure in `envKinds/`:
- `envKinds/common.nix` — exports:
  - `commonConfiguration` — overlays (claude-code, alacritty-theme,
    vscode-extensions, direnv-no-check, antigravity), flake experimental-features,
    allowUnfree. Shared by every target.
  - `linuxCommonConfiguration` — nixGL overlay, explicit `nix.package`.
    Applied to every Linux target.
- `envKinds/mane/ubuntu.nix` (`ubuntuManeConfiguration`) — thin host graphical
  userland: chrome, rofi, libreoffice, simple-scan, wrapped DigiKam (with `kimageformats` and `qtimageformats`
  for HEIC/AVIF/RAW), wrapped Thunar (with GVFS and `thunar-archive-plugin`), xarchiver,
  viewnior, evince, gnome-calculator, dust, imagemagick, and declarative MIME associations.
  Applied only to `ubuntu-mane`.
- `envKinds/mane/home.nix` — tier-3 user packages for mane (Tailscale, Antigravity).
- `envKinds/kelasa/al2.nix` (`al2KelasaConfiguration` + `al2KelasaModules`) —
  shared AL2/AL2023 bundle: username, home dir, `sessionPath` for single-user Nix,
  locale packages + env vars. Fork into two lists if the kelasa Linux targets
  diverge.
- `envKinds/kelasa/darwin.nix` (`darwinConfiguration`) — darwin-only: homebrew casks,
  touchID sudo, `programs.zsh.enable` (a system option on darwin).
- `envKinds/kelasa/home.nix` — tier-3 user packages for kelasa (Bubblewrap, nix.conf).

Target declarations (bottom of file):
- `darwinConfigurations.darwin-kelasa` — `extraSpecialArgs.envKind = "kelasa"`.
- `homeConfigurations.ubuntu-mane` — `extraSpecialArgs.envKind = "mane"`.
- `homeConfigurations.al2-kelasa`, `.al2023-kelasa` — both
  `extraSpecialArgs.envKind = "kelasa"`, both use `al2KelasaModules`.

`apps` output points at `env-verify.nix` (kept separate so install and
verification evaluate independently).

## home/home.nix structure

One file, all envKinds. Order of top-to-bottom concerns:
1. `imports` — pulls in `gittree/gittree-module.nix`, `tmux/tmux.nix`,
   `../envKinds/${envKind}/home.nix` (tier-3 hook), `./ssh-setup.nix`,
   `./emacs.nix`.
2. `home.packages` — tier 1 and tier 2 packages (see table above).
3. `programs.alacritty` — with nixGL wrapper on Linux (via
   `symlinkJoin` so app launchers still find the `.desktop` file).
4. `programs.zsh` — oh-my-zsh + plugins, `envExtra` hook that sources
   `~/.pre-nix-rc` and `~/.post-nix-rc`. This is the bridge to
   non-nixable layers.
5. `programs.{direnv,fzf,bat,eza,zoxide,atuin,vscode,git,gittree}` —
   home-manager modules. `vscode.enable = false` today.
6. `home.file.".zfunc/*"` — generated zsh completions placed in the
   fpath that `initContent` sets up.

## Directory map

```
env/
├── flake.nix              # entry point; tier model documented at top
├── env-verify.nix         # nix run .#env-verify — tier-1/2 PATH check
├── flake.lock
├── README.md              # layer system, envKinds, install commands
├── setup-manual-notes.md  # manual steps the layers don't automate (cloud storage, remotes)
├── layer-run              # one-run driver for L1–L6 (--target/--repo/--layer/--dry-run)
│
├── envKinds/              # modular platform & envKind configurations
│   ├── common.nix         # commonConfiguration (overlays/settings) & linuxCommonConfiguration (nixGL/nix)
│   ├── mane/
│   │   ├── ubuntu.nix     # ubuntu-mane graphical desktop (chrome, rofi, wrapped digikam, libheif)
│   │   └── home.nix       # tier-3 packages for mane (tailscale, antigravity)
│   ├── golchumac/
│   │   ├── darwin.nix     # darwin-golchumac system configuration (Touch ID sudo, homebrew casks: chrome, vscode, raycast)
│   │   └── home.nix       # tier-3 packages for golchumac (antigravity)
│   └── kelasa/
│       ├── al2.nix        # AL2 / AL2023 headless configuration
│       ├── darwin.nix     # darwin-kelasa system configuration
│       └── home.nix       # tier-3 packages for kelasa (bubblewrap, nix.conf)
│
├── layers/                # Every layer script for the public side: L1 (ubuntu-mane, darwin-golchumac) + L2 + L3 + L5 + L6, plus L1/L3 helpers
│   ├── layer-1-ubuntu-mane.sh        # L1 for the ubuntu-mane target (public; kelasa L1 is private)
│   ├── layer-1-darwin-golchumac.sh   # L1 for darwin-golchumac (public; Xcode tools, Homebrew, Determinate Nix)
│   ├── layer-2.sh                    # L2 — clone env (--https support)
│   ├── layer-3-ubuntu-mane.sh        # L3 for ubuntu-mane
│   ├── layer-3-ubuntu-mane-debloat.sh # Sub-script: debloats host Ubuntu bloat post-switch
│   ├── layer-ubuntu-mane-host-prep.sh # Sub-script: shared host hardware/OS prep for L1 and L3
│   ├── layer-3-al2-kelasa.sh         # L3 for AL2
│   ├── layer-3-al2023-kelasa.sh      # L3 for AL2023
│   ├── layer-3-darwin-kelasa.sh      # L3 for darwin-kelasa
│   ├── layer-3-darwin-golchumac.sh   # L3 for darwin-golchumac
│   ├── layer-3-common.sh             # shared body sourced by every L3 envKind script
│   ├── layer-3-post-nix-common.sh    # L3 tail — universal non-nixable post-nix nudges
│   ├── layer-5.sh                    # L5 (public): stores, get-only — inline store clone/fetch blocks
│   ├── layer-6.sh                    # L6 (public): tools, get + build — inline workspace blocks + fd-discovered setup/install
│   ├── layer-common.sh               # shared log/warn/die/run/clone_or_fetch/fast_forward/ensure_git_identity/repo_basename, sourced by layer-5.sh + layer-6.sh
│   └── test-flake.sh                 # flake eval without building (tooling, not a layer)
│
├── home/                  # home-manager user-level config
│   ├── home.nix                   # single entry consumed by every envKind
│   ├── user-host.nix              # user + hostname inputs
│   ├── emacs.nix                  # programs.emacs module (pairs with emacs/)
│   ├── ssh-setup.nix              # SSH config module
│   ├── ssh-setup.sh               # non-nix side of SSH setup
│   └── kusimari.bashrc            # bash legacy (where applicable)
│
├── emacs/                 # emacs core + language modes (loaded by home/emacs.nix)
│   ├── core.el, core-gittree.el, core-alternates-backup.el
│   └── <lang>-mode.el             # python, rust, scala, java, nix, haskell, js, latex
│
├── tmux/                  # tmux config + home-manager glue
│   ├── tmux.nix                   # programs.tmux module
│   ├── tmux.conf
│   └── tmux-sessions-view.py      # session picker helper
│
├── gittree/               # lazygit wrapper exposed as `lg`
│   ├── gittree-module.nix         # programs.gittree home-manager module
│   └── lazygit-config.yml
│
├── rclone-env/            # `rclone-env` bash script packaged as writeShellScriptBin
│   ├── rclone-env.sh              # read by home.nix into a derivation
│   └── _rclone-env                # zsh completion, installed to ~/.zfunc/
│
├── nix-init/              # `nix-init` — bootstrap a flake + direnv in a fresh project
│   └── nix-init.sh                # read by home.nix into a derivation
│
├── rofi-desktop/          # .desktop files for rofi (applied only to ubuntu-mane)
│   └── system-{reboot,shutdown,sleep}.desktop
│
├── project-workspace-tools/  # L7 design docs — capture/replay instructions for project workspaces
│   ├── DESIGN.md
│   └── workspace-{capture,setup}-instruction.md
│
├── features/              # feature-level design docs (not flake-consumed)
│   └── ssh-setup.md
│
└── .kdevkit/              # project-level dev-agent state
    ├── project.md                 # this file
    └── feature/                   # one markdown per in-flight or past feature
        └── wip/                   # active specs
```

## Testing

This repo builds an environment on top of a machine, so validation
splits into two tracks: things that can be evaluated against the
checkout itself, and things that can only be observed on a machine
that has actually been activated. The first track is the kdevkit
Test Gate; the second is operator-driven and lives next to the
day-2 update flows in Conventions.

**Auto-runnable on a clean checkout** (the Test Gate). Anything
evaluable against the repo without changing machine state goes
here. From `env/`:

- Type-check / schema check the flake with `nix flake check`. Cheap
  evaluation pass that catches obvious schema or import breakage
  before a build is attempted.
- Build the flake without activating with `bash layers/test-flake.sh`.
  Builds `homeConfigurations.ubuntu-mane.activationPackage` and
  `homeConfigurations.al2-kelasa.activationPackage` to a Nix store
  path; no `home-manager switch`, no symlink swap. This is the real
  type check for `home/home.nix` and its imports.
- Bash parser-only check with `bash -n layers/*.sh`. Catches
  syntax errors without running anything.
- Bash lint with `shellcheck layers/*.sh`. Catches L1-L5 driver
  bugs that pass `bash -n`. `shellcheck` is in tier-1 `home.packages`,
  so it lands on PATH on every activated envKind and is therefore
  also picked up as an env-verify invariant.
- L5 dry-run with `bash layers/layer-5.sh --dry-run`. Walks the
  inline store blocks without cloning or fetching, and never
  mentions `~/tool-workplace/`; verifies the arg parser and that
  each block evaluates. (L5 is stores-only, get-only.)
- L6 dry-run with `bash layers/layer-6.sh --dry-run`. Walks the
  inline tool-workspace blocks without cloning or fetching, then
  lists the entry-points `fd` discovers under `~/tool-workplace/`
  without running them; verifies both the get blocks and the
  `setup`-over-`install` discovery pick.
- `bash rclone-env/test-rclone-env.sh` — mock tests for the
  `rclone-env` mount surface. Mocks `rclone`/`mount`/`uname`/
  `fusermount` on a throwaway PATH, so both the macOS (`nfsmount`)
  and Linux (`mount`) paths are exercised from any machine, with no
  network, no rclone config, and no real mounts. Covers the
  `is_mounted` idempotency guard (a mount point is a literal path,
  not a regex) and the platform dispatch.

Together these are the format / lint / type-check / test commands
the kdevkit loop reads out of this section. There is no separate
formatter — Nix and bash are written by hand in this repo.

**Live-only** (operator-driven, not in the Test Gate). The rest of
validation requires an activated machine, so it stays manual:

- `nix run .#env-verify` is the canonical post-activation check.
  It enumerates tier-1 + tier-2 invariants and asserts each binary
  is on PATH. On a vanilla checkout most invariants will report
  MISS because they were never installed there — that is by design;
  the check is meaningful only after L3 has switched the
  home-manager generation. Run it after every day-2 rebuild.
- L1 machine prep (`layer-1-<target>.sh`) only matters on a fresh
  OS install and mutates system state — out of the loop entirely.
- L3 / L4 activation (`layer-3-<target>.sh`, then `layer-4-<envKind>.sh`
  on kelasa) actually swap the home-manager generation and write
  `~/.post-nix-rc` — verifiable only by re-running them and
  observing shell behaviour after the next login.
- L5 real clone (`bash layers/layer-5.sh` without `--dry-run`)
  clones into `~/dabba/` (stores, get-only). Verified by inspecting
  that tree; `~/tool-workplace/` should be untouched.
- L6 real get + build (`bash layers/layer-6.sh` without `--dry-run`)
  creates `~/tool-workplace/` if absent, clones/fetches and
  fast-forwards each declared tool workspace, then runs its discovered
  `setup`/`install`.
  Separable from the base env. Verified by inspecting
  `~/tool-workplace/` and each tool's own post-install state.
- `~/.pre-nix-rc` / `~/.post-nix-rc` shell behaviour requires an
  interactive shell on an activated machine — there is no
  evaluation-time check for it.

The per-layer rerun chain for live-only validation is the same one
documented under Conventions §"Day-2 update flows"; chase the
layer that owns what changed rather than re-running everything.

## Non-obvious invariants

- **envKind branching happens inside `home/home.nix`**, not by
  swapping entry files. Keep it that way — the single-entry design is
  what makes env-verify's union-of-configs approach work.
- **Tier 2 requires an external provider on excluded envs.** Adding a
  tier-2 package without also wiring Layer 4 (or Layer 1) to install
  its binary breaks `nix run .#env-verify` on that envKind.
- **Binary name ≠ package name.** env-verify looks up
  `meta.mainProgram`. Before assuming a tier-2 handoff works, confirm
  the package's main program name matches what the external installer
  produces on PATH.
- **A workspace's scoped runtime is not a tiered package.** A runtime
  pinned with a single workspace (via its flake or `.tool-versions`) is
  never added to a tier; only the managers (`direnv`, `mise`) are tier 1.
  See "Workspace runtimes — global or scoped."
- **`~/.pre-nix-rc` and `~/.post-nix-rc` are the only non-nix → nix
  shell bridge.** Any other shell-init hack will drift.
- **`~/.config/tmux/local.d/` is the only way a layer adds tmux
  config.** See "tmux drop-in bridge"; editing `tmux/tmux.conf` for
  one machine's tool leaks it into every machine.
- **`layers/test-flake.sh`** evaluates the flake without building — use
  it as the first check after any flake edit.
- **Layers never set up cloud file storage.** No layer creates a
  symlink, mounts a remote, or assumes a cloud-store name. Any cloud
  store (OneDrive, Google Drive, …) is wired by the operator, by hand,
  under `~/dabba/` — per `setup-manual-notes.md`. This keeps the public
  and private L5s identical on the cloud-storage axis: both do nothing.

## Agent Development

```yaml
kdevkit:
  code_review:
    reviewer: host-native
    threshold: 70
    authority: hard-stop
    retry_budget: 2
```

## Conventions

- Branch naming: short, purpose-first (e.g. `feature-build-layers`,
  `claude-code-internalize`). L1 and L2 scripts accept `--branch`
  / `--env-branch` so feature branches can be bootstrapped
  end-to-end. L5 pins stores to default branches via inline
  `{ ... }` blocks in `layers/layer-5.sh` (and
  `desktop-layers/layer-5.sh` in the private repo); L6 does the same
  for tool workspaces in `layers/layer-6.sh` (and
  `desktop-layers/layer-6.sh`) — one block per entry, hand-edited when
  adding a new one.
- Conventional-commit style messages.
- Feature design docs in `.kdevkit/feature/<name>.md`; active ones in
  `.kdevkit/feature/wip/`.
- Day-2 update flows (each layer re-runs independently; chase the
  layer that owns what changed):
  - `env` flake / `home.nix` edits: `layers/test-flake.sh` →
    `layers/layer-3-<target>.sh`.
  - kelasa-specific env-repo post-nix content (site-managed tools,
    aliases, `~/.post-nix-rc`):
    `desktop-layers/layer-4-<envKind>.sh` (in the kelasa env repo).
  - L5 store changes:
    `desktop-layers/layer-5.sh` on kelasa, else `layers/layer-5.sh`.
  - L6 tool-workspace changes:
    `desktop-layers/layer-6.sh` on kelasa, else `layers/layer-6.sh`.
  - A specific project workspace recipe (L7, on demand only):
    `cd ~/workplace/<project> && projects/workplace-setup.sh`
    from inside the envKind repo with project recipes.
  Multi-area changes: pull the relevant repos with `git pull --ff-only`,
  then re-run L3 → L4 → L5 → L6 in that order.
