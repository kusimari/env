# Manual setup notes

Steps the layer scripts (L0–L7) deliberately do **not** automate —
interactive auth, per-machine secrets, one-off remotes, cloud file
storage. The layered rebuild itself (L1–L6 via `layer-run`, L7 via
`workplace-setup.sh`) is documented in `README.md`.

## Cloud file storage — wire it manually under `~/dabba/`

Layer scripts never set up cloud file storage (no symlink, no mount,
no naming assumptions). Wire any store — Google Drive, OneDrive, SSHFS,
or anything else — by hand under `~/dabba/`, under any name. Two options:

- **rclone** (when the backend supports it): `rclone-env add`
  (interactive auth), then `rclone-env mount <remote>: ~/dabba/<name>`.
- **client installable + symlink**: install/sign in to the vendor
  client, then `ln -s <client-mount-path> ~/dabba/<name>` (e.g. macOS
  OneDrive under `~/Library/CloudStorage/OneDrive-<tenant>`).

## Antigravity (`agy`) Google Family Authentication

On `golchumac`, the Google Antigravity CLI (`agy`) is installed via Nix.
To authenticate with her Google Family account:

1. Open Terminal or Alacritty.
2. Run:
   ```bash
   agy auth login
   ```
3. Complete the Google browser login using her Google account (added as family in Google).
4. Verify authentication status:
   ```bash
   agy status
   ```
