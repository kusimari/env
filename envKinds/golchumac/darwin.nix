{ self, user }:
{ ... }: {
  # Determinate Nix installer manages the nix daemon
  nix.enable = false;
  programs.zsh.enable = true;

  system = {
    configurationRevision = self.rev or self.dirtyRev or null;
    stateVersion = 4;
  };

  nixpkgs.hostPlatform = "aarch64-darwin";

  # Set machine hostname to golchumac (mirroring kusibantu)
  networking.hostName = "golchumac";
  networking.computerName = "golchumac";

  homebrew = {
    enable = true;
    user = "${user}";
    # Preserve App Store and manual installs
    onActivation.cleanup = "none";
    onActivation.autoUpdate = true;
    casks = [
      "google-chrome"
      "visual-studio-code"
      "raycast"
    ];
  };

  security.pam.services.sudo_local.touchIdAuth = true;
  security.pam.services.sudo_local.reattach = true;
}
