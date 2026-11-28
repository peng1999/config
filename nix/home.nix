{ config, ... }:

{
  home = {
    username = "root";
    homeDirectory = "/root";

    # Keep this at the release used to initialize this home configuration.
    stateVersion = "26.05";
  };

  programs.home-manager.enable = true;
  xdg.configFile."nix/nix.conf".text = "extra-experimental-features = nix-command flakes";
  xdg.configFile."home-manager".source =
    config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/.dotfiles/nix";

  services.rex.enable = true;
  programs.rex.sshGuard = false;
}
