{
  home = {
    username = "root";
    homeDirectory = "/root";

    # Keep this at the release used to initialize this home configuration.
    stateVersion = "26.05";
  };

  services.rex.enable = true;
  programs.rex.sshGuard = false;
}
