{
  config,
  lib,
  pkgs,
  ...
}:

let
  singBox = lib.getExe pkgs.sing-box;
  encryptedConfig = ./secrets/in1-anytls.enc.json;
  # Changing generations changes the service's config path and restarts it.
  configName = "anytls-${builtins.hashFile "sha256" encryptedConfig}.json";
  configFile = config.sops.secrets.${configName}.path;
in
{
  sops.age.keyFile = "${config.home.homeDirectory}/.config/sops/age/keys.txt";
  sops.secrets.${configName} = {
    sopsFile = encryptedConfig;
    format = "binary";
  };

  systemd.user.services.caddy-anytls = {
    Unit.Description = "Caddy ACME certificate for in1 AnyTLS";
    Service = {
      ExecStart = "${lib.getExe pkgs.caddy} run --config ${./caddy-anytls.json}";
      StateDirectory = "caddy-anytls";
      StateDirectoryMode = "0700";
      UMask = "0077";
      Restart = "on-failure";
      RestartSec = 5;
    };
    Install.WantedBy = [ "default.target" ];
  };

  systemd.user.services.sing-box-anytls = {
    Unit = {
      Description = "sing-box AnyTLS inbound";
      Wants = [ "caddy-anytls.service" ];
      Requires = [ "sops-nix.service" ];
      After = [
        "caddy-anytls.service"
        "sops-nix.service"
      ];
    };
    Service = {
      ExecStartPre = "${singBox} check -c ${configFile}";
      ExecStart = "${singBox} run -c ${configFile}";
      Restart = "on-failure";
      RestartSec = 5;
      UMask = "0077";
    };
    Install.WantedBy = [ "default.target" ];
  };
}
