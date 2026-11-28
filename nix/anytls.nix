{ lib, pkgs, ... }:

let
  singBox = lib.getExe pkgs.sing-box;
  configFile = "/root/.local/state/sing-box-anytls/config.json";
in
{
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
      After = [ "caddy-anytls.service" ];
      ConditionPathExists = configFile;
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
