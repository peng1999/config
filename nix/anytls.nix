{ config, lib, pkgs, ... }:

let
  singBox = lib.getExe pkgs.sing-box;
  passwordFile = config.sops.secrets.anytls_password.path;
  baseConfig = (pkgs.formats.json { }).generate "sing-box-anytls-base.json" {
    dns = {
      servers = [
        {
          type = "https";
          tag = "cloudflare";
          server = "1.1.1.1";
        }
      ];
      strategy = "ipv4_only";
    };
    inbounds = [
      {
        type = "anytls";
        tag = "anytls-in";
        listen = "0.0.0.0";
        listen_port = 443;
        users = [ { name = "pgw"; } ];
        tls = {
          enabled = true;
          certificate_path = "${./certs/in1-anytls.pem}";
          key_path = config.sops.secrets.anytls_tls_key.path;
        };
      }
    ];
    outbounds = [
      {
        type = "direct";
        tag = "direct";
      }
    ];
    route = {
      final = "direct";
      auto_detect_interface = true;
    };
  };

  prepareConfig = pkgs.writeShellScript "prepare-sing-box-anytls" ''
    set -eu
    umask 077
    temporary=$(${pkgs.coreutils}/bin/mktemp "$RUNTIME_DIRECTORY/config.XXXXXX")
    trap '${pkgs.coreutils}/bin/rm -f -- "$temporary"' EXIT
    ${lib.getExe pkgs.jq} --rawfile password ${lib.escapeShellArg passwordFile} \
      'if $password == "" then error("AnyTLS password is empty") else .inbounds[0].users[0].password = $password end' \
      ${baseConfig} > "$temporary"
    ${singBox} check -c "$temporary"
    ${pkgs.coreutils}/bin/mv -f -- "$temporary" "$RUNTIME_DIRECTORY/config.json"
  '';
in
{
  sops = {
    age.keyFile = "/root/.config/sops/age/keys.txt";
    defaultSopsFile = ./secrets/in1.yaml;
    secrets = {
      anytls_password = { };
      anytls_tls_key = { };
    };
  };

  systemd.user.services.sing-box-anytls = {
    Unit = {
      Description = "sing-box AnyTLS inbound";
      Requires = [ "sops-nix.service" ];
      After = [ "sops-nix.service" ];
    };
    Service = {
      ExecStartPre = prepareConfig;
      ExecStart = "${singBox} run -c %t/sing-box-anytls/config.json";
      Restart = "on-failure";
      RestartSec = 5;
      RuntimeDirectory = "sing-box-anytls";
      RuntimeDirectoryMode = "0700";
      UMask = "0077";
    };
    Install.WantedBy = [ "default.target" ];
  };
}
