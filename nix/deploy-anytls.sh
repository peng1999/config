#!/usr/bin/env bash
set -euo pipefail
umask 077

cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.."
export NIX_CONFIG="${NIX_CONFIG:+$NIX_CONFIG"$'\n'"}extra-experimental-features = nix-command flakes"

state=/root/.local/state/sing-box-anytls
credential=/root/.config/sing-box-anytls/api-secret
certificate=/root/.local/state/caddy-anytls/certificates/acme-v02.api.letsencrypt.org-directory/in1.zyk999.top/in1.zyk999.top
target=$state/config.json
test -s "$credential"
test -s "$certificate.crt"
test -s "$certificate.key"

mkdir -p -m 700 "$state"
exec 9>"$state/deploy.lock"
flock 9
staging=$(mktemp -d "$state/deploy.XXXXXX")
trap 'rm -rf -- "$staging"' EXIT

nix build --no-link --no-update-lock-file './nix#homeConfigurations."root@in1".activationPackage'
sing_box=$(nix build --no-link --print-out-paths --no-update-lock-file './nix#sing-box')/bin/sing-box
curl --disable --fail --silent --show-error --proto '=https' --connect-timeout 10 --max-time 30 \
  --retry 2 --retry-max-time 25 \
  --get --data-urlencode "secret@$credential" \
  --output "$staging/download.json" https://singbox.pg999w.cn/v1/singbox/configs/proxy

python3 - "$staging/download.json" "$staging/config.json" "$certificate" <<'PYTHON'
import json
import sys
from pathlib import Path

source, destination, certificate = sys.argv[1:]
config = json.loads(Path(source).read_text())
[inbound] = [entry for entry in config["inbounds"] if entry["tag"] == "anytls-in"]
if inbound["type"] != "anytls" or not inbound["tls"]["enabled"]:
    raise ValueError("invalid AnyTLS inbound")
inbound["tls"].update(certificate_path=certificate + ".crt", key_path=certificate + ".key")
Path(destination).write_text(json.dumps(config) + "\n")
PYTHON
"$sing_box" check -c "$staging/config.json"

if [[ -f $target ]]; then
  cp -- "$target" "$staging/previous.json"
fi
mv -f -- "$staging/config.json" "$target"
if ! nix run './nix#home-manager' -- switch --flake './nix#root@in1' ||
  ! systemctl --user restart sing-box-anytls.service ||
  ! systemctl --user is-active --quiet sing-box-anytls.service; then
  if [[ -f $staging/previous.json ]]; then
    mv -f -- "$staging/previous.json" "$target"
    systemctl --user restart sing-box-anytls.service
  else
    rm -f -- "$target"
  fi
  exit 1
fi
