# Home Manager

此目录是 `in1.zyk999.top` 上 `root` 账户的独立 Home Manager flake。Nixpkgs 和 Home Manager 使用配套的 26.05 分支，Rex 使用官方 snapshot flake。依赖版本由 `flake.lock` 固定。

把仓库放到服务器后，在仓库根目录以 `root` 运行以下命令构建配置。

```sh
nix --extra-experimental-features 'nix-command flakes' \
  build --no-link './nix#homeConfigurations."root@in1".activationPackage'
```

需要应用配置时，用锁文件中的 Home Manager 运行 `switch`。

```sh
NIX_CONFIG='extra-experimental-features = nix-command flakes' nix run \
  './nix#home-manager' -- switch --flake './nix#root@in1'
```

更新依赖时，先运行 `nix --extra-experimental-features 'nix-command flakes' flake update --flake ./nix`，再重新构建并提交锁文件。保持 `home.stateVersion` 为首次使用的版本。

## Rex Server

Rex 由 `root` 的 systemd 用户服务运行，通过已有的 SSH 连接访问。首次部署时执行 `loginctl enable-linger root`，让服务开机启动并在登出后保持运行。可在 Rex 客户端添加 `ssh://root@in1.zyk999.top`，或运行以下命令列出会话。

```sh
rex -S ssh://root@in1.zyk999.top ls
```

## sing-box AnyTLS

`anytls.nix` 定义 `in1.zyk999.top:443` 的 TCP 入站，出站为 `direct`，域名通过 Cloudflare DoH 解析 IPv4。使用 sing-box 客户端时，TLS `server_name` 填 `in1.zyk999.top`，保持 `insecure = false`，并将下面命令的输出填入 `tls.certificate_public_key_sha256`。

```sh
openssl x509 -in nix/certs/in1-anytls.pem -pubkey -noout \
  | openssl pkey -pubin -outform der \
  | openssl dgst -sha256 -binary | openssl enc -base64
```

`nix/secrets/in1.yaml` 保存 SOPS 加密的 AnyTLS 密码和 TLS 私钥。`nix/.sops.yaml` 列出管理端和服务器两个 age 公钥。两台机器各自保管权限为 `0600` 的 `~/.config/sops/age/keys.txt`，并将私钥备份到安全位置。

在 Mac 上可以把当前 AnyTLS 密码直接复制到剪贴板。

```sh
SOPS_AGE_KEY_FILE="$HOME/.config/sops/age/keys.txt" \
  sops decrypt --output-type json nix/secrets/in1.yaml \
  | jq -j '.anytls_password' | pbcopy
```

轮换密码时，从仓库根目录执行 `cd nix`，然后运行以下命令。在编辑器中只修改 `anytls_password` 并保存。提交加密后的 `secrets/in1.yaml`，让服务器拉取并执行上面的 Home Manager `switch`。

```sh
SOPS_AGE_KEY_FILE="$HOME/.config/sops/age/keys.txt" sops edit secrets/in1.yaml
```

应用后在服务器上执行 `systemctl --user restart sops-nix.service`，再执行 `systemctl --user restart sing-box-anytls.service`。服务启动前会把解密后的密码填入运行目录中的 JSON，并用同一个 sing-box 二进制执行 `check`。更换证书公钥时，一并更新加密的私钥和客户端指纹。
