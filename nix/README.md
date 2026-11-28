# Home Manager

此目录是 `in1.zyk999.top` 上 `root` 账户的独立 Home Manager flake。依赖版本由 `flake.lock` 固定。Home Manager 的默认配置目录指向 `/root/.dotfiles/nix`。

在服务器上更新部署只需运行：

```sh
cd /root/.dotfiles
git pull --ff-only
home-manager switch
```

查看历史版本用 `home-manager generations`，回到上一代用 `home-manager switch --rollback`。回滚会恢复该代锁定的软件包、服务定义和加密配置。

新机器首次启动时，先安装 Nix，并将这台机器的 age 私钥安装到 `/root/.config/sops/age/keys.txt`，权限为 `0600`。该私钥对应的公钥须列在 `.sops.yaml` 中。克隆到 `/root/.dotfiles` 后运行一次：

```sh
cd /root/.dotfiles
loginctl enable-linger root
NIX_CONFIG='extra-experimental-features = nix-command flakes' \
  nix run './nix#home-manager' -- switch --flake './nix#root'
```

Caddy 首次用 TCP 80 完成 HTTP-01。证书签出后，systemd 会重试并启动 AnyTLS。

## Rex Server

Rex 由 `root` 的 systemd 用户服务运行。客户端可以添加 `ssh://root@in1.zyk999.top`，或运行：

```sh
rex -S ssh://root@in1.zyk999.top ls
```

## sing-box AnyTLS

`in1.zyk999.top:443` 提供 AnyTLS。客户端使用系统信任链验证 Let’s Encrypt 证书，旧配置可移除 `tls.certificate_public_key_sha256`。Caddy 在本机签发和续期证书。

Python 项目 `singbox-config` 是配置策略的来源。此仓库中的 `secrets/in1-anytls.enc.json` 是已发布的 SOPS 加密快照。Home Manager 通过 sops-nix 解密，服务以 `0400` 的运行时文件读取配置。

策略或密码变化时，先发布新的 Python API，再在持有 API 凭据的管理机器上生成新的加密快照。以下命令从此仓库根目录执行，`API_SECRET_FILE` 指向保存现有 `API_SECRET` 的文件，文件内容末尾无需换行。

```sh
cd nix
set -o pipefail
certificate=/root/.local/state/caddy-anytls/certificates/acme-v02.api.letsencrypt.org-directory/in1.zyk999.top/in1.zyk999.top
snapshot=$(mktemp)
curl --fail --silent --show-error --get --data-urlencode "secret@${API_SECRET_FILE:?}" \
  https://singbox.pg999w.cn/v1/singbox/configs/proxy \
  | jq -ce --arg cert "$certificate" \
      '(.inbounds[] | select(.tag == "anytls-in").tls) +=
        {certificate_path: ($cert + ".crt"), key_path: ($cert + ".key")}' \
  | sops --config .sops.yaml encrypt --filename-override secrets/in1-anytls.enc.json \
      --input-type binary --output-type json > "$snapshot" \
  && mv "$snapshot" secrets/in1-anytls.enc.json
```

提交并推送密文后，在 in1 用上面的两条部署命令应用。
