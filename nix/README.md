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

`in1.zyk999.top:443` 提供 AnyTLS，客户端使用系统信任链验证 Let’s Encrypt 证书。升级旧客户端配置时，移除 `tls.certificate_public_key_sha256`，保留域名、端口和密码。

Caddy 仅负责证书，使用 TCP 80 完成 HTTP-01 并自动续期。首次部署时先运行上面的 Home Manager `switch`，等 `caddy-anytls.service` 写出域名证书。AnyTLS 在本机配置文件就绪后启动。

把配置 API 已有的 `API_SECRET` 原样写入 `/root/.config/sing-box-anytls/api-secret`，文件权限为 `0600`，末尾不加换行。更新时，在服务器拉取仓库后运行：

```sh
./nix/deploy-anytls.sh
```

脚本在构建后从 `https://singbox.pg999w.cn/v1/singbox/configs/proxy` 拉取一次配置，填入本地证书路径，并用锁定的 sing-box 版本校验。应用后的配置保存在 `/root/.local/state/sing-box-anytls/config.json`，供服务重启时直接读取。轮换密码时，在 pgw-4 的 `singbox-config/secret.py` 修改 `ANYTLS_PROXY_PASSWORD`，重启配置 API，再在 in1 运行部署脚本。
