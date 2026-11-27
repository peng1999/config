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
