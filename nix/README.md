# Home Manager

此目录是 `in1.zyk999.top` 上 `root` 账户的独立 Home Manager flake。`home.nix` 仅设置用户名、主目录和初始兼容版本。Nixpkgs 和 Home Manager 使用配套的 26.05 分支，依赖版本由 `flake.lock` 固定。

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
