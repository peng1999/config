{
  description = "Standalone Home Manager for root@in1";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";
    home-manager = {
      url = "github:nix-community/home-manager/release-26.05";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    rex = {
      url = "https://pkgs.superlogical.com/rex/nix/snapshot.tar.gz";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    {
      nixpkgs,
      home-manager,
      rex,
      ...
    }:
    {
      packages.x86_64-linux = {
        inherit (home-manager.packages.x86_64-linux) home-manager;
        inherit (nixpkgs.legacyPackages.x86_64-linux) sing-box;
      };

      homeConfigurations."root@in1" = home-manager.lib.homeManagerConfiguration {
        pkgs = nixpkgs.legacyPackages.x86_64-linux;
        modules = [
          rex.homeManagerModules.default
          ./home.nix
          ./anytls.nix
        ];
      };
    };
}
