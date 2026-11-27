{
  inputs.nixpkgs.url = "https://channels.nixos.org/nixpkgs-unstable/nixexprs.tar.zst";

  outputs =
    {
      self,
      nixpkgs,
      flake-utils,
    }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "aarch64-darwin"
      ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
    in
    {
      packages = forAllSystems (pkgs: {
        default = pkgs.leanPackages.buildLakePackage {
          pname = "website";
          version = "0.1";
          src = self;
          lakeHash = "sha256-4QS2b22KZ93zYHhAlRxAN42GO/Z8S1dJfC4Zk77Ybdw=";
          overrideLakeDepsAttrs = _: {
            # Background maintenance can recreate .git files after fetchLakeDeps removes them.
            preBuild = ''
              git config --file "$TMPDIR/.gitconfig" maintenance.auto false
            '';
          };
          postBuild = ".lake/build/bin/build-site";
          installPhase = ''
            runHook preInstall
            cp -r _site $out
            runHook postInstall
          '';
        };
      });
      formatter = forAllSystems (pkgs: pkgs.nixfmt-tree);
    };
}
