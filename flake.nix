{
  description = "A Haskell interpreter in C99 that bootstraps AIHC from a C compiler";

  # AIHC and its libraries are submodules, and the nixpkgs of this flake is
  # the one that AIHC pins (nix/pkgs.nix): there is no input to update.
  inputs.self.submodules = true;

  outputs = {self}: let
    systems = ["aarch64-darwin" "x86_64-linux" "aarch64-linux"];
    forAllSystems = f:
      builtins.listToAttrs (map (system: {
          name = system;
          value = f (import ./nix/pkgs.nix {inherit system;});
        })
        systems);
    perSystem = forAllSystems (pkgs: import ./nix/outputs.nix {inherit pkgs;});
    pick = attr: builtins.mapAttrs (_: outputs: outputs.${attr}) perSystem;
  in {
    packages = pick "packages";
    apps = pick "apps";
    checks = pick "checks";
    devShells = pick "devShells";
    formatter = pick "formatter";
  };
}
