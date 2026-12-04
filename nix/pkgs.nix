# The nixpkgs that AIHC pins (vendor/aihc/flake.lock), so that the tools of
# this repository change only with the commit of vendor/aihc, and are those
# that AIHC is built and released with.
{system ? builtins.currentSystem}: let
  lock = builtins.fromJSON (builtins.readFile ../vendor/aihc/flake.lock);
  locked = lock.nodes.${lock.nodes.root.inputs.nixpkgs}.locked;
  nixpkgs = builtins.fetchTarball {
    url = "https://github.com/${locked.owner}/${locked.repo}/archive/${locked.rev}.tar.gz";
    sha256 = locked.narHash;
  };
in
  import nixpkgs {
    inherit system;
    # As a flake's legacyPackages: no configuration of the user.
    config = {};
    overlays = [];
  }
