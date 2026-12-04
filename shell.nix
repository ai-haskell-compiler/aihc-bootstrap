# nix-shell --pure: the shell of default.nix.
{pkgs ? import ./nix/pkgs.nix {}}: (import ./default.nix {inherit pkgs;}).shell
