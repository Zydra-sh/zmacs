# Without flakes: nix-build -A package (or -A check).
{
  pkgs ? import <nixpkgs> { },
}:
import ./nix/zmacs.nix { inherit pkgs; }
