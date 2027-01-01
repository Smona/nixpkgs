# Flake library (self.lib.*), the flake-level analog of
# pkgs.lib: pure helpers usable from any module.
{ ... }:
{
  flake.lib.overlayJsonFile = import ../lib/overlay-json-file.nix;
}
