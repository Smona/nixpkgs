# Configuration for Paseo, the agentic development environment for
# orchestrating coding agents from desktop & mobile.
# https://github.com/getpaseo/paseo

{ inputs, ... }:
{
  den.aspects.paseo.nixos = { user, pkgs, ... }: {
    imports = [ inputs.paseo.nixosModules.default ];

    environment.systemPackages = [ inputs.paseo.packages.${pkgs.stdenv.hostPlatform.system}.desktop ];

    services.paseo = {
      enable = true;
      user = user.userName;
      listenAddress = "100.110.105.8";
      relay.enable = false; # direct connections only
    };
  };
}
