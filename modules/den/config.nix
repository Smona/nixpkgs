{
  inputs,
  den,
  lib,
  ...
}:

{
  imports = [ inputs.den.flakeModule ];

  den.schema = {
    user = {
      classes = lib.mkDefault [ "homeManager" ];
    };

    # Host-only options: homes read these through their (possibly external)
    # host, never directly, so they are not declared on den.schema.home.
    host =
      {
        host,
        lib,
        config,
        ...
      }:
      {
        config = {
          # Linux needs a compositor, darwin is always graphical.
          isGraphical = lib.mkDefault (
            if (lib.systems.elaborate host.system).isLinux then host.desktop.compositor != "none" else true
          );

          includes = [
            # Allow my own user to configure nixos options across all hosts.
            (den.batteries.user-aspects {
              users = [
                "mel"
                "smona"
              ];
            })
          ];
        };

        options = {
          # This uses an enum since having multiple enabled at once can cause
          # issues (e.g. running multiple xdg-desktop portals or PAM agents).
          desktop.compositor = lib.mkOption {
            description = "Which desktop environment / compositor to enable for this host.";
            type = lib.types.enum [
              "none"
              "gnome"
              "hyprland"
              "niri"
              "sway"
            ];
            default = "none";
          };
          desktop.shell = lib.mkOption {
            description = "Which UI shell / panel suite to run on top of the compositor.";
            type = lib.types.enum [
              "none"
              "custom"
              "noctalia"
            ];
            default = "none";
          };

          isGraphical = lib.mkOption {
            description = "Whether this system supports GUI functionality";
            type = lib.types.bool;
          };
        };
      };
  };

  den.default = {
    includes = [
      den.batteries.define-user
      den.batteries.hostname
    ];

    # Setting consistent global stateVersion defaults, using the oldest
    # stateVersion in the repo.
    #
    # Before changing these values read their documentation
    # (e.g. man configuration.nix or on https://nixos.org/nixos/options.html),
    # and perform any necessary migrations on all hosts.
    nixos.system.stateVersion = lib.mkDefault "22.05";
    homeManager.home.stateVersion = lib.mkDefault "22.05";
    darwin.system.stateVersion = lib.mkDefault 4;
  };
}
