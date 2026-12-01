{ den, lib, ... }:
{
  den.aspects.work = {
    includes = [ (den.batteries.unfree [ "slack" ]) ];

    homeManager =
      { config, pkgs, ... }:
      let
        my-slack = (config.lib.nixGL.wrap pkgs.slack);
      in
      {
        home.packages = [ my-slack ];

        # I like to have slack installed everywhere, but only auto-start it on work machines
        systemd.user.services.slack = lib.mkIf config.roles.work {
          Unit.Description = "Slack desktop application";
          Install.WantedBy = [ "graphical-session.target" ];
          Service = {
            ExecStart = "${my-slack}/bin/slack";
            Restart = "on-failure";
            RestartSec = 2;
          };
        };

        # Work binary caches
        nix.settings = lib.mkIf config.roles.work {
          substituters = [ "https://cobalt-ai.cachix.org" ];
          trusted-public-keys = [
            "cobalt-ai.cachix.org-1:2c3JBnK1SS1AqZWgz+pus6h9453WOb7sBwEFSEOzXYI="
          ];
        };
      };

    darwin = { pkgs, ... }: {
      # Pin to dock
      system.defaults.dock.persistent-apps = [ "${pkgs.slack}/Applications/Slack.app" ];

      homebrew.casks = [
        # API clients for work
        "insomnia"
        "postman"
      ];
    };
  };
}
