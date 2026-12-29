# Shared configs included by all wlroots compositors (Hyprland, Niri, Sway),
# including desktop shell selection.

{
  den,
  inputs,
  lib,
  ...
}:
{
  den.aspects.wlroots = { host, ... }: {
    includes =
      with den.aspects;
      # Desktop shells are only relevant for wlroots compositors since gnome
      # provides its own.
      (lib.lists.optional (host.desktop.shell == "noctalia") noctalia)
      ++ (lib.lists.optional (host.desktop.shell == "custom") custom-shell);

    hmLinux =
      {
        config,
        lib,
        pkgs,
        ...
      }:

      let
        cmd = import ./_system-commands { inherit pkgs inputs; };
        commonOptions = import ./_common.nix { inherit pkgs inputs config; };
        cfg = config.smona.wlroots;
      in
      {
        imports = [ inputs.wayland-pipewire-idle-inhibit.homeModules.default ];

        # `smona.wlroots` options are declared in den.aspects.smona.
        config = {
          home.packages = with pkgs; [
            inotify-tools
            wofi
            wl-clipboard
            # Needed for flameshot
            grim
            slurp
            playerctl
            rofimoji
            fusuma

            cmd.tao
          ];

          # Keeps track of media players so playerctl always acts on the most
          # recently active one.
          services.playerctld.enable = true;

          # inhibit idle lock when playing media, regardless of source
          # NOTE: this will inhibit locking when music is playing. This is a quick fix, but it
          # would be better to continue locking & screen blanking when music is playing, but provide
          # music controls on the lock screen and disable suspend instead. locking should still be fully
          # disabled when videos are playing.
          # TODO: move to custom-shell if confirmed unnecessary on noctalia
          services.wayland-pipewire-idle-inhibit = {
            enable = true;
            systemdTarget = "graphical.target";
            settings = {
              verbosity = "INFO";
              idle_inhibitor = "wayland";
            };
          };

          services.hypridle = {
            enable = true;
            settings = {
              general = {
                lock_cmd = commonOptions.lock;
                before_sleep_cmd = commonOptions.lock;
              };
              listener = [
                {
                  timeout = 240;
                  # Locking should come before screen off to prevent FOIC (flash of insecure content)
                  on-timeout = commonOptions.lock;
                }
                {
                  timeout = 480;
                  on-timeout = cfg.screenOffCommand;
                  on-resume = cfg.screenOnCommand;
                }
                # FIXME: re-enable on laptop but not desktop
                # {
                #   timeout = 600;
                #   on-timeout = "systemctl suspend-then-hibernate";
                # }
              ];
            };
          };
        };
      };

    nixos =
      {
        config,
        lib,
        pkgs,
        ...
      }:
      {
        config = {
          environment.sessionVariables = {
            # Force electron apps to run in wayland natively. This is required for
            # them to display on scaled monitors without getting blurry.
            ELECTRON_OZONE_PLATFORM_HINT = "wayland";
          };

          services.dbus.enable = true;
          # Location service provider, required for gammastep
          services.geoclue2.enable = true;

          hardware.bluetooth.enable = true;

          xdg.portal = {
            enable = true;
            # fix GTK theming in hyprland
            extraPortals = [ pkgs.xdg-desktop-portal-gnome ];
            wlr.enable = true;
          };

          # Enable a keyring service and password UI for non-gnome environments
          # https://discourse.nixos.org/t/login-keyring-did-not-get-unlocked-hyprland/40869/8?u=smona
          services.gnome.gnome-keyring.enable = true;
          programs.seahorse.enable = true;
          security.pam.services.gdm-password.enableGnomeKeyring = true;

          # Auto-mount (and unmount) removable drives
          services.devmon.enable = true;
          services.gvfs.enable = true;
          services.udisks2.enable = true;
        };
      };
  };
}
