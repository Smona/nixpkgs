# My standard user & system configurations
{ den, lib, ... }:
{
  # alternate usernames
  den.aspects.mel.includes = [ den.aspects.smona ];
  den.aspects.smona = { host, ... }: {
    user = {
      description = "Mel Bourgeois";
    };

    includes =
      with den.aspects;
      [
        den.batteries.primary-user

        # shell config
        shells
        git
        vim
        emacs
        tmux
        pi
        paseo
        nix

        # Terminal themes (tmux, oh-my-posh, btop, ...) need this on
        # non-graphical systems too.
        catppuccin

        # peripherals
        keychron
        zsa
        lilnasx
        embedded-dev
      ]
      ++ (lib.lists.optionals host.isGraphical [
        fonts
        gaming
        desktop
        gui
        music-production

        # GUI apps
        vicinae
        _1password
        thunderbird
        firefox
        kitty
      ]);

    # Home Manager configuration shared between Linux & Darwin.
    # As much stuff as possible should go in here, but some things are
    # necessarily different between the two platforms.
    homeManager =
      {
        pkgs,
        lib,
        config,
        ...
      }:
      {
        options = with lib; {
          pkgsCompat = mkOption {
            type = types.pkgs;
            default = pkgs;
            description = ''
              A version of nixpkgs which lags behind the main package set, to preserve
              compatibility with non-NixOS installs on distributions that have slower
              release cycles (e.g. Ubuntu).

              This is especially necessary for packages which integrate closely with the
              system-supplied desktop environment (e.g. gnome extensions), but can come
              up in other cases as well.
            '';
          };

          # Declared here (not in the wlroots aspect) because several
          # aspects set these unconditionally; values are only consumed
          # when a wlroots compositor is selected.
          smona.wlroots = {
            primaryMonitor = mkOption {
              description = "Which monitor ID represents the 'primary' monitor.";
              type = types.str;
            };
            execStart = mkOption {
              description = "Extra commands to spawn once when the wlroots session starts.";
              type = types.listOf types.str;
              default = [ ];
            };
            execAlways = mkOption {
              description = "Extra commands to spawn on every wlroots session reload.";
              type = types.listOf types.str;
              default = [ ];
            };
            sessionMenuCommand = mkOption {
              description = "Command spawned by Mod+Shift+e to open the session menu.";
              type = types.unique {
                message = "smona.wlroots.sessionMenuCommand may only be set by one module.";
              } (types.listOf types.str);
              default = [ ];
            };
            notificationsCommand = mkOption {
              description = "Command spawned by Mod+m to toggle the notifications panel.";
              type = types.unique {
                message = "smona.wlroots.notificationsCommand may only be set by one module.";
              } (types.listOf types.str);
              default = [ ];
            };
            lockCommand = mkOption {
              description = "Shell-specific lock command, will run after 1password --lock.";
              type = types.unique {
                message = "smona.wlroots.lockCommand may only be set by one module.";
              } types.str;
              default = "";
            };
            screenOnCommand = mkOption {
              description = "Shell-specific command to power monitors back on.";
              type = types.unique {
                message = "smona.wlroots.screenOnCommand may only be set by one module.";
              } types.str;
              default = "";
            };
            screenOffCommand = mkOption {
              description = "Shell-specific command to power monitors off.";
              type = types.unique {
                message = "smona.wlroots.screenOffCommand may only be set by one module.";
              } types.str;
              default = "";
            };
            keyBinds = mkOption {
              description = "Extra shell-specific keybindings to add to the wlroots session.";
              type = types.listOf (types.attrsOf types.anything);
              default = [ ];
            };
          };
        };

        config = {
          home.language.base = "en_US.UTF-8";

          # Set vim as default editor for quick stuff
          home.sessionVariables =
            let
              editor = "vim";
            in
            {
              VISUAL = editor;
              EDITOR = editor;
              GIT_EDITOR = editor;
            };

          programs.ssh = {
            enable = true;
            includes = [ "~/.ssh/config.local" ];
            # All the default config values are already OpenSSH's built-in
            # defaults, so there's nothing to keep.
            enableDefaultConfig = false;
          };

          # Services
          services.syncthing.enable = true;

          # Let Home Manager install and manage itself.
          programs.home-manager.enable = true;
        };
      };

    # Linux-only home-manager configuration shared across personal computers.
    hmLinux = { config, pkgs, ... }: {
      targets.genericLinux.enable = true;

      home.packages = with pkgs; [
        # Programming languages
        gcc # required to compile some packages, e.g. emacsqlite

        # system tools
        dmidecode
        wireplumber
        appimage-run
        usbutils
        pciutils
      ];

      # Services
      services.keybase.enable = true;

      programs.gpg.enable = true;

      services.gpg-agent.enable = true;
      # Source: https://discourse.nixos.org/t/cant-get-gnupg-to-work-no-pinentry/15373/2
      services.gpg-agent.pinentry.package = pkgs.pinentry-gnome3;

      # Automatically start/stop/restart services when their configuration changes
      systemd.user.startServices = "sd-switch";
    };

    # Darwin-only home-manager configuration shared across personal computers.
    hmDarwin = { pkgs, ... }: {
      home.packages = with pkgs; [
        colima
        vlc-bin
      ];

      # Copy nix-installed applications to the Applications directory rather than linking them,
      # since this apparently works more reliably
      targets.darwin.copyApps.enable = true;
      targets.darwin.linkApps.enable = false;

      # You should not change this value, even if you update Home Manager. If you do
      # want to update the value, then make sure to first check the Home Manager
      # release notes.
      home.stateVersion = "24.05"; # Please read the comment before changing.
    };

    # System configuration that can be shared between nix-darwin & NixOS.
    os = { pkgs, ... }: {
      home-manager.useGlobalPkgs = true;
      home-manager.useUserPackages = true;
      # Automatically backup existing files
      home-manager.backupFileExtension = "bk";

      # Configure the system-wide /etc/zshrc, and install zsh for root on linux.
      # Note that this is required on darwin, since it loads the nix-darwin environment in the default shell on macos.
      programs.zsh.enable = true;

      time.timeZone = lib.mkDefault "America/Denver";

      # Bare minimum toolkit at the system level
      environment.systemPackages = with pkgs; [
        git
        vim
      ];
    };

    nixos =
      {
        pkgs,
        lib,
        user,
        ...
      }:
      {
        options.smona = with lib; {
          primaryMonitor = mkOption {
            description = "Which monitor ID represents the 'primary' monitor.";
            type = types.str;
          };
          wallpaper = mkOption {
            description = "Image to use as the system-wide wallpaper.";
            type = types.path;
          };
        };

        config = {
          # Select internationalisation properties.
          i18n.defaultLocale = "en_US.UTF-8";

          # We don't need to install X11. We are so wayland!!
          # services.xserver.enable = true;
          # Configure keymap in X11
          services.xserver.xkb = {
            layout = "us";
            variant = "dvorak";
          };

          # Configure console keymap
          console.keyMap = "dvorak";

          # Set up zsh as the default user shell
          users.defaultUserShell = pkgs.zsh;

          powerManagement.cpuFreqGovernor = lib.mkForce "schedutil";

          # Enable sound with pipewire.
          security.rtkit.enable = true;
          services.pulseaudio.enable = false;
          services.pipewire = {
            enable = true;
            alsa.enable = true;
            alsa.support32Bit = true;
            pulse.enable = true;
            extraConfig.pipewire = {
              "10-clock-rate" = {
                # enable high sample rate playback
                "context.properties" = {
                  "default.clock.allowed-rates" = [
                    44100
                    48000
                    88200
                    96000
                    176400
                    192000
                  ];
                };
              };
            };

            # use the example session manager (no others are packaged yet so this is enabled by default,
            # no need to redefine it in your config for now)
            #media-session.enable = true;
          };

          # Packages installed in the system profile
          environment.systemPackages = with pkgs; [
            nautilus
          ];
          # Enable file previews for nautilus with spacebar.
          services.gnome.sushi.enable = true;

          # Define a user account. Don't forget to set a password with ‘passwd’.
          users.users.${user.userName} = {
            extraGroups = [
              "video"
              "input"
            ];
          };

          # Some programs need SUID wrappers, can be configured further or are
          # started in user sessions.
          # programs.mtr.enable = true;
          # programs.gnupg.agent = {
          #   enable = true;
          #   enableSSHSupport = true;
          # };

          programs.kdeconnect.enable = true;

          # Required for fx_cast, and possibly geoclue
          services.avahi = {
            enable = true;
            nssmdns4 = true;
          };

          # Set the system timezone automatically
          services.automatic-timezoned.enable = true;

          services.tailscale.enable = true;
        };
      };
  };
}
