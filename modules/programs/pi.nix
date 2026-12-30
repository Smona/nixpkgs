# Configuration for the Pi coding agent harness

{ self, ... }:
{
  # TODO: re-evaluate if it's fixed
  # packages.little-coder = pkgs.buildNpmPackage rec {
  #   pname = "little-coder";
  #   version = "1.8.1";

  #   src = pkgs.fetchFromGitHub {
  #     owner = "itayinbarr";
  #     repo = pname;
  #     tag = "v${version}";
  #     hash = "sha256-8MY8BLimdZTFjPcXIdeAF484g1T0FVvjehrRtd+PuYM=";
  #   };
  #   npmDepsHash = "sha256-TmjIE/Iifj3rt/oVgfDxvIKoeVaOhfrlczQNA6UprA8=";
  #   dontNpmBuild = true;
  # };

  # TODO: add keybind for vterm-send-escape in vterm buffers
  # TODO: Currently unsupported on Darwin because bubblewrap doesn't
  # work there, and our sandboxing mechanism requires it.
  den.aspects.pi.hmLinux =
    {
      pkgs,
      config,
      ...
    }:
    let
      # TODO: install extensions declaratively
      pi-with-extensions = (
        pkgs.symlinkJoin {
          name = "pi-coding-agent";
          buildInputs = [ pkgs.makeWrapper ];
          paths = [ pkgs.pi-coding-agent ];
          postBuild = ''
            wrapProgram $out/bin/pi \
              --set NPM_CONFIG_PREFIX ${config.home.homeDirectory}/.pi/npm/ \
              --prefix PATH : ${
                pkgs.lib.makeBinPath [
                  pkgs.nodejs_latest
                ]
              }
          '';
        }
      );

      # Hardened sandbox to restrict pi agent to what it needs
      # can't use tmpfs for /tmp because that's how paseo injects extensions
      # TODO: install command-filtering extension to ask for sudo and other harmful commands
      safe-pi = pkgs.writeShellApplication {
        name = "pi";
        runtimeInputs = with pkgs; [
          bubblewrap
          util-linux
        ];
        text = ''
          HERE="$(realpath .)"
          if [ "$HERE" = "/" ] || [ "$HERE" = "$HOME" ]; then
              echo "refusing to sandbox $HERE (too broad)"; exit 1
          fi

          # Forward env vars typically set by `nix develop` / `nix-shell`
          # so toolchains and build flags survive --clearenv.
          forward=(
            IN_NIX_SHELL
            NIX_PATH NIX_STORE NIX_BUILD_TOP NIX_BUILD_CORES
            NIX_CFLAGS_COMPILE NIX_LDFLAGS
            PKG_CONFIG_PATH CMAKE_PREFIX_PATH
            LD_LIBRARY_PATH LIBRARY_PATH
            XDG_DATA_DIRS LOCALE_ARCHIVE SOURCE_DATE_EPOCH
            CC CXX LD CFLAGS CXXFLAGS LDFLAGS
          )
          nix_env_args=()
          for v in "''${forward[@]}"; do
              val="''${!v:-}"
              [ -n "$val" ] && nix_env_args+=(--setenv "$v" "$val")
          done

          # Expose git metadata for linked worktrees, where .git is a
          # file pointing outside $HERE (e.g. Paseo worktrees under
          # ~/.paseo/worktrees). Bind the worktree-specific gitdir and
          # the shared commondir read-write so status/commit/push work.
          # Note: commondir/objects is shared by design across worktrees;
          # other worktrees' checkouts, indexes and HEADs stay unbound.
          # No-op for plain checkouts / non-repos.
          extra_binds=()
          if [ -f "$HERE/.git" ]; then
              gitdir="$(sed -n 's/^gitdir: *//p' "$HERE/.git" | head -1)"
              case "$gitdir" in /*) ;; *) gitdir="$HERE/$gitdir" ;; esac
              gitdir="$(realpath -m "$gitdir")"
              if [ -d "$gitdir" ]; then
                  extra_binds+=(--bind "$gitdir" "$gitdir")
                  if [ -f "$gitdir/commondir" ]; then
                      common="$(sed -n '1p' "$gitdir/commondir")"
                      case "$common" in /*) ;; *) common="$gitdir/$common" ;; esac
                      common="$(realpath -m "$common")"
                      [ -d "$common" ] && [ "$common" != "$gitdir" ] \
                          && extra_binds+=(--bind "$common" "$common")
                  fi
              fi
          fi


          echo "Entering sandbox for $HERE"
          exec bwrap \
              --ro-bind /usr /usr \
              --ro-bind /bin /bin --ro-bind-try /sbin /sbin \
              --ro-bind /lib /lib --ro-bind /lib64 /lib64 \
              --ro-bind /etc /etc \
              --ro-bind-try /nix /nix \
              --ro-bind /run /run \
              --proc /proc \
              --dev /dev \
              --bind /tmp /tmp \
              --bind "${config.home.homeDirectory}/.pi" "${config.home.homeDirectory}/.pi" \
              --ro-bind-try "${config.home.homeDirectory}/.agents/skills" "${config.home.homeDirectory}/.agents/skills" \
              --bind "$HERE" "$HERE" \
              --ro-bind-try "$HOME/.gitconfig" "$HOME/.gitconfig" \
              --ro-bind-try "$HOME/.config/git/config" "$HOME/.config/git/config" \
              --ro-bind-try "$HOME/.gitconfig.local" "$HOME/.gitconfig.local" \
              "''${extra_binds[@]}" \
              --chdir "$HERE" \
              --unshare-all --share-net \
              --new-session \
              --die-with-parent \
              --cap-drop ALL \
              --clearenv \
              --setenv HOME "$HOME" \
              --setenv PATH "$PATH" \
              --setenv TERM "$TERM" \
              --setenv PS1 "sandbox\$ " \
              "''${nix_env_args[@]}" \
            ${pi-with-extensions}/bin/pi "$@"
        '';
      };
    in
    {
      # pi-rtk-optimizer config (npm package in ~/.pi/agent/settings.json).
      # showRewriteNotifications: false keeps the RTK rewrite notice hidden
      # while still rewriting bash commands via rtk. Changes made via the
      # extension's /rtk modal replace this symlink with a local file;
      # edit this instead so they survive a rebuild.
      home.file.".pi/agent/extensions/pi-rtk-optimizer/config.json".text = ''
        {
          "enabled": true,
          "mode": "rewrite",
          "guardWhenRtkMissing": true,
          "showRewriteNotifications": false,
          "outputCompaction": {
            "enabled": true,
            "stripAnsi": true,
            "readCompaction": {
              "enabled": false
            },
            "truncate": {
              "enabled": true,
              "maxChars": 12000
            },
            "sourceCodeFilteringEnabled": false,
            "preserveExactSkillReads": false,
            "sourceCodeFiltering": "none",
            "smartTruncate": {
              "enabled": false,
              "maxLines": 220
            },
            "aggregateTestOutput": true,
            "filterBuildOutput": true,
            "compactGitOutput": true,
            "aggregateLinterOutput": true,
            "groupSearchOutput": true,
            "trackSavings": true
          }
        }
      '';

      home.packages = [
        safe-pi
        self.packages.${pkgs.stdenv.hostPlatform.system}.pi-acp
        pkgs.rtk # for pi-rtk-optimizer, reduces tokens from bash commands
      ];

      # TODO: explain the sandbox the agent is running in to it in the system prompt.
      home.file.".pi/agent/models.json".text = ''
        {
          "providers": {
            "llamacpp": {
              "api": "openai-completions",
              "baseUrl": "http://192.168.0.25:57680/v1",
              "apiKey": "none",
              "models": [
                {
                  "id": "Qwen3.6-35B-A3B",
                  "name": "Qwen3.6",
                  "reasoning": true,
                  "contextWindow": 85000
                },
                {
                  "id": "Qwen3.6-27B",
                  "name": "Qwen3.6 Dense",
                  "reasoning": true,
                  "contextWindow": 70000
                },
                {
                  "id": "Qwen3.8-27B",
                  "name": "Qwen3.8 Dense",
                  "reasoning": true,
                  "contextWindow": 100000,
                  "thinkingLevelMap": {
                    "minimal": null,
                    "high": null,
                    "xhigh": "xhigh",
                    "off": "none"
                  }
                },
                {
                  "id": "Muse-Glimmer-1.5-30B",
                  "name": "Muse Glimmer 1.5",
                  "reasoning": true,
                  "contextWindow": 240000,
                  "thinkingLevelMap": {
                    "minimal": null,
                    "xhigh": "xhigh",
                    "off": "none"
                  }
                },
                {
                  "id": "gemma-4-26B-A4B-it",
                  "name": "Gemma 4",
                  "reasoning": true,
                  "contextWindow": 64000
                },
                {
                  "id": "gemma-4-31b",
                  "name": "Gemma 4 31b",
                  "reasoning": true,
                  "contextWindow": 60000
                }
              ]
            }
          }
        }
      '';
    };
}
