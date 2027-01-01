# Configuration for the Pi coding agent harness
#
# Sandboxed with nono (Landlock on Linux, Seatbelt on macOS) via the
# profile in ../nono/nono-profile-pi.jsonc, rather than the nolabs-ai/pi registry
# pack: `nono pull` is imperative, while this stays declarative and
# auditable. The profile borrows the pack's group choices
# (nix_runtime, git_config, runtimes) but adds network restriction,
# which the pack leaves unrestricted.

{ self, den, ... }:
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
  # The nono profile this wrapper runs under lives in the
  # nono aspect; pull it in so pi is self-contained.
  den.aspects.pi.includes = [ den.aspects.nono ];

  den.aspects.pi.homeManager =
    {
      pkgs,
      lib,
      config,
      ...
    }:
    let
      # The nolabs-ai/pi pack's extension + skill, from the pinned
      # packages/nono-packs fetch (the nixpkgs `nono` store path
      # contains only the binary/completions/FFI lib — packs are a
      # separate repo, and `nono pull` is imperative). Installed as
      # plain files: pi auto-discovers ~/.pi/agent/extensions/ and
      # ~/.pi/agent/skills/. (~/.agents/skills is a read-only Paseo
      # mount, not writable by home-manager.)
      nono-packs-src = self.packages.${pkgs.stdenv.hostPlatform.system}.nono-packs;

      # Extensions are declarative: npm packages are seeded into settings.json
      # (see overlayJsonFile below) and pi installs them on startup. This
      # wrapper only puts nodejs on PATH and points npm at ~/.pi/npm/ for those
      # installs.
      pi-with-extensions = (
        pkgs.symlinkJoin {
          name = "pi-coding-agent";
          # Forward identity so the sandbox wrapper can
          # inherit version/meta/pname from this package.
          passthru = { inherit (pkgs.pi-coding-agent) version meta pname; };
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

      # Sandboxed `pi` binary, via the shared nono wrapper
      # (../nono/_wrap.nix): cwd guard + git-worktree gitdir
      # detection, then `nono run --profile pi`.
      safe-pi = import ../nono/_wrap.nix {
        inherit pkgs;
        name = "pi";
        profile = "pi";
        package = pi-with-extensions;
      };
    in
    {
      home.packages = [
        safe-pi
        self.packages.${pkgs.stdenv.hostPlatform.system}.pi-acp
        pkgs.rtk # for pi-rtk-optimizer, reduces tokens from bash commands
        pkgs.mcp-nixos # MCP server behind ~/.pi/agent/mcp.json
      ];

      home.file = {
        ".pi/agent/models.json".source = ./models.json;

        # MCP servers for pi's built-in MCP support (see pi docs mcp.md).
        # `codemode` exposure (not `deferred`): tools are reached via codemode
        # scripts (`api()`/`tools.*`), so the declared tool list — and therefore
        # the llama.cpp prompt-cache prefix — never changes mid-conversation.
        # The pi nono profile must grant any upstreams queried
        # (nono-profile-pi.jsonc).
        ".pi/agent/mcp.json".source = pkgs.writeText "pi-mcp.json" (
          builtins.toJSON {
            mcpServers.nixos = {
              type = "stdio";
              command = "${pkgs.mcp-nixos}/bin/mcp-nixos";
              args = [ ];
              exposure = "codemode";
              description = "Search NixOS, Home Manager, nix-darwin, nixvim, package and flake documentation and options.";
            };
          }
        );

        # Static system-prompt addition: nudges the model to look up nix
        # questions with the `nixos` MCP tools via codemode instead of answering
        # from memory. Static, so it does not bust the provider's prompt cache.
        # Project .pi/APPEND_SYSTEM.md would take precedence over this.
        ".pi/agent/APPEND_SYSTEM.md".source = ./APPEND_SYSTEM.md;

        # Pi-specific nono profile, extending the agent-agnostic
        # base installed by the nono aspect (see ../nono/nono-profile-agents.jsonc).
        ".config/nono/profiles/pi.jsonc".source = ./nono-profile-pi.jsonc;

        # Inform the agent about the sandbox it's running inside of.
        ".pi/agent/extensions/nono-sandbox.ts".source = "${nono-packs-src}/pi/extensions/nono-sandbox.ts";
        ".pi/agent/skills/nono-sandbox".source = "${nono-packs-src}/pi/skills/nono-sandbox";

        # pi-rtk-optimizer config (npm package in ~/.pi/agent/settings.json).
        # showRewriteNotifications: false keeps the RTK rewrite notice hidden
        # while still rewriting bash commands via rtk. Changes made via the
        # extension's /rtk modal replace this symlink with a local file;
        # edit this instead so they survive a rebuild.
        ".pi/agent/extensions/pi-rtk-optimizer/config.json".source = ./pi-rtk-optimizer.json;
      };

      # User-level pi settings, merged into the existing
      # ~/.pi/agent/settings.json on activation: pi rewrites this file at
      # runtime (model switches, `pi install`, changelog bumps), so a
      # home-manager symlink would silently drop those writes. The merge asserts
      # only the enforced keys and preserves everything else pi owns.
      # `lastChangelogVersion` tracks the pi package version, so the changelog
      # never shows in the TUI.
      home.activation.pi-settings = self.lib.overlayJsonFile {
        inherit pkgs lib;
        path = ".pi/agent/settings.json";
        set = {
          defaultProvider = "llamacpp";
          defaultModel = "Muse-Glimmer-1.5-30B";
          defaultThinkingLevel = "high";
          hideThinkingBlock = true;
          # TODO: switch between the noctalia and catppuccin
          # themes based on host.desktop.compositor (noctalia
          # for wlroots compositors, catppuccin otherwise).
          theme = "noctalia";
          # Keep the declared tool list (and therefore the
          # llama.cpp prompt-cache prefix) stable: codemode
          # for deferred tools, and no tool_search builtin
          # for Paseo deferred tools to fall back to.
          defaultTools = [ "+codemode" ];
          extensions = [ "-builtin:tool-search" ];
          lastChangelogVersion = pkgs.pi-coding-agent.version;
        };
        # Seed only when absent, so runtime `pi install`
        # additions survive rebuilds.
        seed = {
          packages = [
            "npm:@juicesharp/rpiv-ask-user-question"
            "npm:pi-rtk-optimizer"
          ];
        };
      };
    };
}
