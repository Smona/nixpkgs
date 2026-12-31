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

      # TODO: install extensions declaratively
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
      home.file.".pi/agent/extensions/nono-sandbox.ts".source =
        "${nono-packs-src}/pi/extensions/nono-sandbox.ts";

      home.file.".pi/agent/skills/nono-sandbox".source = "${nono-packs-src}/pi/skills/nono-sandbox";

      # pi-rtk-optimizer config (npm package in ~/.pi/agent/settings.json).
      # showRewriteNotifications: false keeps the RTK rewrite notice hidden
      # while still rewriting bash commands via rtk. Changes made via the
      # extension's /rtk modal replace this symlink with a local file;
      # edit this instead so they survive a rebuild.
      home.file.".pi/agent/extensions/pi-rtk-optimizer/config.json".source = ./pi-rtk-optimizer.json;

      home.packages = [
        safe-pi
        self.packages.${pkgs.stdenv.hostPlatform.system}.pi-acp
        pkgs.rtk # for pi-rtk-optimizer, reduces tokens from bash commands
      ];

      # Pi-specific nono profile, extending the agent-agnostic
      # base installed by the nono aspect (see ../nono/nono-profile-agents.jsonc).
      home.file.".config/nono/profiles/pi.jsonc".source = ./nono-profile-pi.jsonc;

      # TODO: explain the sandbox the agent is running in to it in the system prompt.
      home.file.".pi/agent/models.json".source = ./models.json;
    };
}
