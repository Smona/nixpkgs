# Configuration for Paseo, the agentic development environment for
# orchestrating coding agents from desktop & mobile.
# https://github.com/getpaseo/paseo

{ inputs, self, ... }:
{
  den.aspects.paseo.nixos = { user, pkgs, ... }: {
    imports = [ inputs.paseo.nixosModules.default ];

    environment.systemPackages = [ inputs.paseo.packages.${pkgs.stdenv.hostPlatform.system}.desktop ];

    services.paseo = {
      enable = true;
      user = user.userName;
      listenAddress = "100.110.105.8";
      relay.enable = false; # direct connections only
      # NOTE: do not set services.paseo.settings here. The
      # module renders it wholesale over ~/.paseo/config.json
      # on every service start, wiping GUI-set config (agent
      # profiles, tool toggles, plugins). Tool policy is
      # patched in place instead (see homeManager below).
    };
  };

  den.aspects.paseo.homeManager =
    { pkgs, lib, ... }:
    {
      # Sandboxed agents (pi/claude run under nono) must not
      # be able to open Paseo terminals: terminals are
      # spawned by the daemon directly, outside the sandbox,
      # so terminal tools would be a sandbox escape. Humans
      # still get terminals via the app; agents keep the rest
      # of the orchestration catalog (workspaces, agents,
      # scripts). Merged into the existing config.json
      # (preserving GUI-set keys); best-effort reload, the
      # edit persists and is read on the next daemon start
      # regardless.
      home.activation.paseo-disable-agent-terminals = self.lib.overlayJsonFile {
        inherit pkgs lib;
        path = ".paseo/config.json";
        mode = "600";
        set.agents.providers =
          let
            terminalTools = [
              "create_terminal"
              "send_terminal_keys"
              "capture_terminal"
              "kill_terminal"
              "list_terminals"
            ];
          in
          {
            pi.paseoTools.disabledTools = terminalTools;
            claude.paseoTools.disabledTools = terminalTools;
          };
        post = "command -v paseo >/dev/null 2>&1 && paseo daemon reload >/dev/null 2>&1 || true";
      };
    };
}
