# Claude Code, sandboxed with nono via the shared wrapper
# (../nono/_wrap.nix). Disabled by default; enable with
# `smona.claude-code.enable = true`.
{ den, ... }:
{
  den.aspects.claude-code.includes = [
    (den.batteries.unfree [ "claude-code" ])
    den.aspects.nono
  ];

  den.aspects.claude-code.homeManager =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    {
      options.smona.claude-code.enable = lib.mkEnableOption "Claude Code (sandboxed)";

      config = lib.mkIf config.smona.claude-code.enable {
        programs.claude-code = {
          enable = true;
          # Install the sandboxed wrapper as the package,
          # so `claude` is always run through nono.
          package = import ../nono/_wrap.nix {
            inherit pkgs;
            name = "claude";
            profile = "claude";
            package = pkgs.claude-code;
          };
        };

        # Claude-specific nono profile, extending the
        # agent-agnostic base installed by the nono aspect.
        home.file.".config/nono/profiles/claude.jsonc".source = ./nono-profile-claude.jsonc;
      };
    };
}
