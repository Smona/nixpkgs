# nono sandbox policy for coding agents. The wrapper that
# applies it (see _wrap.nix / sandbox.sh) is instantiated by
# each agent aspect; this aspect
# installs the profiles those wrappers reference.
{ ... }:
{
  den.aspects.nono.homeManager = {
    # Agent-agnostic base profile: filesystem grants, env
    # allowlist, and proxy network policy shared by all
    # agents. Agent aspects extend it with their own
    # profiles (e.g. pi's). Per-run grants (worktree
    # gitdirs, localhost service ports) are added by the
    # wrapper, not here.
    home.file.".config/nono/profiles/agents.jsonc".source = ./nono-profile-agents.jsonc;
  };
}
