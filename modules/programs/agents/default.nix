# Coding-agent setup: pi & optional claude-code, paseo (orchestration daemon),
# and nono (sandbox policy + wrapper).

{ den, ... }:
{
  den.aspects.agents.includes = [
    den.aspects.pi
    den.aspects.paseo
    den.aspects.claude-code
  ];
}
