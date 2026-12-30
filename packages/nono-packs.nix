# Pinned fetch of nolabs-ai/nono-packs, the registry repo for nono
# agent packs. Consumed by modules/programs/pi.nix for the pi pack's
# extension + skill (pi/extensions/, pi/skills/) — fetched here rather
# than via imperative `nono pull` so it stays declarative. This is
# just the source tree; bump rev+hash together when updating.
{
  perSystem =
    { pkgs, ... }:
    {
      packages.nono-packs = pkgs.fetchFromGitHub {
        owner = "nolabs-ai";
        repo = "nono-packs";
        rev = "9d477d5174029b50b4a5abc3ecf41f6a706015c7";
        hash = "sha256-da0QiPKVMLw1LFT6kNoJOyr/7j9Op6rXTsKjLqSyFoo=";
      };
    };
}
