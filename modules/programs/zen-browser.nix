# Inactive as I no longer use zen browser due to reliability issues, but kept
# for reference.

{ inputs, ... }:
{
  den.aspects.zen-browser.homeManager =
    { config, lib, ... }:
    {
      imports = [ inputs.zen-browser.homeModules.beta ];

      programs.zen-browser = {
        enable = true;
      };
    };

  den.aspects.zen-browser.nixos = {
    environment.etc = {
      # Make 1password trust Zen for extensio/native app integration.
      "1password/custom_allowed_browsers" = {
        text = ''
          zen
        '';
        mode = "0755";
      };
    };
  };
}
