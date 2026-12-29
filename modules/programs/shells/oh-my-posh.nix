{ den, inputs, ... }:
{
  den.aspects.oh-my-posh.homeManager =
    {
      host,
      pkgs,
      config,
      lib,
      ...
    }:
    let
      # Base oh-my-posh prompt (no palette). Color references use the
      # terminal color slot names emitted by noctalia's oh-my-posh template
      # (~/.config/oh-my-posh/noctalia-palette.json); the palette itself is
      # supplied by the wrapper below.
      ohMyPoshBaseToml = builtins.readFile ./oh-my-posh.config.toml;
      ohMyPoshBaseFile = pkgs.writeText "oh-my-posh.base.toml" ohMyPoshBaseToml;
      # Catppuccin, named after the noctalia terminal color slots; used
      # whenever noctalia hasn't supplied a palette of its own. Prefer the
      # flavor and palette source from the catppuccin module's config
      # options; fall back to the flake input when that aspect isn't
      # included.
      catppuccinCfg = config.catppuccin or null;
      catppuccinColors =
        (lib.importJSON
          (if catppuccinCfg != null then
            "${catppuccinCfg.sources.palette}/palette.json"
          else
            "${inputs.catppuccin.packages.${pkgs.stdenv.hostPlatform.system}.palette}/palette.json"
          )
        ).${if catppuccinCfg != null then catppuccinCfg.flavor else "mocha"}.colors;
      catppuccinMochaPalette = {
        # The wrapper computes the noctalia variant of surface as the
        # palette background lightened ~15%.
        surface = catppuccinColors.surface1.hex;
        background = catppuccinColors.surface0.hex;
        foreground = catppuccinColors.subtext1.hex;
        red = catppuccinColors.red.hex;
        green = catppuccinColors.green.hex;
        yellow = catppuccinColors.yellow.hex;
        blue = catppuccinColors.blue.hex;
        magenta = catppuccinColors.mauve.hex;
        cyan = catppuccinColors.sapphire.hex;
        lightRed = catppuccinColors.maroon.hex;
        lightMagenta = catppuccinColors.pink.hex;
        lightYellow = catppuccinColors.peach.hex;
        lightBlue = catppuccinColors.lavender.hex;
        lightCyan = catppuccinColors.sky.hex;
      };
      tomlPalette =
        attrs:
        lib.concatStringsSep "\n" (lib.map (name: "${name} = \"${attrs.${name}}\"") (lib.attrNames attrs))
        + "\n";
      fallbackPaletteFile = pkgs.writeText "oh-my-posh.fallback-palette.toml" (
        "[palette]\n" + tomlPalette catppuccinMochaPalette
      );
      # Merges noctalia's generated palette into the base config on every
      # oh-my-posh invocation (shell init and each prompt render), so
      # palette changes are picked up automatically. The cmp guard makes
      # this a no-op while the palette is unchanged.
      #
      # Setup (one-time, imperative): register the community-templates
      # oh-my-posh template in noctalia's config so it writes
      # $XDG_CONFIG_HOME/oh-my-posh/noctalia-palette.json. Until then (or if
      # the file is invalid), the fallback palette above is used.
      noctaliaOhMyPoshWrapper = pkgs.writeShellApplication {
        name = "oh-my-posh";
        passthru = {
          version = pkgs.oh-my-posh.version;
        };
        runtimeInputs = [
          pkgs.oh-my-posh
          pkgs.jq
        ];
        text = ''
          set -euo pipefail
          base="${ohMyPoshBaseFile}"
          fallback="${fallbackPaletteFile}"
          palette="${config.xdg.configHome}/oh-my-posh/noctalia-palette.json"
          out="${config.xdg.cacheHome}/oh-my-posh/noctalia.toml"
          mkdir -p "$(dirname "$out")"
          tmp="$(mktemp)"
          if [ -f "$palette" ] && jq -e . "$palette" >/dev/null 2>&1; then
            {
              cat "$base"
              printf '\n[palette]\n'
              jq -r 'to_entries[] | "\(.key) = \"\(.value)\""' "$palette"
              # surface: background lightened ~15% toward white, so prompt
              # segments stand out against the terminal background.
              bg=$(jq -r '.background // empty' "$palette")
              if [[ $bg =~ ^#[0-9A-Fa-f]{6}$ ]]; then
                printf -v r '%d' "0x''${bg:1:2}"
                printf -v g '%d' "0x''${bg:3:2}"
                printf -v b '%d' "0x''${bg:5:2}"
                printf 'surface = "#%02X%02X%02X"\n' \
                  $((r + (255 - r) * 15 / 100)) \
                  $((g + (255 - g) * 15 / 100)) \
                  $((b + (255 - b) * 15 / 100))
              fi
            } > "$tmp"
          else
            cat "$base" "$fallback" > "$tmp"
          fi
          if [ ! -e "$out" ] || ! cmp -s "$tmp" "$out"; then
            mv "$tmp" "$out"
          else
            rm -f "$tmp"
          fi
          export POSH_CONFIG="$out"
          exec ${pkgs.oh-my-posh}/bin/oh-my-posh "$@"
        '';
      };
    in
    {
      programs.oh-my-posh = {
        enable = true;
      }
      // (
        if host.desktop.shell == "noctalia" then
          {
            # The wrapper merges noctalia's generated palette in and points
            # $POSH_CONFIG at the result; `init` additionally gets it via
            # --config (see the home-manager module's configArgument).
            package = noctaliaOhMyPoshWrapper;
            configFile = "${config.xdg.cacheHome}/oh-my-posh/noctalia.toml";
          }
        else
          {
            settings = (builtins.fromTOML ohMyPoshBaseToml) // {
              palette = catppuccinMochaPalette;
            };
          }
      );
    };
}
