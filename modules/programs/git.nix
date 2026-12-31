# My personal git config
{ ... }:
{
  den.aspects.git.homeManager =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    {
      home.packages = with pkgs; [
        git-filter-repo
        glab # GitLab CLI (no Home Manager module; run `glab auth login`)
      ];

      programs.git = {
        enable = true;
        signing = {
          format = "openpgp";
          signByDefault = true;
          key = "290FCF081AEDB3EC";
        };
        includes = [
          # Use separate file for username / github token / etc
          { path = "~/.gitconfig.local"; }
        ];
        settings = {
          user = {
            name = "Mel Bourgeois";
            email = "mason.bourgeois@gmail.com";
          };
          core.autocrlf = "input";
          init.defaultBranch = "main";
          pull.rebase = true;
          fetch.prune = true;
          rebase.autoStash = true;
          merge.autoStash = true;
          # Correct typos
          help.autocorrect = 1;
          diff = {
            # Use different colors for moved code vs additions/deletions.
            colorMoved = "zebra";
            # Diff bun lockfiles legibly, according to docs. Fun setup step! 🙄
            lockb = {
              textconv = "bun";
              binary = true;
            };
          };
          # Forges
          github.user = "Smona";
          gitlab.user = "Smona";
          # GitLab credential helper, mirroring what the gh module adds for
          # GitHub (leading "" resets any inherited helpers).
          credential."https://gitlab.com".helper = [
            ""
            "${pkgs.glab}/bin/glab auth git-credential"
          ];
        };
        attributes = [ "*.lockb binary diff=lockb" ];
        ignores = [
          ".gitconfig.local" # Local config file
          "private" # General-purpose private directories
          # Folder view configuration files
          ".DS_Store"
          "Desktop.ini"
          # Thumbnail cache files
          "._*"
          "*~"
          "Thumbs.db"
          # Files that might appear on external disks
          ".Spotlight-V100"
          ".Trashes"
          # Compiled Python files
          "*.pyc"
          # npm & bower
          "bower_components"
          "node_modules"
          "npm-debug.log"
          "yarn-error.log"
          # IDEs stuff
          ".idea"
          ".log"
          ".agent-shell"
          ".claude"
        ];
      };
      programs.gh = {
        enable = true;
        settings = {
          # https is more secure than local keys since tokens expire, and gh makes it easy to set up.
          # the 1password SSH agent is even more secure since it prompts for authorization, but this
          # makes git operations performed by agents fragile, and requires physical proximity to the
          # host device to accept the prompts.
          git_protocol = "https";
          prompt = "enabled";
          aliases = {
            co = "pr checkout";
            pv = "pr view";
          };
        };
      };

      # Fancier git diffs
      programs.delta = {
        enable = true;
        enableGitIntegration = true;
        # NB: adding line-numbers feature breaks magit-delta
        # https://github.com/dandavison/magit-delta/issues/13
        options = {
          features = lib.mkForce "side-by-side decorations catppuccin-${config.catppuccin.flavor}";
          hyperlinks = true;
          # HACK: delta's JSON syntax definition doesn't list the .jsonc
          # extension, so .jsonc diffs fall back to plain text. The proper
          # fix would be a custom bat syntax mapping jsonc -> JSON (delta
          # reuses bat's syntax assets), but that needs a `bat cache
          # --build` step on every change and a bat version that tracks
          # delta's. Use JSON as the fallback language for files delta
          # can't identify; known languages are unaffected. Applies to
          # both terminal git and magit-delta (same delta config).
          default-language = "JSON";
        };
      };
    };
}
