# Nix Flake configuration monorepo

In general, respond concisely and avoid overly detailed summaries.

## Developing
- When you need to search or view documentation on nix, nixpkgs, nixos options, home-manager options, or nix-darwin options, or other context related to updating the nix configuration, use the `mcp-nixos` tool.
    - When searching for NixOS options, use `action=search` with `type=options` and `source=nixos`.
    - Do NOT use `action=options` with `source=nixos`, it will error.
    - For home-manager/darwin/nixvim options browsing, use `action=options` with the respective source.
- When packaging software in nix derivations, do not try to figure out the hashes yourself. Just start with `""` and try building so it will print the correct one.
- Always move files with `git mv` rather than creating & deleting.

## Packages
- Custom derivations live in `packages/<name>.nix` (auto-imported by import-tree), following the `packages/pi-acp.nix` example: `perSystem = { pkgs, ... }: { packages.<name> = ...; }`. Consumers reference them as `self.packages.${pkgs.stdenv.hostPlatform.system}.<name>`.
- Keep all version/hash bumps for a package in its single `packages/` file (e.g. `packages/nono-packs.nix`); don't inline `fetchFromGitHub` in modules.

## Testing
- IMPORTANT: When attempting to test changes to nix files, ensure that new files are staged, or they will not be found by nix.

## Overview

This is **Smona's Nix configuration monorepo** — a declarative system configuration managing multiple machines across NixOS and macOS (nix-darwin), plus standalone Home Manager installs on non-NixOS Linux. It uses **flake-parts** + **import-tree** for modular organization and **den** (`denful/den`) as the configuration model that generates `nixosConfigurations`, `darwinConfigurations`, and `homeConfigurations` from host/home declarations.

## Architecture: den

`flake.nix` imports `hosts/`, `modules/`, and `packages/` via `import-tree`. `modules/den/config.nix` imports `inputs.den.flakeModule` and defines the den schema and defaults; `modules/den/hmPlatforms.nix` adds platform-conditional Home Manager classes.

### Hosts and homes

Hosts are declared with `den.hosts.<system>.<name>` (e.g. `den.hosts.x86_64-linux.luma`), setting `users`, host-schema options, and host-specific flags:

```nix
den.hosts.x86_64-linux.luma = {
  users.mel = { };
  desktop = { compositor = "niri"; shell = "noctalia"; };
};
```

Standalone Home Manager installs use `den.homes.<system>."<user>@<host>"`. A home on a machine den should not build (WSL, Ubuntu, remote) pairs with a described-but-not-built host: `den.hosts.<system>.<name> = { class = "external"; }` (see `hosts/desktop-9f9vn3s.nix`, `hosts/remotestation376.nix`). Host files live in `hosts/` (one file per host, or a directory with `default.nix`, e.g. `hosts/xps-nixos/`).

### Aspects

Configuration is composed from **aspects**: `den.aspects.<name>` definitions, usually one per file under `modules/` (grouped by `den/`, `desktops/`, `features/`, `hardware/`, `programs/`, `roles/`, `users/`), plus a host-specific aspect in each `hosts/` file. An aspect may be an attrset or a function receiving `host`, `home`, `user`, etc. Class-scoped sub-attributes hold the actual module config:

| Class | Applies to |
|-------|-----------|
| `nixos` | NixOS system config |
| `darwin` | nix-darwin system config |
| `homeManager` | Home Manager, all platforms |
| `hmLinux`, `hmDarwin`, `hmAarch64`, `hm64bit` | Home Manager, only on matching platforms (custom classes defined in `modules/den/hmPlatforms.nix`, routed into `homeManager`) |
| `os` | System config shared between NixOS and nix-darwin (e.g. `den.aspects.smona.os`) |
| `user` | User account definition (e.g. `den.aspects.smona.user`) |
| `includes` | Other aspects (or `den.batteries.*`) to compose in |

Nested aspects are allowed, e.g. `den.aspects.luma.hardware.nixos` for `nixos-generate-config` hardware scan output.

### Host schema

Host facts (e.g. `desktop.compositor`, `desktop.shell`, `isGraphical`) are defined on `den.schema.host` in `modules/den/config.nix`; homes read them through their host rather than declaring them directly. Global defaults (`den.default`) live in the same file.

The `smona` user aspect (`modules/users/smona.nix`) is the main shared user config; `mel` is an alias aspect that just includes `smona`. It gates GUI aspects (fonts, gaming, desktop, gui, music-production, GUI apps) on `host.isGraphical`. Hosts enable unfree packages via `(den.batteries.unfree [ ... ])`, and every host gets user aspects for `mel`/`smona` via `den.batteries.user-aspects` in the host schema.

### Desktop selection

There are no `smona.desktop.*` options. Selection is driven by the host-schema enums in `modules/den/config.nix`:

- `modules/desktops/default.nix` (`den.aspects.desktop`) conditionally includes the `gnome`, `hyprland`, `niri`, or `sway` aspect based on `host.desktop.compositor`.
- `modules/desktops/wlroots/default.nix` (`den.aspects.wlroots`, shared by hyprland/niri/sway) conditionally includes the `noctalia` or `custom-shell` aspect based on `host.desktop.shell`. GNOME provides its own shell, so shells only apply to wlroots compositors.
- `smona.wlroots.*` Home Manager options (primary monitor, exec hooks, keybinds, etc.) are declared in `den.aspects.smona`, not in the wlroots aspect.

### Roles

`modules/roles/` contains optional feature aspects hosts opt into via `includes`: `art`, `gaming`, `llm-server` (NixOS-only LLM inference container), `music-production` (musnix; gated at runtime by the `roles.music` toggle), `vr` (includes `gaming`), and `work`. `den.aspects.gui` (`modules/users/gui.nix`) declares the Home Manager toggles `roles.art`, `roles.work`, `roles.music`, and `roles.gaming` (`mkEnableOption`), which role aspects check with `lib.mkIf config.roles.<name>`. `modules/baremetal.nix` (`den.aspects.baremetal`) is the shared aspect for non-WSL NixOS machines, including `boot`, `oom-handling`, `printing`, `networking`, and `virtualisation`.

