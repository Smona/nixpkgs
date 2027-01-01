# Shared home-manager activation helper: merge a JSON patch
# into an existing config file, preserving keys it does not
# mention. Unlike `home.file`, which symlinks over the file
# and blocks the application's own writes, the file stays
# writable and runtime changes survive rebuilds.
#
# `set` keys are asserted on every activation; `seed` keys
# are written only when absent. Both are ordinary nested
# attrsets, flattened to leaf assignments so sibling keys
# already in the document are preserved; values are plain
# Nix values, encoded with builtins.toJSON.
args @ {
  pkgs,
  lib,
  path,
  set ? { },
  seed ? { },
  mode ? "644",
  post ? "",
}:
let
  isIdent = k: builtins.match "[a-zA-Z_][a-zA-Z0-9_]*" k != null;
  flatten =
    prefix: attrset:
    lib.concatMap (
      k:
      let
        v = attrset.${k};
        path = if prefix == "" then k else "${prefix}.${k}";
      in
      if lib.isAttrs v && v != { } && lib.all isIdent (lib.attrNames v) then
        flatten path v
      else
        [ { inherit path; value = v; } ]
    ) (lib.attrNames attrset);
  assign = op: leaves: map (l: "| .${l.path} ${op} ${builtins.toJSON l.value}") leaves;
  filter = lib.concatStringsSep "\n" ([ "." ] ++ assign "=" (flatten "" set) ++ assign "//=" (flatten "" seed));
in
lib.hm.dag.entryAfter [ "writeBoundary" ] ''
  cfg="$HOME/${path}"
  ${pkgs.coreutils}/bin/mkdir -p "$(dirname "$cfg")"
  filter='
${filter}
  '
  tmp="$(${pkgs.coreutils}/bin/mktemp)"
  if [ -f "$cfg" ]; then
    ${pkgs.jq}/bin/jq "$filter" "$cfg" > "$tmp" || { ${pkgs.coreutils}/bin/rm -f "$tmp"; exit 1; }
  else
    printf '{}' | ${pkgs.jq}/bin/jq "$filter" > "$tmp" || { ${pkgs.coreutils}/bin/rm -f "$tmp"; exit 1; }
  fi
  ${pkgs.coreutils}/bin/chmod ${mode} "$tmp"
  ${pkgs.coreutils}/bin/mv "$tmp" "$cfg"
  ${post}
''
