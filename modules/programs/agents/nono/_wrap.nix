# Generic nono sandbox wrapper (see sandbox.sh).
#
# The binary is $package/bin/<name>, and `version`, `meta`,
# `pname`, and `unwrapped` are forwarded from `package` so
# the wrapper looks like the wrapped package (and the unfree
# predicate still matches by pname).
{
  pkgs,
  name,
  profile,
  package,
  ...
}:
pkgs.writeShellApplication {
  inherit name;
  meta = package.meta or { };
  derivationArgs = if package ? pname then { inherit (package) pname; } else { };
  passthru = pkgs.lib.optionalAttrs (package ? version) { inherit (package) version; } // {
    unwrapped = package;
  };
  runtimeInputs = [ pkgs.nono ];
  text =
    builtins.replaceStrings
      [
        "@PROFILE@"
        "@TARGET@"
      ]
      [
        profile
        "${package}/bin/${name}"
      ]
      (builtins.readFile ./sandbox.sh);
}
