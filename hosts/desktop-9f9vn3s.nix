{ ... }:
{
  den.homes.x86_64-linux."smona@DESKTOP-9F9VN3S" = { };
  # Described, not built: the home reads host schema fields (e.g. isGraphical)
  # without den emitting a nixosConfiguration for this WSL machine.
  den.hosts.x86_64-linux.DESKTOP-9F9VN3S = { class = "external"; };

  den.aspects."smona@DESKTOP-9F9VN3S".homeManager = { };
}
