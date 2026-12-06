{
  ...
}:

{
  den.aspects.virtualisation = {
    nixos = { user, ... }: {
      # enable docker with sudoless access
      virtualisation.docker.enable = true;
      users.users.${user.userName}.extraGroups = [ "docker" ];
    };
  };
}
