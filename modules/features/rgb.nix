# Module for controlling gamer lighting.

{ self, den, ... }:
{
  den.aspects.rgb = {
    includes = [
      (den.batteries.unfree [ "signalrgb" ])
    ];

    nixos = { host, ... }: {
      environment.systemPackages = [
        self.packages.${host.system}.signalrgb
      ];

      # SignalRGB: install its udev rules (HID/I2C/USB/RAPL access) into
      # /etc/udev/rules.d so the app's in-app setup check passes, and give
      # the user the device groups the rules assign (the vendor's
      # setup-linux-system.sh does exactly this imperatively).
      services.udev.packages = [ self.packages.${host.system}.signalrgb ];
      hardware.i2c.enable = true;
      users.groups.plugdev = { };
      users.users.mel.extraGroups = [
        "i2c"
        "plugdev"
        "dialout"
      ];

      # some concerns about openrgb: https://www.techpowerup.com/forums/threads/openrgb-can-kill-your-ddr5-rather-easily.339305/
      # services.hardware.openrgb = {
      #   enable = true;
      #   package = pkgs.openrgb-with-all-plugins;
      # };
    };
  };
}
