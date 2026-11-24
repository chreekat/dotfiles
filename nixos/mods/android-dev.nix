{ ... }:
{
  # adb over USB needs its udev rules and the adbusers group.
  programs.adb.enable = true;
  users.users.b.extraGroups = [ "adbusers" ];
  # adb discovers phones with wireless debugging on through mDNS, whose replies arrive as multicast on this port.
  networking.firewall.allowedUDPPorts = [ 5353 ];
}
