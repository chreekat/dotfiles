{ ... }:
{
  # adb discovers phones with wireless debugging on through mDNS, whose replies arrive as multicast on this port.
  # adb itself comes from each project's devShell; a system-wide one of another version would restart its server.
  networking.firewall.allowedUDPPorts = [ 5353 ];
}
