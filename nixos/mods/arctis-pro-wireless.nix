{ pkgs, ... }:
let
  # Takes the Arctis base's sysfs path; disables port 2 of the hub it sits
  # behind, whose device never enumerates and keeps getting power-cycled.
  disableDeadPort = pkgs.writeShellScript "arctis-disable-dead-port" ''
    hub=$(dirname "$1")
    name=$(basename "$hub")
    echo 1 > "$hub/$name:1.0/$name-port2/disable"
  '';
in
{
  services.udev.extraRules = ''
    ACTION=="add", SUBSYSTEM=="usb", ENV{DEVTYPE}=="usb_device", ATTR{idVendor}=="1038", ATTR{idProduct}=="1294", RUN+="${disableDeadPort} /sys%p"
  '';
}
