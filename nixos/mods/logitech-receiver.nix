{ pkgs, ... }:
let
  # Takes a receiver interface's sysfs path; clears wakeup on its device.
  disableWakeup = pkgs.writeShellScript "logitech-receiver-no-wakeup" ''
    echo disabled > "$(dirname "$1")/power/wakeup"
  '';
in
{
  # The receivers wake the laptop from s2idle unprompted. Runs on the
  # interface bind because usbhid re-enables wakeup when it binds.
  services.udev.extraRules = ''
    ACTION=="bind", SUBSYSTEM=="usb", ENV{DEVTYPE}=="usb_interface", DRIVER=="usbhid", ATTRS{idVendor}=="046d", ATTRS{idProduct}=="c547", RUN+="${disableWakeup} /sys%p"
  '';
}
