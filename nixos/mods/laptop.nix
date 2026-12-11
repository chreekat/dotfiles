{ config, pkgs, lib, ... }:
{
  environment.systemPackages = [
    pkgs.brightnessctl # backlight setter
    pkgs.ddcutil # external monitor control over DDC/CI
  ];

  # Lets ddcutil reach monitors without root.
  hardware.i2c.enable = true;

  # Allow the video group to change backlight brightness
  services.udev.extraRules = ''
    ACTION=="add", SUBSYSTEM=="backlight", RUN+="${pkgs.coreutils}/bin/chgrp video /sys/class/backlight/%k/brightness"
    ACTION=="add", SUBSYSTEM=="backlight", RUN+="${pkgs.coreutils}/bin/chmod g+w /sys/class/backlight/%k/brightness"
  '';

  # Added to Notion's cfg_bindings.lua:
  #
  # defbindings("WScreen", {
  #     bdoc("Brightness down", ""),
  #     kpress("XF86MonBrightnessDown", "notioncore.exec('brightnessctl set 1-')"),
  #     bdoc("Brightness up", ""),
  #     kpress("XF86MonBrightnessUp", "notioncore.exec('brightnessctl set +1')")
  # }

  location = {
    #provider = "geoclue2";
    provider = "manual";
    # Äkäslompolo
    #latitude = 67.6030203;
    #longitude = 24.17231;
    # Helsinki
    latitude = 60.2443;
    longitude = 24.8800;
    # Sintra
    #latitude = 38.8017;
    #longitude = -9.37979;
    # Zürich
    #latitude = 47.3745;
    #longitude = 8.5410;
  };

  services.tlp.enable = true;
  # Keep charge less than max when plugged in. Saves battery life.
  services.tlp.settings = {
    START_CHARGE_THRESH_BAT0 = 90;
    STOP_CHARGE_THRESH_BAT0 = 92;
  };

  # Prevent disaster; be useful
  services.logind.settings.Login.HandlePowerKey = "suspend";

  services.autorandr.enable = true;
  services.autorandr.matchEdid = true;
  services.autorandr.defaultTarget = "laptop";
  # Hotplug events that arrive while this sleeps join the pending run instead
  # of hitting the module's start limit, so a connector bounce settles into one
  # run that sees the final state.
  systemd.services.autorandr.serviceConfig.ExecStartPre = "${pkgs.coreutils}/bin/sleep 1.5";
  # Slightly overlaps with services.autorandr.matchEdid = true, but harmless and
  # probably safer. Putting it here ensures everybody gets it.
  environment.etc."xdg/autorandr/settings.ini".text = ''
    [config]
    match-edid = true
    skip-options = crtc,gamma
  '';
}
