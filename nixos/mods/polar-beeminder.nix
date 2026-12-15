# Polar's bedtimes to the Beeminder goal slep; see github:chreekat/polar-beeminder.
{ config, pkgs, ... }:
{
  age.secrets.polar-token.file = ../agenix-secrets/polar-token.age;
  age.secrets.beeminder-token.file = ../agenix-secrets/beeminder-token.age;

  services.polar-beeminder = {
    enable = true;
    goal = "slep";
    polarTokenFile = config.age.secrets.polar-token.path;
    beeminderTokenFile = config.age.secrets.beeminder-token.path;
  };

  systemd.services.polar-beeminder.onFailure = [ "polar-beeminder-failed.service" ];

  # Pushes to ntfy (mods/ntfy.nix) once a day at most: the timer retries every half hour.
  systemd.services.polar-beeminder-failed = {
    description = "Notify that polar-beeminder failed";
    serviceConfig = {
      Type = "oneshot";
      DynamicUser = true;
      StateDirectory = "polar-beeminder-failed";
    };
    script = ''
      stamp="$STATE_DIRECTORY/notified"
      today=$(date +%F)
      [ "$(cat "$stamp" 2>/dev/null)" = "$today" ] && exit 0
      ${pkgs.curl}/bin/curl -fsS -H "Title: polar-beeminder failed" \
        -d "See journalctl -u polar-beeminder on puny." http://localhost:8080/polar-beeminder
      echo "$today" > "$stamp"
    '';
  };
}
