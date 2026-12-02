{ pkgs, ... }:
let
  # One line: wall clock (s), battery energy (µWh), cumulative hardware
  # sleep (µs), AC online (0/1).
  sample = pkgs.writeShellScript "suspend-drain-sample" ''
    bat=$(echo /sys/class/power_supply/BAT*)
    echo "$(date +%s) $(cat "$bat"/energy_now) $(cat /sys/power/suspend_stats/total_hw_sleep) $(cat /sys/class/power_supply/AC/online)"
  '';

  # Reads the before and after samples on stdin.
  report = pkgs.writeScript "suspend-drain-report" ''
    #!${pkgs.gawk}/bin/awk -f
    NR == 1 { t0 = $1; e0 = $2; h0 = $3; ac0 = $4 }
    NR == 2 { t1 = $1; e1 = $2; h1 = $3; ac1 = $4 }
    END {
      dt = t1 - t0
      if (NR != 2 || dt <= 0) { print "no usable before/after samples"; exit 1 }
      line = sprintf("slept %dh%02dm, deep sleep %.1f%%", dt / 3600, (dt % 3600) / 60, 100 * (h1 - h0) / (dt * 1e6))
      if (ac0 || ac1)
        line = line ", on AC so drain not measured"
      else
        line = line sprintf(", drained %.2f Wh at %.2f W", (e0 - e1) / 1e6, (e0 - e1) * 3600 / (dt * 1e6))
      print line
    }
  '';

  snapshot = "/run/suspend-drain-log/before";
in
{
  systemd.services.suspend-drain-log = {
    description = "Log battery drain and deep-sleep share of each suspend";
    wantedBy = [ "sleep.target" ];
    before = [ "sleep.target" ];
    # Stopped, and so reporting, when sleep.target stops on resume.
    unitConfig.StopWhenUnneeded = true;
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      RuntimeDirectory = "suspend-drain-log";
      ExecStart = pkgs.writeShellScript "suspend-drain-before" "${sample} > ${snapshot}";
      ExecStop = pkgs.writeShellScript "suspend-drain-after" "{ cat ${snapshot}; ${sample}; } | ${report}";
    };
  };
}
