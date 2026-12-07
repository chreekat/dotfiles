{
  services.openssh.enable = true;
  services.openssh.settings = {
    PasswordAuthentication = false;
    PermitRootLogin = "no";
    # Post-quantum hybrids only: refuse clients that can't negotiate them.
    KexAlgorithms = [ "mlkem768x25519-sha256" "sntrup761x25519-sha512" ];
  };
}
