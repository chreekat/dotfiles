# Licensed fonts, decrypted at activation so they never enter the Nix store.
{ lib, ... }:
let
  fontDir = "/run/nonfree-fonts";
in
{
  age.secrets = lib.listToAttrs (map (name: {
    name = "font-${name}";
    value = {
      file = ../agenix-secrets/nonfree-fonts/${name}.age;
      path = "${fontDir}/${name}";
      mode = "0444";
    };
  }) (import ../agenix-secrets/nonfree-fonts.nix));

  fonts.fontconfig = {
    localConf = ''
      <?xml version="1.0"?>
      <!DOCTYPE fontconfig SYSTEM "urn:fontconfig:fonts.dtd">
      <fontconfig>
        <dir>${fontDir}</dir>
      </fontconfig>
    '';
    defaultFonts = {
      monospace = [ "PragmataPro Mono" ];
      emoji = [ "FSD Emoji" ];
    };
  };
}
