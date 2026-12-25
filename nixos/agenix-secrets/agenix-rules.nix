let
  # My FIDO2 tokens, through age-plugin-fido2-hmac; either one decrypts.
  nitro = "age1fido2-hmac1qqpfpzxpjqm2k0yndu4nvegvtll3zseq54kuvtcvcdnv53vydw0p2xsq2gepgwamy5h4xnx0g4hyjtdlqfh6fc70h6w3nm48qmxynseqaat6xqzc0nepdtlkgwg7gr5nwpsk5me5qvjky9nma6xhpa09uj2ydxdp6f4p0gks97me8akgrydwnm4exszxjj7cys0rgfjh82ejn2qwsavlpua4h5ew7ccpram0j7xe87tmt35damwssrgq8ue95hggmh9v0tda0ev7wqutljz7lvpc4cxavztfzj335kd9jsyzn4jg594fgt9kq9xvyhnkslndujlg2vmsa7gz2pcc554vylxpz470rdlwr7s7xucst9yhlc";
  yubi = "age1fido2-hmac1qqpyn46mkuth92dmze9jdgvkp0qnyc7zl8kz0c9q7dzkrau5cs6nytgqrkllz868ufkcex53gtjefp8y97knfc30m4560x3lgj4w982lzdrd0j9kvmtknqsc325ftexhwtpcfthe82nvvx8ly03fsen3kczxardzv8hpr5jc8cv38u4860ulrt7auhk0w8zg755h4auvkpymhug5rgvs9g3p";
  me = [ nitro yubi ];
  honk = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAINe+P1f04b+D26xdIguaJaSqnHgIwwfbEn3vFTPu74+W";
  puny = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIGjIGzKJTTm/65YzV3q9dHKKGZWjj8l6+C1WWVCZpanu";
  kuusi = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIE63xsujtl0OVM+7mnXnrKGGE2m5B5lRr+NXvbEEnMkb";

  fontRules = builtins.listToAttrs (map (name: {
    name = "nonfree-fonts/${name}.age";
    value.publicKeys = me ++ [ kuusi ];
  }) (import ./nonfree-fonts.nix));

in fontRules // {
  "synapse-secrets-config.yaml.age".publicKeys = me ++ [ honk ];
  "synapse-signing-key.age".publicKeys = me ++ [ honk ];
  "invoiceplane-db-passfile.age".publicKeys = me ++ [ puny ];
  "snowdrift-gitlab-token.age".publicKeys = me ++ [ honk ];
  "nix-cache-netrc.age".publicKeys = me ++ [ kuusi ];
  "polar-token.age".publicKeys = me ++ [ puny ];
  "beeminder-token.age".publicKeys = me ++ [ puny ];
}
