{ pkgs, inputs, ...}:
let
  unstable = import inputs.nixpkgs-unstable {
    inherit (pkgs.stdenv.hostPlatform) system;
    config.allowUnfreePredicate = pkg: pkgs.lib.getName pkg == "claude-code";
  };
  agenix = pkgs.callPackage "${inputs.agenix-cli}/pkgs/agenix.nix" {};
  # Stands for any FIDO2 token's credential stored in a secret's own header.
  fido2Identity = pkgs.runCommand "fido2-hmac-identity" {} ''
    ${pkgs.age-plugin-fido2-hmac}/bin/age-plugin-fido2-hmac -m > $out
  '';
  # agenix decrypting with whichever token is attached; age finds the plugin on PATH.
  agenixFido2 = pkgs.writeShellScriptBin "agenix" ''
    PATH=${pkgs.age-plugin-fido2-hmac}/bin:$PATH exec ${agenix}/bin/agenix --identity ${fido2Identity} "$@"
  '';
in
{
  imports = [ ./bugs-b.nix ];
  documentation.dev.enable = true;

  environment.systemPackages = with pkgs; [
    act
    actionlint # GHA linter
    age
    age-plugin-fido2-hmac
    agenixFido2
    ssh-to-age
    #bench # borken on  26.11
    bun
    beekeeper-studio
    cachix
    unstable.claude-code # Tracks unstable; non-free allowed in the import above
    claude-monitor
    codex # Requires allowing non-free codex
    #devenv # broken
    dhall
    difftastic
    amazon-ecr-credential-helper
    emscripten
    entr
    gh
    git
    git-crypt
    just
    nil
    niv
    nixfmt
    nix-diff
    nix-prefetch
    nix-prefetch-docker
    nix-prefetch-github
    nix-prefetch-scripts
    nvd
    nodejs
    openssl
    python3
    shellcheck
    universal-ctags
    urlencode
    uv
    vim-full
    zgrviewer # graphviz, dot
  ] ++ [
    # packaging stuff

    # build.opensuse.org
    python3Packages.osc
    quilt

    # debian
    dput-ng
    dpkg
    debian-devscripts
  ] ++ [
    # Language servers (not Haskell, done separately)
    bash-language-server
    python3Packages.python-lsp-server
  ];

  programs.direnv.enable = true;

  programs.nix-ld.enable = true;

  nixpkgs.config.permittedInsecurePackages = [
    # Necessary in 25.05, but should be unnecessary in 25.11 Nope, still
    # necessary in 25.11, albeit a different version.
    "beekeeper-studio-5.3.4"
    # Necessary in 25.11
    "docker-28.5.2"
  ];
}
