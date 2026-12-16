# Change this if you want to deploy.
# shellcheck disable=SC2190
old=(
    "puny"
    /nix/store/21bqf0pq0q6af37mn2w4nfjjrvfykj9d-nixos-system-puny-26.11.20261214.58ac2f0
    "honk"
    /nix/store/wibvajvq8sq3n54iliv0jj1l4b2y32dd-nixos-system-honk-26.05.20261105.c56a87d
    "kuusi"
    /nix/store/vhyi09z8rzm4xgbaqizdp0yzsaknkf7w-nixos-system-kuusi-26.05.20260823.a3b9886
)

# shellcheck disable=SC2190
target=(
    "puny" puny.chreekat.net
    "honk" 95.216.0.246
    # sshd only listens on the tailscale address; see listenAddresses in
    # kuusi/configuration.nix.
    "kuusi" kuusi.tail062b9.ts.net
)

nixos_rebuild_args=(
    ["puny"]="--sudo"
    ["honk"]="--sudo"
    ["kuusi"]="--sudo"
);

redeploy_prehook () {
    # Only puny imports the encrypted syncthing config.
    [ "$1" = "puny" ] || return 0
    rm ../mods/syncthing.nix
    gpg ../mods/syncthing.nix.asc
    trap '> ../mods/syncthing.nix' EXIT
}
