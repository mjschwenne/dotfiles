{ pkgs, ... }: {
  services.immich = {
    enable = true;
    port = 2283;
    accelerationDevices = null;
  };

services.postgresql.package = pkgs.postgresql_18;

environment.systemPackages = [
    (let
      exts = ps: [ ps.pgvector ps.vectorchord ];
      oldPostgres = pkgs.postgresql_15.withPackages exts;
      oldData = "/var/lib/postgresql/${oldPostgres.psqlSchema}";
      newPostgres = pkgs.postgresql_18.withPackages exts;
      newData = "/var/lib/postgresql/${newPostgres.psqlSchema}";
    in pkgs.writeScriptBin "upgrade-pg-cluster" ''
      set -eux
      systemctl stop postgresql

      install -d -m 0700 -o postgres -g postgres "${newData}"
      cd /var/lib/postgresql
      sudo -u postgres ${newPostgres}/bin/initdb -D "${newData}"

      sudo -u postgres ${newPostgres}/bin/pg_upgrade \
        --old-datadir "${oldData}" --new-datadir "${newData}" \
        --old-bindir ${oldPostgres}/bin --new-bindir ${newPostgres}/bin \
        "$@"
    '')
    # Run as: sudo upgrade-pg-cluster --check -O "-c shared_preload_libraries=vchord"
    # Then remove the empty new database and re-run without --check
  ];

  users.users.immich.extraGroups = [
    "video"
    "render"
  ];
}
