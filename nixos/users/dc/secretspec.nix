{
  lib,
  config,
  pkgs,
  ...
}:
let
  secretspec22 = (
    pkgs.callPackage (lib.custom.relativeToRoot "pkgs/common/secretspec22/package.nix") { }
  );
in
{
  users.users.dc.packages = [
    pkgs.sops
    pkgs.devenv
    pkgs.secretspec

    pkgs.age
    pkgs.age-plugin-openpgp-card
    pkgs.age-plugin-yubikey
    # pkgs.age-plugin-tpm
    pkgs.agenix-cli
    pkgs.pass
    pkgs.sshpass

    pkgs.net-snmp # snmptranslate describes OIDs like "1.3.6.1.5.5.7.3.2"
  ];
}
