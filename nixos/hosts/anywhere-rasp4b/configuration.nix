{
  modulesPath,
  pkgs,
  lib,
  ...
}:
{
  # image spec seeded via LLM...
  imports = [
    "${modulesPath}/installer/sd-card/sd-image-aarch64.nix"
  ];

  hardware.raspberry-pi.firmware = {
    enable = true;
    uboot.enable = true;
  };

  boot = {
    zfs.forceImportRoot = lib.mkForce false;

    supportedFilesystems = {
      zfs = lib.mkForce false;
    };

    initrd.allowMissingModules = true;
  };

  sdImage.compressImage = false;

  networking.hostName = "rasp4b";
  services.openssh.enable = true;
  users.users.root = {
    initialHashedPassword = "";

    openssh.authorizedKeys.keys = [
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIAb9WIuASHRVkpqpF5tT5AZoOw5lqlY/ycx1UqsWQH7W openpgp:0xBECF991C"
    ];
  };
  users.users.nixos = {
    initialHashedPassword = "";
    isNormalUser = true;
    extraGroups = [ "wheel" ];
  };

  programs.bash = {
    completion.enable = true;
  };

  environment.systemPackages = with pkgs; [
    git
    vim
    tree
    tmux
    screen
    fd

    # disk
    parted
    cryptsetup
    cdrtools
    btrfs-progs
    btrfs-list

    # hardware
    nixos-facter
    pciutils
  ];

  nix.gc = {
    automatic = false; # use nh clean
    options = "--delete-older-than 30d";
    persistent = true;
    randomizedDelaySec = "60min";
  };
  nix.settings = {
    auto-optimise-store = true;

    connect-timeout = 5;
    log-lines = 25;

    # min-free = 128000000; # 128MB
    # max-free = 1000000000; # 1GB

    experimental-features = lib.mkDefault [
      "nix-command"
      "flakes"
    ];

    builders-use-substitutes = true;
    fallback = true;

    allowed-users = [
      "root"
      "@wheel"
      "@builders"
    ];
    trusted-users = [ "@wheel" ]; # root was implicit here
    substituters = [
      "https://cache.nixos.org"
      "https://nix-community.cachix.org"
    ];
    trusted-substituters = [
      "https://cache.nixos.org"
      "https://nix-community.cachix.org"
    ];
    trusted-public-keys = [
      "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
    ];
  };
  system.stateVersion = "27.05";
}
