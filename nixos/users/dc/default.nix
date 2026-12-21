{
  inputs,
  lib,
  pkgs,
  ...
}:
let
  hyprdc = (pkgs.callPackage (lib.custom.relativeToRoot "pkgs/common/hyprdc/package.nix") { });
  # dcstaticdots
  # chrome = inputs.browser-previews.packages.${pkgs.stdenv.hostPlatform.system}.google-chrome;
  # (these packages don't have outputs from the direct hyprland output)
  #
  # hyprPkgs = inputs.hyprland.packages.${pkgs.stdenv.hostPlatform.system};
in
{
  imports = [
    ./agents.nix
    ./containerlab.nix
    ./omarchy.nix
    # ./swaync.nix
    ./secretspec.nix
    ./try.nix
    ./video-editing.nix
  ];

  users.groups = {
    dc = {
      name = "dc";
      gid = 1000;
    };
  };
  nix.settings = {
    allowed-users = [ "dc" ];
    trusted-users = [ "dc" ];
  };

  # TODO: nix: move elsewhere once flatpak is setup in home-manager
  environment.sessionVariables.XDG_DATA_DIRS = [ "$HOME/.local/share/flatpak/exports/share" ];
  environment.sessionVariables.ORG_DIRECTORY = [ "$HOME/org" ];
  environment.sessionVariables.SYSTEMD_EDITOR = [ "vim" ];

  users.users.dc = {
    uid = 1000;
    group = "dc";
    extraGroups = [
      "wheel"
      "podman"
      "networkmanager"
      "docker"
      "i2c"
      "audio"
      "plugdev"
      "render"
      "video"
    ];
    isNormalUser = true;
    # useDefaultShell = true;
    linger = true; # continue running [oci-container] services after logout

    # startUGid = (1000000 + (n * lib.custom.pow (2 16)));
    subUidRanges = [
      {
        startUid = 1000000;
        count = 65536;
      }
    ];
    subGidRanges = [
      {
        startGid = 1000000;
        count = 65536;
      }
    ];
    # keyFiles
    openssh.authorizedKeys.keys = [
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIAb9WIuASHRVkpqpF5tT5AZoOw5lqlY/ycx1UqsWQH7W openpgp:0xBECF991C"
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIAb9WIuASHRVkpqpF5tT5AZoOw5lqlY/ycx1UqsWQH7W cardno:19_294_239"
    ];

    # home-manager: ~/.nix-profile
    # these install to: /etc/profiles/per-user/$USER
    packages = with pkgs; [
      # CUSTOM
      hyprdc

      # CLI
      tree
      git-repo
      git-stack
      watchexec
      ripgrep
      stow
      parallel

      # CLI SHINY
      fastfetch
      bat
      # starship

      # NIX
      fh
      nvd
      manix
      nix-search-cli
      nix-diff
      nixfmt
      nix-visualize
      # sbomnix # broken https://github.com/tiiuae/sbomnix/pull/340
      nix-template

      # nil # nix lsp
      nixd
      # nh # use programs.nh.package via nh flake

      # EDITOR
      emacs
      neovim

      # DATA
      jq
      yq
      jc
      sqlite
      sqlitebrowser
      # taplo
      tombi

      # DATA: VIZ
      d2
      graphviz
      plantuml
      imagemagick
      ghostscript
      gnuplot

      # DEV
      tmux
      screen
      devenv
      just
      just-lsp

      # DEV: C++
      gnumake
      cmake
      libtool
      binutils
      gcc
      gcc-arm-embedded
      gdb
      minicom
      openocd
      expect
      patchelf

      # DEV: DOOM EMACS
      ripgrep
      fd

      # DEV: CRYPT
      sshpass
      pass
      _1password-cli
      _1password-gui
      keepassxc
      openssl
      tuntox # for CRDT https://code.librehq.com/qhong/crdt.el

      step-cli
      step-ca
      step-kms-plugin

      # crypto deps are hard at a low level
      #
      # DEV: RUST
      # jetbrains.rust-rover
      rustup

      # LANG: HTML
      html-tidy

      # LANG: JAVASCRIPT
      # node2nix

      # LANG: JAVA
      openjdk
      maven

      # LANG: LUA
      lua-language-server
      stylua

      # LANG: MISC
      ts_query_ls

      # TOOLS
      poppler-utils # pdf

      # TOOLS: hardware
      hardinfo2

      # TOOLS: ARCHIVE
      p7zip
      unzip
      zip

      # TOOLS: CONTAINERS
      dive
      podman-compose
      lazydocker

      # TOOLS: DISK
      btrfs-assistant
      ncdu
      diskonaut-ng

      # TOOLS: NETWORK
      socat

      # TOOLS: LLM
      llmfit

      # TERM
      alacritty
      ghostty
      rlwrap

      # BROWSER
      firefox-bin # TODO: set back to firefox
      chromium
      google-chrome

      # COMM
      # zoom-us # NOTE DO NOT INSTALL THIS GARBAGE P.O.S
      thunderbird
      telegram-desktop
      wayscriber

      # install vesktop via flatpak
      # vesktop # pnpm marked as insecure package
      # discord

      # IRC
      quassel # flatpak doesn't load settings

      # DESKTOP
      # thunar # programs.thunar...
      # wofi
      wl-clipboard-rs
      dex
      # file-roller # too many mimetypes
      peazip

      # DESKTOP: NOTIFICATIONS
      libnotify

      # DESKTOP: SCREENSHOTS
      grim
      slurp
      grimblast
      satty
      wayfreeze

      # DESKTOP: AUDIO
      playerctl
      pavucontrol
      qpwgraph
      hyprpwcenter
      coppwr
      # crosspipe
      easyeffects

      # DESKTOP: NWG
      nwg-look
      nwg-bar
      nwg-drawer
      nwg-displays
      nwg-icon-picker

      # DESKTOP: MEDIA
      vlc

      # DESKTOP: IMAGE
      inkscape

      # DESKTOP: INPUT
      piper
      # xkbcomp
      # xkbprint # trying to avoid unnecessary X11 deps (? idk)
      xkbvalidate

      # fcitx5-configtool

      # problematic when fcitx5 configured by system:
      # fcitx5 fcitx5-mozc fcitx5-gtk

      # DESKTOP: DEBUG
      wev
      bustle
      desktop-file-utils
      d-spy

      # GTK
      dconf-editor
      gsettings-qt

      # QT

      # FONTS
      font-manager

      # HYPR
      hyprpicker
      hyprpaper
      hyprls
      hyprpolkitagent

      # "'hyprland-qtutils' has been removed, as it is archived upstream. Its successor 'hyprland-guiutils' is already on Hyprland's PATH";
      hyprland-guiutils # TODO does this need to be explicitly added?
      # hyprland-qtutils # for banners/ANR

      # EWW
      eww

      # WAYBAR
      waybar
      isd # better fzf for systemd
      sysz # fzf for systemd
      yad # gtk-like dmenu

      # GIT GUI
      gitg
      # gitkraken  # paid, basically
      # smartgit   # doesn't "build" on arch (failed checksum)
      # relagit    # n/a, doesn't bundle integrated git (like sourcetree), less snags
      sourcegit
    ];

  };
}
