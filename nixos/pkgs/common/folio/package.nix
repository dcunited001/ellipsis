{
  cmake,
  copyDesktopItems,
  fetchFromGitHub,
  fontconfig,
  glib,
  lib,
  pkg-config,
  qt6Packages,
  stdenv,
  libglvnd,
  wayland,
  # wayland-client,
}:
stdenv.mkDerivation (finalAttrs: {
  pname = "folio";
  version = "0.7.5";

  src = fetchFromGitHub {
    owner = "omacom";
    repo = "folio";
    rev = "v${finalAttrs.version}";
    hash = "sha256-VOLVGgpqnaYuVmDlHOQCTrRff4sOfRA7msDD89ZkYGE=";
  };

  nativeBuildInputs = [
    cmake
    pkg-config
    qt6Packages.wrapQtAppsHook
  ];


  buildInputs = [
    qt6Packages.qtbase
    qt6Packages.qtdeclarative
    qt6Packages.qtwayland
    wayland
    libglvnd # or libGL
    # wayland-client
    glib
    fontconfig
  ];

  # https://github.com/omacom/folio/tree/main/share
  desktopItems = [ "folio.desktop" ];

  # TODO: fix desktop apps
  installPhase = ''
    install -m0755 -Dt $out/bin/ folio
    # install -m0644 -Dt $out/share/applications ../share/folio.desktop
    # install -m0644 -Dt $out/share/icons/hicolor/scalable/apps ../share/folio.svg
  '';

  meta = {
    description = "Omarchy's file manager: airy, keyboard-first, and following the theme";
    homepage = "https://github.com/omacom/folio";
    license = lib.licenses.mit;
    mainProgram = "folio";
    platforms = lib.platforms.linux;
  };
})

# qt.qpa.wayland: EGL not available
# QRhiGles2: Failed to create temporary context
# QRhiGles2: Failed to create context
# Failed to create RHI (backend 2)
# Failed to initialize graphics backend for OpenGL.
# Aborted                    (core dumped) /nix/store/9hc04gw9x7ag8fdz8ggy1kbnknkhc7y5-folio-0.7.5/bin/folio
