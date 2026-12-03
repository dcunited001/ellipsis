{
  stdenv,
  lib,
  fetchFromGitHub,
  installShellFiles,
  makeWrapper,
  python3,
  gobject-introspection,
}:
let
  pythonEnv = python3.withPackages (ps: [
    ps.pygobject3
  ]);

  # TODO: inject ttfx from flake (my flake probably makes this too weird and i am nixdumb)
  # ttfx = inputs.ttfx.inputs.packages.${pkgs.stdenv.hostPlatform.system}.ttfx;
in

# this is probably a terrible idea. also, nothing in ./share/omarchy shows up
# in the user's profile when added to users.users.dc.packages...
#
# test with `nix shell .#omarchy-quattro` or with nix build

# simple Qt-based apps
# TODO: hype https://github.com/omacom/hype/blob/master/CMakeLists.txt
stdenv.mkDerivation rec {
  pname = "omarchy-quattro";
  name = "omarchy-quattro-${version}";
  version = "4.5.0"; # increment revision number when package changes

  src = fetchFromGitHub {
    owner = "basecamp";
    repo = "omarchy";
    rev = "v${version}";
    # rev = "${commit}";
    hash = "sha256-uuihai61/LOa2CTrf6bIIBH5EqBatKHyv1wvJSbeA4w=";
  };

  # NOTE: from time to time, you may need to clear ~/.cache/quickshell

  # TODO: check uwsm setup (omarchy expects mise in uwsm environment)
  # TODO: compare environments
  # TODO: (hopefully) fix whatever confusing issues occur with hyprlock & omarchy shell locking
  # TODO: missing the patched fonts from pkgs.omarchy.org

  nativeBuildInputs = [
    installShellFiles
    makeWrapper
    pythonEnv
  ];

  buildInputs = [
    gobject-introspection
  ];

  # propagatedBuildInputs = [ ttfx ];

  # can't be known in advance: set in the user's environment...
  # OMARCHY_PATH = "/run/current-system/sw/share/omarchy";
  # OMARCHY_PATH = "$HOME/.nix-profile/share/omarchy";

  installPhase = ''
    runHook preInstall

    substituteInPlace "default/hypr/omarchy.lua" \
      --replace-fail "require(\"default.hypr.autostart\")" "-- require(\"default.hypr.autostart\")"

    substituteInPlace "bin/omarchy-crash-watch" \
      --replace-fail "    announce " "    # announce "

    install -d "$out/share/omarchy"
    cp -r "applications" "$out/share/omarchy"
    cp -r "bin" "$out/share/omarchy"
    cp -r "config" "$out/share/omarchy" 
    cp -r "default" "$out/share/omarchy" 
    cp -r "install" "$out/share/omarchy" 
    cp -r "shell" "$out/share/omarchy" 
    cp -r "themes" "$out/share/omarchy"

    # i don't need these. the second is only used in omarchy package updates
    rm "$out/share/omarchy/bin/omarchy-sudo-passwordless"
    rm "$out/share/omarchy/bin/omarchy-sudo-keepalive"
    install -t "$out/share/omarchy" "icon.txt" 
    install -t "$out/share/omarchy" "icon.png" 
    install -t "$out/share/omarchy" "logo.txt" 
    install -t "$out/share/omarchy" "logo.svg" 
    install -t "$out/share/omarchy" "version" 

    runHook postInstall
  '';

  # FIXME: doesn't patch shebangs: bin/omarchy-remove-service-{dropbox,tailscale}

  postInstall = ''
    patchShebangs $out/share/omarchy/bin

    for prog in $out/share/omarchy/bin/*; do
      if [ -f "$prog" ] && head -n1 "$prog" | grep -q "python"; then
        wrapProgram "$prog" \
          --prefix GI_TYPELIB_PATH : "$GI_TYPELIB_PATH"
      fi
    done

    installShellCompletion --bash --name omarchy.bash $out/share/omarchy/default/bash/completions
  '';

  doInstallCheck = true;

  meta = {
    description = "Beautiful, Modern & Opinionated Linux.";
    homepage = "https://github.com/basecamp/omarchy";

    license = lib.licenses.mit;
    platforms = lib.platforms.linux;
  };
}
