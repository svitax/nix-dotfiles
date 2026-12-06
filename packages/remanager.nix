{
  lib,
  stdenv,
  buildGoModule,
  fetchFromGitHub,
  fetchNpmDeps,
  npmHooks,
  nodejs,
  autoPatchelfHook,
  pkg-config,
  wrapGAppsHook4,
  gtk4,
  webkitgtk_6_0,
  libsoup_3,
  glib-networking,
}:
let
  version = "2.0.1";

  src = fetchFromGitHub {
    owner = "rmitchellscott";
    repo = "reManager";
    tag = "v${version}";
    hash = "sha256-shaqIwIrH3iqnb5JdjVo3pgVY7DFnfLgxWjS9kM/nhc=";
  };

  wailsSrc = fetchFromGitHub {
    owner = "wailsapp";
    repo = "wails";
    tag = "v3.0.0";
    hash = "sha256-7t4mFX9laPX2pvoom7qSCm/TxxPIWey2u0f3kDjqQFU=";
  };

  frontend = stdenv.mkDerivation {
    pname = "remanager-frontend";
    inherit version;
    src = "${src}/frontend";

    npmDeps = fetchNpmDeps {
      src = "${src}/frontend";
      hash = "sha256-535c/2f6OtiZtlsQKlQfFMSivmMlSd3LRRXRbj9pPFg=";
    };

    nativeBuildInputs = [
      nodejs
      npmHooks.npmConfigHook
      autoPatchelfHook
    ];
    buildInputs = [ stdenv.cc.cc.lib ];
    autoPatchelfIgnoreMissingDeps = [ "libc.musl-x86_64.so.1" ];

    buildPhase = ''
      runHook preBuild
      find node_modules -type d -name '*-musl' -prune -exec rm -rf {} +
      autoPatchelf node_modules
      npm run build
      runHook postBuild
    '';

    installPhase = ''
      runHook preInstall
      cp -r dist $out
      runHook postInstall
    '';
  };
in
buildGoModule {
  pname = "remanager";
  inherit version src;

  vendorHash = "sha256-W4O1opxLcOL8o1D1mLwiUVcXAuxbN0Gbp9KUpBeCQ00=";

  postPatch = ''
    mkdir -p third_party
    cp -r ${wailsSrc}/v3 third_party/wails-v3
    chmod -R u+w third_party/wails-v3
  '';

  # main.go embeds frontend/dist
  preBuild = ''
    cp -r ${frontend} frontend/dist
    chmod -R u+w frontend/dist
  '';

  nativeBuildInputs = [
    pkg-config
    wrapGAppsHook4
  ];

  buildInputs = [
    gtk4
    webkitgtk_6_0
    libsoup_3
    glib-networking
  ];

  subPackages = [ "." ];
  tags = [ "production" ];
  ldflags = [
    "-s"
    "-w"
    "-X main.version=v${version}"
  ];

  # integration tests expect a tablet
  doCheck = false;

  postInstall = ''
    install -Dm644 flatpak/io.scottlabs.reManager.desktop \
      $out/share/applications/io.scottlabs.reManager.desktop
    install -Dm644 flatpak/io.scottlabs.reManager.metainfo.xml \
      $out/share/metainfo/io.scottlabs.reManager.metainfo.xml
    install -Dm644 assets/icon.svg \
      $out/share/icons/hicolor/scalable/apps/io.scottlabs.reManager.svg
  '';

  meta = {
    description = "Desktop app for managing mods on reMarkable tablets";
    homepage = "https://github.com/rmitchellscott/reManager";
    license = lib.licenses.gpl3Only;
    mainProgram = "reManager";
    platforms = lib.platforms.linux;
  };
}
