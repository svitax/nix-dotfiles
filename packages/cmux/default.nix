{
  _7zz,
  fetchurl,
  lib,
  makeBinaryWrapper,
  stdenvNoCC,
}:
stdenvNoCC.mkDerivation (finalAttrs: {
  pname = "cmux";
  version = "0.64.22";

  __structuredAttrs = true;
  strictDeps = true;

  src = fetchurl {
    url = "https://github.com/manaflow-ai/cmux/releases/download/v${finalAttrs.version}/cmux-macos.dmg";
    hash = "sha256-/RSNujUZ/n0wiEQInOTQYrF3ObpkViPwWPZ6ZHmM6iU=";
  };

  nativeBuildInputs = [
    _7zz
    makeBinaryWrapper
  ];

  sourceRoot = ".";
  unpackCmd = "7zz x -snld -xr'!*:com.apple.*' $curSrc";

  installPhase = ''
    runHook preInstall

    mkdir -p "$out/Applications" "$out/bin"
    cp -R cmux.app "$out/Applications/"
    makeBinaryWrapper \
      "$out/Applications/cmux.app/Contents/Resources/bin/cmux" \
      "$out/bin/cmux"

    runHook postInstall
  '';

  dontFixup = true;

  meta = {
    description = "Native macOS terminal built on Ghostty, designed for AI coding agents";
    homepage = "https://cmux.com";
    changelog = "https://github.com/manaflow-ai/cmux/releases/tag/v${finalAttrs.version}";
    license = lib.licenses.gpl3Plus;
    sourceProvenance = with lib.sourceTypes; [ binaryNativeCode ];
    mainProgram = "cmux";
    platforms = lib.platforms.darwin;
  };
})
