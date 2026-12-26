{
  fetchFromGitHub,
  lib,
  rustPlatform,
  shaderc,
  vulkan-loader,
}:

rustPlatform.buildRustPackage (finalAttrs: {
  pname = "ocak";
  version = "0.19.0";

  src = fetchFromGitHub {
    owner = "Mechres";
    repo = "ocak";
    rev = "057f97e254554c39e5a63e2b6835dbf92d903d99";
    hash = "sha256-K9hiCD53EPnxUS6gXBdwCS6bqe+bqf/lmu8EkOezXw8=";
  };

  cargoHash = "sha256-jksvkiOsG7OUPWSR7O8BF75swjeiMDorz25jJs5zQZ4=";

  patches = [
    ./patches/ocak-q3k-embed.patch
    ./patches/ocak-glimmer-reasoning-history.patch
    ./patches/ocak-swa-prompt-snapshots.patch
    ./patches/ocak-dflash-vram.patch
    ./patches/ocak-dflash-short-drafts.patch
    ./patches/ocak-dflash-restart.patch
  ];

  nativeBuildInputs = [ shaderc ];

  doCheck = false;

  postFixup = ''
    for f in $out/bin/*; do
      patchelf --add-rpath ${lib.getLib vulkan-loader}/lib "$f"
    done
  '';

  meta = {
    description = "LLM inference server for Vulkan GPUs with OpenAI and Anthropic APIs";
    homepage = "https://github.com/Mechres/ocak";
    license = lib.licenses.mit;
    platforms = lib.platforms.linux;
    mainProgram = "ocakd";
  };
})
