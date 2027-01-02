{
  lib,
  rustPlatform,
  fetchFromGitHub,
}:
rustPlatform.buildRustPackage (finalAttrs: {
  pname = "agent-desktop";
  version = "1.4.1";

  src = fetchFromGitHub {
    owner = "vercel-labs";
    repo = "agent-desktop";
    tag = "v${finalAttrs.version}";
    hash = "sha256-rdCc8/bB492yPF1vXKRW+snH+UDpE8eka07FtZKfaQ4=";
  };

  cargoHash = "sha256-OgHVd55gDpuMbEZGdOIEr4DHsH2PDm34uMeZR3PKIOI=";

  cargoBuildFlags = [
    "--package=agent-desktop"
    "--package=agent-desktop-linux"
  ];

  doCheck = false;

  meta = {
    description = "Computer use for AI agents through the OS accessibility tree";
    homepage = "https://github.com/vercel-labs/agent-desktop";
    changelog = "https://github.com/vercel-labs/agent-desktop/blob/v${finalAttrs.version}/CHANGELOG.md";
    license = lib.licenses.asl20;
    mainProgram = "agent-desktop";
    platforms = lib.platforms.linux;
  };
})
