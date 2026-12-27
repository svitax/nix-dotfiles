{
  lib,
  buildNpmPackage,
  fetchFromGitHub,
}:
buildNpmPackage (finalAttrs: {
  pname = "pi-claude-bridge";
  version = "0.13.4";

  src = fetchFromGitHub {
    owner = "elidickinson";
    repo = "pi-claude-bridge";
    tag = "v${finalAttrs.version}";
    hash = "sha256-YApZGZhyrk3KciaXIlUHOINyz0E+0XcSIUXqyQJTOoQ=";
  };

  npmDepsHash = "sha256-744bkTATnfqT9K7nDT0xW4WWjrHSPw+5lxPHiKsg6B0=";

  npmFlags = [ "--legacy-peer-deps" ];

  npmPruneFlags = [ "--omit=optional" ];

  dontNpmBuild = true;

  meta = {
    description = "Pi extension that uses Claude Code through the Agent SDK as a model provider";
    homepage = "https://github.com/elidickinson/pi-claude-bridge";
    license = lib.licenses.mit;
  };
})
