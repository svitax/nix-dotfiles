{
  lib,
  pkgs,
  epkgs,
}:
epkgs.melpaBuild {
  pname = "mcp-server";
  version = "0-unstable-2026-11-10";
  src = pkgs.fetchFromGitHub {
    owner = "rhblind";
    repo = "emacs-mcp-server";
    rev = "6509202560334fbbd6e989c600293c860ca76be0";
    hash = "sha256-yF0ojr/+CGhCA7lhzhUijQ6qcWC6jY6EbgK6+8TM7jo=";
  };
  recipe = pkgs.writeText "recipe" ''
    (mcp-server :fetcher github :repo "rhblind/emacs-mcp-server"
                :files ("*.el" "tools/*.el"))
  '';
  meta = {
    description = "Pure Elisp MCP server exposing Emacs to LLM clients";
    homepage = "https://github.com/rhblind/emacs-mcp-server";
    license = lib.licenses.gpl3Plus;
  };
}
