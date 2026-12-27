{ config, lib, ... }:
let
  serverSkills = {
    github.github-mcp = ./github-mcp;
  };

  skills = lib.concatMapAttrs (
    server: serverSkill: lib.optionalAttrs (config.programs.mcp.servers ? ${server}) serverSkill
  ) serverSkills;
in
{
  config.programs = {
    claude-code = { inherit skills; };
    codex = { inherit skills; };
    antigravity-cli = { inherit skills; };
  };
}
