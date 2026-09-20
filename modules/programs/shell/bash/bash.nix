{
  ...
}:
{
  flake.modules.homeManager.bash =
    { lib, pkgs, ... }:
    let
      common = {
        home.file.".local/share/my_bash/dircolors".source = ./dircolors;

        home.packages = with pkgs; [
          fd
          libqalculate
          ripgrep
        ];

        programs.bash = {
          enable = true;
          initExtra = ''
            _checkexec ()
            {
                command -v "$1" > /dev/null
            }

            if [ "$TERM" = "dumb" ] && [ "$INSIDE_EMACS" ] || [ "$TERM" = "dumb-emacs-ansi" ] && [ "$INSIDE_EMACS" ]
            then
                PAGER="cat"
                alias less="cat"
                TERM=dumb-emacs-ansi
                COLORTERM=1
            else
                export PAGER="less --quit-at-eof"
            fi

            if _checkexec dircolors
            then
                dircolors_data="$HOME/.local/share/my_bash/dircolors"
                test -r $dircolors_data && eval "$(dircolors -b ''${dircolors_data})" || eval "$(dircolors -b)"
            fi

            vterm_printf() {
              if [ -n "$TMUX" ] && ([ "''${TERM%%-*}" = "tmux" ] || [ "''${TERM%%-*}" = "screen" ]); then
                  printf "\ePtmux;\e\e]%s\007\e\\" "$1"
              elif [ "''${TERM%%-*}" = "screen" ]; then
                  printf "\eP\e]%s\007\e\\" "$1"
              else
                  printf "\e]%s\e\\" "$1"
              fi
            }

            if [ -n "$INSIDE_EMACS" ] && [ "$INSIDE_EMACS" = "vterm" ]; then
              vterm_prompt_end() {
                vterm_printf "51;A$(whoami)@$(hostname):$(pwd)"
              }
              vterm_osc7() {
                vterm_printf "7;file://$(hostname)$(pwd)"
              }
              PROMPT_COMMAND="''${PROMPT_COMMAND:+$PROMPT_COMMAND; }vterm_prompt_end; vterm_osc7"
            fi
          '';
        };
      };

      darwin = {
        programs.bash.profileExtra = ''
          export BASH_SILENCE_DEPRECATION_WARNING=1
        '';

        programs.bash.initExtra = ''
          [[ "$TERM_PROGRAM" == "kiro" ]] && . "$(kiro --locate-shell-integration-path bash)"
        '';
      };

      nixos = { };
    in
    lib.mkMerge [
      common
      (lib.mkIf pkgs.stdenv.hostPlatform.isDarwin darwin)
      (lib.mkIf pkgs.stdenv.hostPlatform.isLinux nixos)
    ];
}
