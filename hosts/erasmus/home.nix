{
  pkgs,
  outputs,
  ...
}:
{
  imports = [
    outputs.homeManagerModules.allModules
  ];

  modules = {
    ai = {
      antigravity.enable = true;
      claude-code.enable = true;
      codex.enable = true;
      mcp.enable = true;
      pi.enable = true;
      t3code.enable = true;
    };

    desktop = {
      applications = {
        anki.enable = true;
        discord.enable = true;
      };
      browsers = {
        chromium.enable = false;
        librewolf.enable = true;
        qutebrowser.enable = true;
      };
      desktop-environments = {
        xfce.enable = true;
      };
      media = {
        mpv.enable = true;
        yt-dlp.enable = true;
      };
    };

    documentation = {
      info.enable = true;
    };

    editors = {
      emacs = {
        enable = true;
        defaultEditor = true;
      };
    };

    nix.enable = true;

    services = {
      dropbox.enable = true;
    };

    shell = {
      bash.enable = true;
      direnv.enable = true;
      git.enable = true;
      mbsync.enable = true;
      msmtp.enable = true;
      notmuch.enable = true;
      starship.enable = true;
      timewarrior.enable = true;
      zoxide.enable = true;
    };
  };

  # Home Manager needs a bit of information about you and the paths it should
  # manage.
  home.username = "evermind";
  home.homeDirectory = "/home/evermind";

  # This value determines the Home Manager release that your configuration is
  # compatible with. This helps avoid breakage when a new Home Manager release
  # introduces backwards incompatible changes.
  #
  # You should not change this value, even if you update Home Manager. If you do
  # want to update the value, then make sure to first check the Home Manager
  # release notes.
  home.stateVersion = "24.05"; # Please read the comment before changing.

  # The home.packages option allows you to install Nix packages into your
  # environment.
  home.packages = with pkgs; [
    # # Adds the 'hello' command to your environment. It prints a friendly
    # # "Hello, world!" when run.
    # pkgs.hello
    # TODO extract home.packages into modules
    runelite
    remanager

    # # It is sometimes useful to fine-tune packages, for example, by applying
    # # overrides. You can do that directly here, just don't forget the
    # # parentheses. Maybe you want to install Nerd Fonts with a limited number of
    # # fonts?
    # (pkgs.nerdfonts.override { fonts = [ "FantasqueSansMono" ]; })

    # # You can also create simple shell scripts directly inside your
    # # configuration. For example, this adds a command 'my-hello' to your
    # # environment:
    # (pkgs.writeShellScriptBin "my-hello" ''
    #   echo "Hello, ${config.home.username}!"
    # '')
  ];

  # Home Manager is pretty good at managing dotfiles. The primary way to manage
  # plain files is through 'home.file'.
  home.file = {
    # # Building this configuration will create a copy of 'dotfiles/screenrc' in
    # # the Nix store. Activating the configuration will then make '~/.screenrc' a
    # # symlink to the Nix store copy.
    # ".screenrc".source = dotfiles/screenrc;

    # # You can also set the file content immediately.
    # ".gradle/gradle.properties".text = ''
    #   org.gradle.console=verbose
    #   org.gradle.daemon.idletimeout=3600000
    # '';
  };

  # Home Manager can also manage your environment variables through
  # 'home.sessionVariables'. These will be explicitly sourced when using a
  # shell provided by Home Manager. If you don't want to manage your shell
  # through Home Manager then you have to manually source 'hm-session-vars.sh'
  # located at either
  #
  #  ~/.nix-profile/etc/profile.d/hm-session-vars.sh
  #
  # or
  #
  #  ~/.local/state/nix/profiles/profile/etc/profile.d/hm-session-vars.sh
  #
  # or
  #
  #  /etc/profiles/per-user/evermind/etc/profile.d/hm-session-vars.sh
  #
  home.sessionVariables = {
    # EDITOR = "emacs";
  };

  # Let Home Manager install and manage itself.
  programs.home-manager.enable = true;

  # Allow unfree packages.
  # There is a known bug in HM about the fact that "allowUnfree = true;"
  # is broken when using HM standalone, so we need "allowUnfreePredicate =
  # true;"
  nixpkgs.config.allowUnfreePredicate = _: true;
}
