{
  inputs,
  ...
}:
{
  flake.modules.darwin.emacs-darwin = {
    nixpkgs.overlays = [ inputs.emacs-overlay.overlays.default ];
  };

  flake.modules.homeManager.emacs-darwin =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    let
      # macOS 26 draws an app whose icon is only an .icns file shrunk inside a
      # gray square. An Assets.car with a matching CFBundleIconName avoids that,
      # and liquid-glass is one of the few Emacs icons drawn for it.
      liquidGlassIcon =
        file: hash:
        pkgs.fetchurl {
          url = "https://raw.githubusercontent.com/d12frosted/homebrew-emacs-plus/a5a5209d3549f2be0e6092af8b4ff2f0a3940978/community/icons/liquid-glass/${file}";
          inherit hash;
        };
      emacsIconAssets = liquidGlassIcon "Assets.car" "sha256-DdMvR5RPKU2rvETrdINFZnvO2CDhpR6QpE/DaNzzfyE=";
      emacsIcon = liquidGlassIcon "icon.icns" "sha256-N+3n5lHuRsWpFP0RuYDJLD72kuQcsmduJRjQnk19Xek=";
      myEmacs = pkgs.emacs31.overrideAttrs (old: {
        patches = old.patches ++ [
          (pkgs.fetchpatch {
            url = "https://github.com/d12frosted/homebrew-emacs-plus/raw/a5a5209d3549f2be0e6092af8b4ff2f0a3940978/patches/emacs-31/system-appearance.patch";
            hash = "sha256-4+2U+4+2tpuaThNJfZOjy1JPnneGcsoge9r+WpgNDko=";
          })
          (pkgs.fetchpatch {
            url = "https://github.com/d12frosted/homebrew-emacs-plus/raw/a5a5209d3549f2be0e6092af8b4ff2f0a3940978/patches/emacs-31/round-undecorated-frame.patch";
            hash = "sha256-KCMEvJzN1OkwFYoMLpZghvdeoO1Ckcxk3Mo19YAf850=";
          })
          (pkgs.fetchpatch {
            url = "https://github.com/d12frosted/homebrew-emacs-plus/raw/a5a5209d3549f2be0e6092af8b4ff2f0a3940978/patches/emacs-31/fix-ns-x-colors.patch";
            hash = "sha256-oe3DFgEXwp0cZJl+ufWqTonaeWSliikTRsVDNbcy4Yw=";
          })
          ./ns-reopen-new-frame.patch
        ];
      });
      emacsPkg = (pkgs.emacsPackagesFor myEmacs).emacsWithPackages (epkgs:
        with epkgs; [
          modus-themes
          fontaine
          cursory
          lin
          rainbow-mode
          keycast
          visual-fill-column
          orderless
          vertico
          marginalia
          embark
          embark-consult
          avy
          link-hint
          consult
          consult-eglot
          consult-compile-multi
          move-text
          flymake-collection
          apheleia
          hl-todo
          dape
          devdocs
          diff-hl
          compile-multi
          envrc
          inheritenv
          jinx
          vterm
          ghostel
          treesit-grammars.with-all-grammars
          nix-mode
          nix-ts-mode
          nix-update
          ess
          pydoc
          dts-mode
          magit
          git-modes
          pdf-tools
          saveplace-pdf-view
          nov
          denote
          denote-org
          consult-denote
          biblio
          citar
          citar-denote
          citar-embark
          tmr
          notmuch
          consult-notmuch
          ol-notmuch
          slack
          shr-tag-pre-highlight
          elpher
          gptel
          gptel-agent
          gptel-quick
          nerd-icons
          nerd-icons-completion
          nerd-icons-dired
          nerd-icons-ibuffer
          nerd-icons-grep
          compile-multi-nerd-icons
          markdown-mode
          agent-shell
          agent-shell-macext
          agent-shell-ediff
          claude-code-ide
          exec-path-from-shell
        ]
      );

      # The Dock groups windows under the app bundle that holds the running
      # binary. The emacsWithPackages Emacs.app is a wrapper that execs a binary
      # in another store path, so its frames would never group under a pinned
      # icon. This bundle carries the real binary, and a launcher script next to
      # it sets up the package load path the way the wrapper does. The binary
      # keeps the name Emacs because it finds its dump and preloaded native code
      # by that name.
      emacsApp = pkgs.runCommand "emacs-app-${myEmacs.version}" { } ''
        base=${myEmacs}/Applications/Emacs.app/Contents
        app="$out/Applications/Emacs.app/Contents"
        mkdir -p "$app/MacOS"
        cp -R "$base/Info.plist" "$base/PkgInfo" "$base/Resources" "$app/"
        chmod -R u+w "$app"
        cp "$base/MacOS/Emacs" "$app/MacOS/Emacs"
        substitute ${emacsPkg}/Applications/Emacs.app/Contents/MacOS/.Emacs-wrapped "$app/MacOS/emacs-launcher" \
          --replace-fail "exec $base/MacOS/Emacs" 'exec "''${0%/*}/Emacs"'
        chmod +x "$app/MacOS/emacs-launcher"
        mkdir "$app/MacOS/bin"
        ln -s ${emacsPkg}/bin/emacsclient "$app/MacOS/bin/emacsclient"
        cp ${emacsIcon} "$app/Resources/Emacs.icns"
        cp ${emacsIconAssets} "$app/Resources/Assets.car"
        # plutil and codesign come from macOS, so this builds only with the Nix
        # sandbox off (the darwin default).
        /usr/bin/plutil -replace CFBundleExecutable -string emacs-launcher "$app/Info.plist"
        /usr/bin/plutil -replace CFBundleIconName -string Emacs "$app/Info.plist"
        /usr/bin/codesign --force --sign - "$out/Applications/Emacs.app"
      '';

      # The CLI tools without the wrapper Emacs.app, so emacsApp is the only
      # Emacs in Home Manager Apps.
      emacsCli = pkgs.symlinkJoin {
        name = "emacs-cli-${myEmacs.version}";
        paths = [ emacsPkg ];
        postBuild = "rm -r $out/Applications";
      };
    in
    {
      services.emacs = {
        enable = true;
        defaultEditor = true;
        package = emacsPkg;
      };

      # Run the daemon from the copy of emacsApp in Home Manager Apps, the
      # bundle you pin in the Dock, so its frames group under that icon.
      launchd.agents.emacs.config.ProgramArguments = lib.mkForce [
        "${config.home.homeDirectory}/${config.targets.darwin.copyApps.directory}/Emacs.app/Contents/MacOS/emacs-launcher"
        "--fg-daemon"
      ];

      home.packages = [
        emacsCli
        emacsApp
        pkgs.coreutils-prefixed
      ];

      home.file.".emacs.d/init.el".source = ./minimal-init.el;
    };
}
