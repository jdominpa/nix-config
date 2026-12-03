{
  inputs,
  self,
  ...
}:
let
  install =
    { pkgs, ... }:
    {
      wrappers.emacs.enable = true;
      environment = {
        systemPackages = with pkgs; [
          # Needed outside emacs for a one-time claude subscription login so
          # that agent-shell's ACP can read the login data from ~/.claude.
          claude-code
          # Spellchecking backend for jinx. Kept as system packages because
          # enchant discovers dictionaries through the profile, not through PATH.
          hunspell
          hunspellDicts.en-us-large
          hunspellDicts.es-es
        ];
        variables = {
          EDITOR = "emacsclient --alternate-editor='emacs' -t";
          VISUAL = "emacsclient --alternate-editor='emacs' -c";
        };
      };
    };
in
{
  flake.modules.nixos.emacs = install;

  flake.modules.darwin.emacs = install;

  flake.wrappers.emacs =
    {
      lib,
      pkgs,
      wlib,
      ...
    }:
    let
      gitPkg = self.wrappers.git.wrap { inherit pkgs; };
      runtimePkgs = [
        # Same derivation the `git` package output is built from.
        gitPkg
        pkgs.nixd # Nix language server
        pkgs.ripgrep
        pkgs.claude-agent-acp # claude code for agent-shell
      ];
    in
    {
      imports = [ wlib.wrapperModules.emacs ];
      package =
        let
          base = if pkgs.stdenv.hostPlatform.isDarwin then pkgs.emacs else pkgs.emacs-pgtk;
        in
        # Track org's main branch (GNU-devel ELPA snapshot, pinned by the
        # emacs-overlay lock) for the new `org-latex-preview'. Overriding the
        # scope makes packages that depend on org use it too.
        base
        // {
          pkgs = base.pkgs.overrideScope (_: prev: { org = prev.elpaDevelPackages.org; });
        };
      emacsPackages =
        epkgs: with epkgs; [
          ace-window
          agent-recall
          agent-shell
          agent-shell-math-renderer
          auctex
          avy
          browse-at-remote
          cape
          cdlatex
          consult
          consult-denote
          consult-dir
          consult-eglot
          corfu
          dape
          denote
          denote-org
          diff-hl
          eglot-tempel
          eldoc-box
          embark
          embark-consult
          envrc
          exec-path-from-shell
          fontaine
          ghostel
          goggles
          hl-todo
          indent-bars
          jinx
          just-ts-mode
          kind-icon
          magit
          magit-todos
          marginalia
          (trivialBuild {
            pname = "math-delimiters";
            version = "0.1";
            src = inputs.math-delimiters;
          })
          meow
          modus-themes
          mu4e
          nael
          nix-ts-mode
          orderless
          org
          org-appear
          org-modern
          pdf-tools
          popper
          rainbow-delimiters
          rainbow-mode
          rustic
          rust-mode
          spacious-padding
          tempel
          treesit-grammars.with-all-grammars
          vertico
          ws-butler
        ];
      inherit runtimePkgs;
      userDirectory = "~/.emacs.d";
      earlyConfigFile = ''
        ;;; -*- lexical-binding: t -*-

        (defvar +core-config-directory
          (or (prog1 (getenv "EMACS_CONFIG_DIRECTORY")
                (setenv "EMACS_CONFIG_DIRECTORY" nil))
              "${./config}/")
          "Directory containing the files of the emacs configuration.
        It is set to the nix store copy of the configuration directory, unless
        EMACS_CONFIG_DIRECTORY names another one.")

        ;; Emacs re-derives the delayed defcustoms (`package-user-dir' and friends)
        ;; from `--init-directory' before this file runs, so anything under it that
        ;; needs to be written has to be pointed at `user-emacs-directory' by hand.
        (setq package-user-dir (expand-file-name "elpa" user-emacs-directory)
              package-gnupghome-dir (expand-file-name "elpa/gnupg" user-emacs-directory))

        (load (expand-file-name "early-init.el" +core-config-directory)
              nil 'nomessage 'nosuffix)
      '';
      # nix.el contains the elisp needed to integrate correctly the emacs
      # configuration with the wrapper's runtimePkgs
      configFile = ''
        ;;; -*- lexical-binding: t -*-

        (load (expand-file-name "init.el" +core-config-directory)
              nil 'nomessage 'nosuffix)
      ''
      +
        builtins.replaceStrings
          [ "@git@" "@runtimePath@" ]
          [ (lib.getExe gitPkg) (lib.makeBinPath runtimePkgs) ]
          (builtins.readFile ./config/nix.el);
      # Fix .app bundle on darwin
      wrapperVariants = lib.mkIf pkgs.stdenv.hostPlatform.isDarwin {
        Emacs = {
          binDir = "Applications/Emacs.app/Contents/MacOS";
          exePath = "Applications/Emacs.app/Contents/MacOS/Emacs";
        };
      };
    };
}
