{ config, lib, pkgs, ... }:

{
  imports = [ /Users/l/prog/melby/gleam/darwin-module.nix ];

  nixpkgs.config.allowUnfree = true;

  # List packages installed in system profile.
  environment.systemPackages = with pkgs; [
    babashka-unwrapped
    binutils
    bmon
    cachix
    difftastic
    dos2unix
    ((emacsPackagesFor emacs).emacsWithPackages (epkgs: [ epkgs.jinx ]))
    fd
    fzf
    gcal
    gh
    git
    git-filter-repo
    gnumake
    htop
    hunspellDicts.en_AU
    hunspellDicts.en_US
    jless
    jq
    jujutsu
    ncdu
    neovim
    niv
    nix-diff
    parallel
    protobuf
    python3
    ripgrep
    shellcheck
    sqlite # emacs' org-roam needs it
    tig
    tmux
    tokei
    tree
    unixtools.xxd
    util-linux
    zsh

    p7zip
    unzip
    unrar
    xz
    zip

    baekmuk-ttf
    corefonts
    dejavu_fonts
    ipafont
    libertine
    noto-fonts
    raleway
    source-code-pro
    source-sans
    source-serif
    source-han-sans
    source-han-serif
    source-han-mono
    terminus_font
    ubuntu-classic

    notmuch
    lieer

    imagemagick

    ffmpeg
    gnupg
    graphviz
    pass
    zathura

    ghostty-bin
    bashInteractive
    coreutils
    findutils
    gawk
    gnugrep
    gnused
    gnutar
    inkscape
    less
    procps
    texliveFull
    texlivePackages.raleway
  ];

  services.melby.enable = true;

  # Auto upgrade nix package and the daemon service.
  nix.package = pkgs.nix;

  # nix-direnv
  # See https://github.com/nix-community/nix-direnv.
  programs.direnv = {
    enable = true;
    package = pkgs.direnv;
    silent = false;
    loadInNixShell = true;
    direnvrcExtra = "";
    nix-direnv = {
      enable = true;
      package = pkgs.nix-direnv;
    };
  };

  # Create /etc/zshrc that loads the nix-darwin environment.
  programs.zsh.enable = true; # default shell on catalina

  # Used for backwards compatibility, please read the changelog before changing.
  # $ darwin-rebuild changelog
  system.stateVersion = 4;

  # Set primary user, because nix-darwin requires it (for now) as part of the
  # migration to use "sudo darwin-rebuild".
  #
  # https://github.com/nix-darwin/nix-darwin/blob/fa6120c32f10bd2aac9e8c9a6e71528a9d9d823b/modules/system/primary-user.nix#L53-L58
  system.primaryUser = "l";
  nix.settings.trusted-users = [ "root" "l" ];

  # Disable default "walters" prompt, which adds an annoying green PWD string at the far right hand side of the terminal.
  programs.zsh.promptInit = "";

  environment.variables.SHELL = "${pkgs.zsh}/bin/zsh";
  environment.variables.LANG = "en_US.UTF-8";
}
