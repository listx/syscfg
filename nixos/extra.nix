{ config, pkgs, ... }:

{
  imports = [
    ./minimal.nix
    /home/l/prog/melby/gleam/nixos-module.nix
  ];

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

    notmuch
    lieer

    imagemagick

    ffmpeg
    gnupg
    graphviz
    pass
    zathura

    ghostty

    # Web
    firefox

    # Wayland
    libnotify # notify-send
    mako
    swayidle
    wl-clipboard

    # Cryptography
    openssl
    pinentry-curses
    cryptsetup

    # Net
    bind # dig
    rsync
    wget
    curl
    inetutils # ping
    dhcpcd
    rtorrent

    # Docs
    man-pages

    # Filesystem
    inotify-tools

    # Audio/Video
    mpv
    flac
    rsgain
    pavucontrol
    pulseaudio

    # Document processing
    pandoc

    # Containerization
    docker
  ];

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

  xdg.mime.defaultApplications = {
    "text/html" = "firefox.desktop";
    "x-scheme-handler/http" = "firefox.desktop";
    "x-scheme-handler/https" = "firefox.desktop";
  };

  programs.nix-ld.enable = true;

  services.speechd.enable = false;

  services.melby.enable = true;

  virtualisation.docker.enable = true;
  virtualisation.docker.storageDriver = "overlay2";

  # Enable CUPS to print documents.
  services.printing.enable = true;

  users.extraUsers.l.extraGroups = [
    "wheel"
    "docker"
  ];
}
