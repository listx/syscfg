let
  sources = import ./nix/sources.nix;
  pkgs = import sources.nixpkgs { };
  git-hooks = import sources."git-hooks.nix";

  # 3. Configure the pre-commit checks
  pre-commit-check = git-hooks.run {
    src = ./.;
    hooks = {
      shellcheck = {
        enable = true;
        excludes = [
          "script/aex.sh"
          "nixos/w0/syschdemd.sh"
          "\\.(zsh|zshrc|zprofile|zshenv)$"
          "zsh/*"
        ];
      };
      editorconfig-checker.enable = true;
    };
    package = pkgs.prek;
  };
  lilacSrc = builtins.fetchGit {
    url = "https://github.com/listx/lilac";
    ref = "refs/tags/v0.4.0.0";
    name = "lilac";
    submodules = true;
  };

  lilacPkg = import "${lilacSrc}/nix/release.nix" { rev = lilacSrc.rev; };
in
pkgs.mkShell {
  name = "syscfg-dev-shell";

  buildInputs = with pkgs; [
    lilacPkg
    babashka #
    editorconfig-checker
    pikchr
    shellcheck
    nixfmt
    niv
    ormolu
    parinfer-rust
    shfmt
    vale
    prek
  ] ++ pre-commit-check.enabledPackages;

  shellHook = ''
    echo -e "\n$(tput setaf 4)"
    echo Syscfg | ${pkgs.figlet}/bin/figlet
    echo -e "$(tput sgr0)\n"
    echo "Using nixpkgs commit: ${sources.nixpkgs.rev} ${pkgs.lib.version}"
    echo "Lilac version: $(lilac --version)"
    echo
    ${pre-commit-check.shellHook}
  '';
}
