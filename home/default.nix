{ config, pkgs, ... }:
{
  home.username = "alex";
  home.homeDirectory =
    if pkgs.stdenv.hostPlatform.isLinux then
      "/home/alex"
    else if pkgs.stdenv.hostPlatform.isDarwin then
      "/Users/alex"
    else
      abort "Unsupported platform";

  home.stateVersion = "23.11";
  programs.home-manager.enable = true;

  programs.nh = {
    enable = true;
    flake = "${config.home.homeDirectory}/dotfiles";
  };

  home.packages = with pkgs; [
    (aspellWithDicts (dicts: [ dicts.en ]))
    bat
    departure-mono
    dust
    fd
    file
    gh
    imagemagick
    iperf
    jq
    less
    multimarkdown
    nil
    nixd
    nixfmt
    nodejs_22
    pandoc
    ripgrep
    rustup
    tmux
    tree
    yt-dlp
  ];

  alexj.ghostty.enable = true;

  imports = [
    ./claude
    ./direnv
    ./emacs
    ./files
    ./fish
    ./ghostty
    ./git
    ./htop
    ./npm
    ./ssh
    ./tmux
    ./vim
    ./yomitan-api
  ];
}
