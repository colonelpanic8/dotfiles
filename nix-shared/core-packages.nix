# Lightweight, cross-platform CLI essentials shared by appliances, standalone
# hosts, rescue media, and full workstations.
{pkgs}:
with pkgs; [
  alejandra
  bind
  btop
  cachix
  curl
  direnv
  fastfetch
  fd
  file
  gawk
  gh
  git
  htop
  jq
  just
  lsof
  ncdu
  neovim
  pass
  pstree
  rclone
  ripgrep
  rsync
  skim
  tmux
  tree
  unzip
  vim
  wget
  zellij
]
