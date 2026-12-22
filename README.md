<p align="center">
  <img src=".github/images/dotfile_image.svg" alt="Dotfiles" width="430">
</p>

<p align="center">
  <a href="https://github.com/Saulimedes/dotfiles/actions/workflows/check.yml"><img src="https://github.com/Saulimedes/dotfiles/actions/workflows/check.yml/badge.svg" alt="Check"></a>
  <img src="https://img.shields.io/badge/distro-NixOS-5277C3?logo=nixos&logoColor=white" alt="NixOS">
  <img src="https://img.shields.io/badge/wm-labwc-2E3440" alt="labwc">
  <img src="https://img.shields.io/badge/editor-emacs-7F5AB6?logo=gnuemacs&logoColor=white" alt="Emacs">
  <img src="https://img.shields.io/badge/shell-zsh-F15A24?logo=zsh&logoColor=white" alt="Zsh">
</p>

# dotfiles

NixOS flake for `notipa1` (notebook) and `genmifo1` (desktop), Home Manager and per-project shells.

```
hosts/       machines
modules/     NixOS modules
home/        Home Manager, plain configs in home/config, scripts in home/bin
theme/       themes and the `theme` switcher
templates/   nix flake init -t dotfiles#project|devops
```

## Use

```sh
sudo nixos-rebuild switch --flake ~/dotfiles
nix run .#build [host]     # build only
nix run .#update           # update, switch, gc
theme set NAME | next | toggle
project-new DIR [devops]
```

The checkout must live at `~/dotfiles`; `home/emacs` and `home/config/nvim` are linked live.

## Install

From the NixOS ISO as root:

```sh
nix-shell -p git
git clone https://github.com/Saulimedes/dotfiles && cd dotfiles
./install.sh HOST DISK
```

After the first login: `identity-setup`, `ssh-keygen -t ed25519`, then switch again for the private fonts.

New machine: copy `hosts/notipa1`, adjust, add a `mkHost` line to `flake.nix`.
