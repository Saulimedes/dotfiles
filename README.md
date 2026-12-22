<p align="center">
  <img src=".github/images/nixfiles_image.svg" alt="Nixfiles" width="430">
</p>

<p align="center">
  <a href="https://github.com/Saulimedes/nixfiles/actions/workflows/check.yml"><img src="https://github.com/Saulimedes/nixfiles/actions/workflows/check.yml/badge.svg" alt="Check"></a>
  <img src="https://img.shields.io/badge/distro-NixOS-5277C3?logo=nixos&logoColor=white" alt="NixOS">
  <img src="https://img.shields.io/badge/wm-labwc-2E3440" alt="labwc">
  <img src="https://img.shields.io/badge/editor-emacs-7F5AB6?logo=gnuemacs&logoColor=white" alt="Emacs">
  <img src="https://img.shields.io/badge/shell-zsh-F15A24?logo=data:image/svg%2Bxml;base64,PHN2ZyB4bWxucz0iaHR0cDovL3d3dy53My5vcmcvMjAwMC9zdmciIHZpZXdCb3g9IjAgMCAyNCAyNCIgZmlsbD0ibm9uZSIgc3Ryb2tlPSIjZmZmIiBzdHJva2Utd2lkdGg9IjMiIHN0cm9rZS1saW5lY2FwPSJyb3VuZCIgc3Ryb2tlLWxpbmVqb2luPSJyb3VuZCI%2BPHBhdGggZD0iTTQgNmw2IDYtNiA2TTEzIDE4aDciLz48L3N2Zz4%3D" alt="Zsh">
</p>

## Use

```sh
sudo nixos-rebuild switch --flake ~/nixfiles
nix run .#build [host]     # build only
nix run .#update           # update, switch, gc
theme set NAME | next | toggle
project-new DIR [devops]
```

The checkout must live at `~/nixfiles`; `home/emacs` is linked live.

## Install

From the NixOS ISO as root:

```sh
nix-shell -p git
git clone https://github.com/Saulimedes/nixfiles && cd nixfiles
./install.sh HOST DISK
```

After the first login: `identity-setup`, `ssh-keygen -t ed25519`, then switch again for the private fonts.

New machine: copy `hosts/notipa1`, adjust, add a `mkHost` line to `flake.nix`.
