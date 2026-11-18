# dotfiles

One flake for the machines (`notipa1` notebook, `genmifo1` desktop), the user environment
(Home Manager) and per-project environments. Chezmoi and mise are gone.

```
flake.nix            hosts, templates, lib.mkProjectShell, apps
hosts/<name>/        machine specifics (hardware, disko, which modules)
modules/*.nix        NixOS modules: base, desktop (Hyprland), laptop, podman, vpn, ...
home/                Home Manager: shell, desktop (systemd user units), emacs, projects
home/config/         plain config files, linked into ~/.config (fish, kitty, hypr, waybar, nvim ...)
home/emacs/          Emacs Lisp config, symlinked in place so edits need no rebuild
home/bin/            scripts linked to ~/.local/bin
theme/               theme definitions + the `theme` switcher
lib/project.nix      isolated per-project devShell
templates/           `nix flake init -t dotfiles#project|devops`
```

The checkout lives at `~/dotfiles` (`dotfilesDir` in `flake.nix`): Emacs and nvim config are symlinked from it.

## Day to day

```sh
sudo nixos-rebuild switch --flake ~/dotfiles   # or: nix run .#update (also collects garbage)
nix run .#build [host]                         # build only, no root, no switch
nix flake update                               # bump inputs
```

Edit files under `home/emacs/` and `home/config/nvim/` directly. Everything else needs a rebuild.
New machine: `hosts/<name>/default.nix`, one `mkHost` line in `flake.nix`. Install with `install.sh HOST DISK`.

## Themes

`theme` switches GTK (theme, icons, libadwaita color-scheme), Emacs, waybar, mako, kitty,
ghostty, hyprlock, btop and the Hyprland borders together, live, without a rebuild:

```sh
theme list | current
theme set gruvbox        # tokyo-night, tokyo-night-light, nord, gruvbox, gruvbox-light
theme next               # Super+Shift+T
theme toggle             # light <-> dark counterpart, Super+Alt+T
```

Themes are base16 palettes (from `pkgs.base16-schemes`) plus a GTK theme and icon theme, defined in
`theme/default.nix`. Add one by adding an attribute there. Emacs maps the palette onto modus-themes
(`my/apply-nix-theme`, also `M-x`-callable).

## Per-project environments

```sh
project-new ~/Projects/acme            # template "project"; or: project-new DIR devops
```

creates a flake devShell + `.envrc` and a git-ignored identity inside the project: its own SSH key
(`ssh` in the shell only ever offers that key), GPG home, pass store, and `KUBECONFIG`, AWS, OCI,
Azure, gcloud, Vault and Terraform state. `cd` into it activates everything via direnv; leaving
restores the global environment. Tools come from `packages` in the project's `flake.nix`.

## First boot

- `identity-setup` writes your git/jj name and email (kept out of this public repo).
- BerkeleyMono comes from the private fonts repo, cloned to `~/.local/share/fonts` on activation when SSH
  access is available.
- The Hyprland session starts `hyprland-session.target`; waybar, mako, hypridle, the polkit agent,
  wl-clip-persist and the Emacs daemon are systemd user units (`systemctl --user status waybar`).
