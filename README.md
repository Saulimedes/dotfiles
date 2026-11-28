# dotfiles

One flake for the machines (`notipa1` notebook, `genmifo1` desktop), the user environment
(Home Manager) and per-project environments. Chezmoi and mise are gone.

```
flake.nix            hosts, templates, lib.mkProjectShell, apps
hosts/<name>/        machine specifics (hardware, disko, which modules)
modules/*.nix        NixOS modules: base, desktop (niri), laptop, podman, vpn, ...
home/                Home Manager: shell, desktop (systemd user units), emacs, projects
home/config/         plain config files, linked into ~/.config (fish, kitty, niri, noctalia plugins, nvim ...)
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

Without NixOS, `home/emacs/install.sh` links the Emacs config into `~/.emacs.d` (Emacs 29 or newer); the
first start installs the packages listed in `home/emacs/packages.txt` from ELPA and MELPA.
## Themes

`theme` switches GTK (theme, icons, libadwaita color-scheme), Emacs, mako, kitty,
ghostty, btop, Noctalia (bar, lock screen, launcher, control center) and the niri borders and background
together, live, without a rebuild:

```sh
theme list | current
theme set gruvbox        # tokyo-night, tokyo-night-light, nord, gruvbox, gruvbox-light
theme next               # Super+Shift+T
theme toggle             # light <-> dark counterpart, Super+Alt+T
```

Themes are base16 palettes (from `pkgs.base16-schemes`) plus a GTK theme and icon theme, defined in
`theme/default.nix`. Add one by adding an attribute there. Emacs maps the palette onto modus-themes
(`my/apply-nix-theme`, also `M-x`-callable).
Palettes picked in Noctalia (built-in, community or from the wallpaper) are applied to the same apps.

## Per-project environments

```sh
project-new ~/Projects/acme            # template "project"; or: project-new DIR devops
```

creates a flake devShell + `.envrc` and a git-ignored identity inside the project: its own SSH key
(`ssh` in the shell only ever offers that key), GPG home, pass store, and `KUBECONFIG`, AWS, OCI,
Azure, gcloud, Vault and Terraform state. `cd` into it activates everything via direnv; leaving
restores the global environment. Tools come from `packages` in the project's `flake.nix`.

## Bootstrapping

The repo must end up at `~/dotfiles` on every machine. Nothing is fetched at rebuild time:
rebuilds are pure, the one network-dependent step (private fonts) is a best-effort activation hook.

### A. Fresh install on bare metal (live ISO)

1. Boot the NixOS minimal ISO, get network (`nmtui` or plug in a cable), become root: `sudo -i`.
2. Get the repo (any directory, it gets copied to the new system):
   ```sh
   nix-shell -p git
   git clone https://github.com/<you>/dotfiles && cd dotfiles && git checkout nixos
   ```
3. Optional: pre-seed the git identity so it is in place on first login (kept out of the public repo):
   ```sh
   printf '[user]\n  name = Your Name\n  email = you@example.org\n' > /tmp/git-identity
   ```
4. Install. This asks for the LUKS passphrase and the user password, wipes the disk after you retype
   its path, partitions it with disko (`hosts/<host>/disko.nix`), generates
   `hosts/<host>/hardware-configuration.nix`, runs `nixos-install`, sets the password, and copies the
   repo to `/home/becker/dotfiles`:
   ```sh
   ./install.sh notipa1 /dev/nvme0n1
   ```
5. Reboot, log in (tuigreet runs `niri-session`, which exports the environment to systemd and starts
   `graphical-session.target`), which brings up mako, Noctalia (bar and lock screen), the polkit agent,
   and the Emacs daemon.
6. Commit the generated hardware config (the install copied it into `~/dotfiles/hosts/<host>/`):
   ```sh
   cd ~/dotfiles && git add hosts && git commit -m "hardware config for <host>"
   ```

### B. Existing NixOS machine (or migrating off the old chezmoi setup)

```sh
git clone https://github.com/<you>/dotfiles ~/dotfiles && cd ~/dotfiles && git checkout nixos
# migrating from chezmoi: mv ~/.local/share/chezmoi ~/dotfiles   (instead of cloning)
nix run .#build notipa1                              # build first: no root, no switch
sudo nixos-rebuild switch --flake ~/dotfiles#notipa1 # then switch (hostname is picked automatically afterwards)
```

Existing files in the way of a link (an old `~/.config/foo`) make Home Manager refuse to activate and
name the file: move it away and switch again. If you used chezmoi before, the old
`~/.config/chezmoi/chezmoi.toml` is read once to seed your git identity.

### C. Adding a machine

1. `mkdir hosts/<name>`, copy `hosts/notipa1/{default.nix,disko.nix}` and adjust (hostname, modules, disk layout).
2. Add one `mkHost` line to `flake.nix`.
3. Install as in A, or on a machine that already runs NixOS, generate the hardware config there:
   `nixos-generate-config --show-hardware-config > hosts/<name>/hardware-configuration.nix`.
   `genmifo1` still carries a placeholder hardware config and has no `disko.nix`: write one, or install
   with the regular NixOS installer and use B.

### After the first login

Do these once per machine:

```sh
identity-setup                 # git/jj name + email, skip if seeded in A.3 or from chezmoi.toml
ssh-keygen -t ed25519          # your own key; add the public key to GitHub
cd ~/dotfiles && git remote set-url origin git@github.com:<you>/dotfiles.git   # if cloned over https
sudo nixos-rebuild switch --flake ~/dotfiles   # second switch: now fetches the private BerkeleyMono fonts over ssh
theme set tokyo-night          # pick a theme (applied at every activation as well)
```

Check that the session came up:

```sh
systemctl --user status graphical-session.target niri mako noctalia emacs
journalctl --user -u emacs -b  # when the Emacs popups (Super+Alt+Space launcher, Super+Tab windows) misbehave
emacs-popup launcher           # run from a terminal inside niri to see errors
```

Not managed by Nix, set up by hand: Bitwarden/Brave sign-in, VPN credentials, GPG key import
(`gpg --import`), mpv plugins, Qt theming.

### Desktop: niri

[niri](https://github.com/YaLTeR/niri) is a scrollable-tiling compositor: windows sit in columns on an
infinite horizontal strip, workspaces stack vertically. Config: `home/config/niri/config.kdl`; niri reloads
it (and the generated `theme.kdl` next to it) on save, no restart. Keys (Super):

| Keys | Action |
| --- | --- |
| `Space` / `S` / `V` / `Shift+W` / `Esc` | Noctalia launcher / control center / clipboard / wallpaper / lock |
| `Alt+Space` / `Tab` / `C` / `Shift+Esc` | Emacs popups: launcher / window switcher / capture / power |
| `Return` / `Shift+Return` / `B` / `E` | kitty / Emacs vterm / browser / Emacs frame |
| `H J K L` or arrows | focus column / window; add `Shift` to move |
| `1`-`9`, `Shift+1`-`9` | focus workspace / move column there |
| `R`, `-`, `=`, `M` | cycle width presets, resize column, maximize column |
| `[` `]` | pull the neighbour window into the column / push it out |
| `F`, `Shift+F`, `Alt+F`, `W` | fullscreen, float, float/tile focus, tabbed column |
| `Alt` + left drag / right drag | move / resize any window (floating or tiled) |
| `P` | displays: resolution, scale, rotation, position, main screen (Emacs popup; Save remembers the layout per monitor in `~/.config/niri/outputs.kdl`) |
| `O` | overview |
| `Shift+T`, `Alt+T` | next theme, light/dark toggle |
| `Print` or `Shift+S`, `Ctrl+Print`, `Alt+Print`, `Shift+Print` | screenshot region / screen / window / annotate |

The old Hyprland special workspace (scratchpad) and master layout have no niri equivalent; overview and
floating windows cover most of it. If a session misbehaves, switch to a TTY (Ctrl+Alt+F3) and run
`sudo nixos-rebuild switch --rollback`.
