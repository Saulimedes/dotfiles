# dotfiles

One flake for the machines (`notipa1` notebook, `genmifo1` desktop), the user environment
(Home Manager) and per-project environments. Chezmoi and mise are gone.

```
flake.nix            hosts, templates, lib.mkProjectShell, apps
hosts/<name>/        machine specifics (hardware, disko, which modules)
modules/*.nix        NixOS modules: base, desktop (labwc), laptop, podman, vpn, ...
home/                Home Manager: shell, desktop (labwc config), emacs, projects
home/config/         plain config files, linked into ~/.config (kitty, labwc, sfwbar, nvim ...)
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

`theme` switches GTK (theme, icons, libadwaita color-scheme), Emacs, kitty,
ghostty and btop together, live, without a rebuild:

```sh
theme list | current
theme set gruvbox        # see `theme list`
theme next            
theme toggle             # light <-> dark counterpart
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

## Secrets

[SecretSpec](https://secretspec.dev) reads from Bitwarden. Once: `bw login`
(`bw config server <url>` first if not on bitwarden.com). Per shell: `bwu` to
unlock, `bwl` to lock.

```
secretspec init                       # writes secretspec.toml in a project
secretspec set API_KEY                # stored as secretspec/<project>/<profile>/API_KEY
secretspec run -- ./start             # secrets as environment variables
```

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
5. Reboot and log in through noctalia-greeter; pick the labwc session.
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
sudo nixos-rebuild switch --flake ~/dotfiles   # second switch: now fetches the private OpenMono and other fonts over ssh
theme set tokyo-night          # pick a theme (applied at every activation as well)
```

Not managed by Nix, set up by hand: Bitwarden/Brave sign-in, VPN credentials, GPG key import
(`gpg --import`), mpv plugins, Qt theming, appearance beyond `theme`.

### Desktop: labwc

[labwc](https://labwc.github.io) with sfwbar (panel), fuzzel (launcher), mako (notifications), swaylock and
Luciole (files). Config: `home/config/labwc/` and `home/config/sfwbar/`; after a rebuild apply it with `pkill -HUP -x labwc`.
Displays: `wdisplays`; to remember a layout write `~/.config/kanshi/config`. Keys (Super):

| Keys | Action |
| --- | --- |
| tap `Super` or `Space` / `V` | launcher / clipboard history |
| `Return` / `Shift+Return` / `B` / `E` / `Shift+E` | kitty / ghostty / browser / Emacs / files |
| `Shift` + `H L` or left/right | snap, second press restores |
| `Shift+K`, `Shift+J` | maximize, minimize |
| `F`, `M`, `D` | fullscreen, maximize, show desktop |
| `Q`, `Ctrl+Q`, `Alt+Tab` | close, close, switch windows |
| `1`-`4`, `Shift+1`-`4` | go to desktop / send window there |
| `Shift+T`, `Alt+T` | next theme, light/dark toggle |
| `Esc` | lock (also `Ctrl`+`Alt`+`L`) |
| `Print` or `Shift+S`, `Ctrl+Print`, `Shift+Print` | screenshot region / screen / annotate |

If a session misbehaves, switch to a TTY (Ctrl+Alt+F3) and run `sudo nixos-rebuild switch --rollback`.
