#!/bin/sh
set -eu
src=$(cd "$(dirname "$0")" && pwd)
dst="$HOME/.emacs.d"
mkdir -p "$dst"
for f in init.el early-init.el bootstrap.el packages.txt lisp org snippets dashboard quotes.txt snoopy.png; do
  if [ -e "$dst/$f" ] && [ ! -L "$dst/$f" ]; then
    echo "$dst/$f exists, move it away first" >&2
    exit 1
  fi
  ln -sfn "$src/$f" "$dst/$f"
done
echo "Linked into $dst. The first start installs the packages."
