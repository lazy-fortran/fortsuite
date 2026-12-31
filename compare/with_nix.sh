#!/bin/bash
# with_nix.sh FOLDER COMMAND: runs a command with nix on a machine that has none. Its store is FOLDER/nix, seen as /nix
# Needs bwrap, wget and xz, and no rights of root
set -eu
folder=$1; shift
version=2.31.2
name=nix-$version-x86_64-linux
if [ ! -d "$folder/nix/store" ]; then
  mkdir -p "$folder/nix/var" "$folder/home"
  wget -q -O "$folder/$name.tar.xz" "https://releases.nixos.org/nix/nix-$version/$name.tar.xz"
  wget -q -O "$folder/sum" "https://releases.nixos.org/nix/nix-$version/$name.tar.xz.sha256"
  echo "$(cut -c1-64 "$folder/sum")  $folder/$name.tar.xz" | sha256sum -c --quiet
  tar xJf "$folder/$name.tar.xz" -C "$folder"
  mv "$folder/$name/store" "$folder/nix/store"
  chmod -R u+w "$folder/nix/store"
  cp "$folder/$name/.reginfo" "$folder/nix/reginfo"
fi
nix=$(ls -d "$folder"/nix/store/*-nix-"$version" | head -1); nix=${nix#"$folder"}
ca=$(ls "$folder"/nix/store/*-nss-cacert-*/etc/ssl/certs/ca-bundle.crt | head -1); ca=${ca#"$folder"}
binds=()                                             # the root folder has no /nix, so it is made of its parts
for part in /*; do
  if [ -L "$part" ]; then binds+=(--symlink "$(readlink "$part")" "$part"); else binds+=(--dev-bind "$part" "$part"); fi
done
bwrap "${binds[@]}" --bind "$folder/nix" /nix --setenv PATH "$nix/bin:$PATH" --setenv HOME "$folder/home" \
  --setenv NIX_REMOTE local --setenv NIX_SSL_CERT_FILE "$ca" --setenv NIX_CONFIG "experimental-features = nix-command flakes
sandbox = false" -- bash -c 'nix-store --load-db < /nix/reginfo && exec "$@"' bash "$@"
