#!/bin/sh
# fetch.sh [NAME ...]: the sources of sources.txt, at their commit, into build/sources
set -eu
cd "$(dirname "$0")"
mkdir -p build/sources
grep -v '^#' sources.txt | while read -r name url commit licence licence_file folders; do
  if [ $# -gt 0 ]; then case " $* " in *" $name "*) ;; *) continue ;; esac; fi
  folder=build/sources/$name
  [ "$(git -C "$folder" rev-parse --verify -q HEAD 2>/dev/null)" = "$commit" ] && [ "$(cat "$folder/.git/complete" 2>/dev/null)" = "$folders" ] && continue
  echo "$name $commit ($licence)"
  rm -rf "$folder"
  git init -q "$folder"
  git -C "$folder" remote add origin "$url"
  filter=
  if [ -n "$folders" ]; then
    filter=--filter=blob:none
    # shellcheck disable=SC2086
    git -C "$folder" sparse-checkout set --no-cone $folders
  fi
  # shellcheck disable=SC2086
  git -C "$folder" fetch -q --depth 1 $filter origin "$commit"
  git -C "$folder" -c advice.detachedHead=false checkout -q FETCH_HEAD
  [ -f "$folder/$licence_file" ] || { echo "$name: the licence file $licence_file is missing" >&2; exit 1; }
  echo "$folders" > "$folder/.git/complete"
done
