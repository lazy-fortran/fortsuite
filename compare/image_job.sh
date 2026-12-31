#!/bin/bash
#SBATCH --job-name=image --cpus-per-task=16 --time=3:00:00 --output=image.log
# image_job.sh: compilers.sqfs with all compilers, built on a node of a cluster from flake.nix and with_nix.sh in the same folder
set -eu
place=${PLACE:-$(mktemp -d /tmp/image-XXXX)}          # a given folder on the node is used again
[ -n "${PLACE:-}" ] || trap 'chmod -R u+w "$place"; rm -rf "$place"' EXIT
mkdir -p "$place/flake"
cp flake.nix "$place/flake"
[ ! -f flake.lock ] || cp flake.lock "$place/flake"
bash with_nix.sh "$place" nix build --cores 16 --max-jobs 4 -L "path:$place/flake#${IMAGE:-default}" -o "$place/result"
bash with_nix.sh "$place" cp -L "$place/result" compilers.sqfs.new
chmod u+w compilers.sqfs.new
mv compilers.sqfs.new compilers.sqfs
ls -l compilers.sqfs
