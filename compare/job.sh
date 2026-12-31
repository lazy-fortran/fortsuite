#!/bin/bash
#SBATCH --job-name=compare --cpus-per-task=24 --time=4:00:00 --output=job-%a.log
# job.sh: one part of the cases with all compilers, on a node of a cluster:
#   sbatch --array=0-39%8 job.sh       PARTS=40 parts, results in out/PART.tar.zst and tables/PART.txt
# In the same folder: compilers.sqfs (nix build), cases.sqfs with fortsuite, fortfront and ffc side by side (images.sh), cases.txt
set -eu
parts=${PARTS:-40} part=${SLURM_ARRAY_TASK_ID:-0} here=$PWD
place=$(mktemp -d "/tmp/compare-$part-XXXX")
trap 'rm -rf "$place"' EXIT
mkdir -p "$place/out" "$place/tmp" out tables
awk -v n="$parts" -v k="$part" 'NR % n == k' cases.txt > "$place/list"

inside() {
  singularity exec --containall --no-home --cleanenv --bind "$place:/work,$place/tmp:/tmp,cases.sqfs:/cases:image-src=/" \
    --env "TMPDIR=/tmp,LC_ALL=C,OMP_NUM_THREADS=4,FFC=/cases/ffc/bin" --pwd /cases/fortsuite compilers.sqfs env HOME=/tmp "$@"
}
inside bash -c 'xargs -P '"${SLURM_CPUS_PER_TASK:-24}"' -L 1 timeout 1500 build/fo/bin/compare ask /work/out < /work/list > /work/log 2>&1' || true
inside bash -c 'build/fo/bin/compare table /work/out < /work/list > /work/table'
tar c -C "$place/out" . | singularity exec "$here/compilers.sqfs" zstd -q -10 -T4 > "$here/out/$part.tar.zst"
grep -a . "$place/log" > "$here/out/$part.log" || true
mv "$place/table" "$here/tables/$part.txt"
echo "$(wc -l < "$here/tables/$part.txt") of $(wc -l < "$place/list") cases"
