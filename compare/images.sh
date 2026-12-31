#!/bin/sh
# images.sh FOLDER FFC FORTFRONT: what job.sh needs: the cases with ffc, and on a machine with nix also the compilers.
# IMAGE=free: without NVIDIA, IMAGE=none: only the cases (image_job.sh builds the compilers on the cluster)
set -eu
folder=$1 ffc=$2 fortfront=$3
suite=$(cd "$(dirname "$0")/.." && pwd)
mkdir -p "$folder"
if [ "${IMAGE:-default}" != none ]; then
  nix build --cores 12 -L "path:$suite/compare#${IMAGE:-default}" -o "$folder/compilers.link"
  cp -L --no-preserve=mode "$folder/compilers.link" "$folder/compilers.sqfs"
fi
cp "$suite/compare/job.sh" "$folder"
"$suite/build/fo/bin/compare" list gcc libgomp lfortran fortfront fujitsu > "$folder/cases.txt"
rm -rf "$folder/cases"
mkdir -p "$folder/cases/fortfront/test"
cp -r "$fortfront/test/programs" "$folder/cases/fortfront/test"
cp -r "$ffc" "$folder/cases/ffc"
mkdir -p "$folder/cases/fortsuite/build/fo/bin" "$folder/cases/fortsuite/build/sources"
cp -r "$suite/compare" "$suite/limited.sh" "$suite/exceptions.txt" "$folder/cases/fortsuite"
cp "$suite/build/fo/bin/compare" "$folder/cases/fortsuite/build/fo/bin"
for name in gcc lfortran fujitsu; do cp -r "$suite/build/sources/$name" "$folder/cases/fortsuite/build/sources"; done
rm -rf "$folder"/cases/fortsuite/build/sources/*/.git
# the programs that gfortran built find its libraries in the image
find "$folder/cases/ffc" "$folder/cases/fortsuite/build/fo/bin" -type f -perm -u+x | while read -r file; do
  chmod u+w "$file"
  if patchelf --print-needed "$file" 2> /dev/null | grep -q libgfortran; then
    patchelf --force-rpath --set-rpath /lib64 --set-interpreter /lib64/ld-linux-x86-64.so.2 "$file"
  fi
done
mksquashfs "$folder/cases" "$folder/cases.sqfs" -noappend -comp gzip -all-root -no-progress -quiet
