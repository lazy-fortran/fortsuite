#!/bin/sh
# compile.sh COMPILER [OPTION ...] FILE ...: a compiler with the options of gfortran, and its errors as `FILE:LINE:1: Error: MESSAGE`.
# Status 77: it has no such option. The C files are translated by gcc with the ISO_Fortran_binding.h of the compiler.
set -u
name=$1; shift
case $name in
  gfortran*) exec "$name" "$@" ;;
  ffc) exec "$FFC/gfortran" "$@" ;;
  flang*) family=flang; basic="" ;;
  ifx) family=ifx; basic="-standard-semantics -nologo -diag-disable=10448" ;;
  nvfortran) family=nvfortran; basic="-Mbackslash" ;;       # otherwise \ begins an escape sequence
  lfortran*) family=lfortran; basic="--implicit-typing --implicit-interface --realloc-lhs-arrays --error-format=short --no-color" ;;
  *) echo "unknown compiler $name" >&2; exit 2 ;;
esac

lacks() { echo "has no option $1" >&2; exit 77; }
give() { options="$options $1"; [ "$1" != "-" ] || lacks "$option"; }
# choose FLANG IFX NVFORTRAN LFORTRAN: `-` if the compiler has no such option, `.` if it needs none
choose() {
  case $family in flang) word=$1 ;; ifx) word=$2 ;; nvfortran) word=$3 ;; lfortran) word=$4 ;; esac
  case $word in -) lacks "$option" ;; .) ;; *) options="$options $word" ;; esac
}

options=$basic files='' output='' is_linked=true openmp=''
while [ $# -gt 0 ]; do
  option=$1; shift
  case $option in
    -o) output=$1; shift ;;
    -c) is_linked=false ;;
    -w) choose -w -w -w --no-warnings ;;
    -cpp) choose -cpp -fpp -Mpreprocess --cpp ;;
    -fopenmp) openmp=-fopenmp; choose -fopenmp -qopenmp -mp=multicore --openmp ;;
    -fopenacc) choose -fopenacc - -acc=host - ;;
    -fopenmp-simd) choose -fopenmp-simd -qopenmp-simd . . ;;
    -ffixed-form) choose -ffixed-form -fixed -Mfixed --fixed-form ;;
    -ffree-form) choose -ffree-form -free -Mfree . ;;
    -ffixed-line-length-132|-ffixed-line-length=132) choose -ffixed-line-length=132 "-extend-source 132" -Mextend . ;;
    -ffixed-line-length-none|-ffixed-line-length-0) choose -ffixed-line-length=0 "-extend-source 132" -Mextend . ;;
    -ffixed-line-length*) choose "-ffixed-line-length=${option#-ffixed-line-length?}" . . . ;;
    -fdefault-integer-8) choose -fdefault-integer-8 -i8 -i8 --default-integer-kind=8 ;;
    -fdefault-real-8) choose -fdefault-real-8 -r8 -r8 --default-real-kind=8 ;;
    -fdefault-double-8) choose "-fdefault-real-8 -fdefault-double-8" . . . ;;
    -fbackslash) case $family in nvfortran) options=${options#-Mbackslash} ;; *) choose -fbackslash "-assume bscc" . - ;; esac ;;
    -fno-automatic) choose -fno-automatic -save -Msave - ;;
    -frecursive) choose . -recursive -Mrecursive . ;;
    -fcheck=all) choose . "-check all" "-Mbounds -Mchkptr" . ;;
    -fcheck=bounds|-fbounds-check) choose . "-check bounds" -Mbounds . ;;
    -fcheck=pointer) choose . "-check pointers" -Mchkptr . ;;
    -fcoarray=single) choose . -coarray=single . . ;;
    -fno-realloc-lhs) choose -fno-realloc-lhs "-assume norealloc_lhs" -Mallocatable=95 . ;;
    -fconvert=big-endian) choose -fconvert=big-endian "-convert big_endian" -byteswapio - ;;
    -fconvert=*) choose "$option" - - - ;;
    -funsigned) choose -funsigned - - - ;;
    -fd-lines-as-comments) choose -fd-lines-as-comments -nod-lines -Mnodlines - ;;
    -finit-*|-freal-*|-finteger-*|-fdefault-*|-fno-sign*|-fsign*|-frecord-marker*|-ffpe*|-fmodule-private|-fd-lines*) lacks "$option" ;;
    -D*|-U*|-I*) give "$option" ;;
    -*) ;;                                           # standards, checks and extensions that the others always have or never have
    *.c) files="$files $option" ;;
    *) files="$files $option" ;;
  esac
done

case $family in
  flang) binding=$(dirname "$(readlink -f "$(command -v "$name")")")/../include/flang ;;
  *) binding=$(dirname "$(readlink -f "$(command -v "$name")")")/../include ;;
esac

messages=${TMPDIR:-/tmp}/messages.$$
trap 'rm -f "$messages"' EXIT

# Each compiler writes the place of an error in its own way
show_errors() {
  case $family in
    flang) sed -E 's/^([^ :]+):([0-9]+):([0-9]+): (error|Semantic error|Parse error):/\1:\2:\3: Error:/; s/not yet implemented/Sorry, &/
      s/^(LLVM ERROR|PLEASE submit a bug report|fatal internal error).*/internal compiler error: &/' ;;
    ifx) sed -E 's/^([^ (]+)\(([0-9]+)\): (catastrophic )?(error|severe)( #[0-9]+)?:/\1:\2:1: Error:/
      s/^.*(Compiler internal error|internal compiler error|Internal Compiler Error).*/internal compiler error: &/' ;;
    nvfortran) sed -E 's/^NVFORTRAN-[SF]-([0-9]+)-(.*) \(([^ :()]+): ([0-9]+)\)$/\3:\4:1: Error: \2/
      s/^.*(Internal compiler error|TERMINATED by signal).*/internal compiler error: &/' ;;
    lfortran) sed -E 's/^([^ :]+):([0-9]+)-[0-9]+:([0-9]+)-[0-9]+: [^:]*error:/\1:\2:\3: Error:/; s/^([^ :]+):([0-9]+):([0-9]+): [^:]*error:/\1:\2:\3: Error:/
      s/^.*(Internal Compiler Error|LCOMPILERS_ASSERT|Segfault|LLVM ERROR).*/internal compiler error: &/' ;;
  esac < "$messages" >&2
}

# shellcheck disable=SC2086
translate() {
  "$name" $options "$@" > "$messages" 2>&1
  status=$?
  show_errors
  [ $status -lt 128 ] || echo "internal compiler error: status $status" >&2
  [ $status -eq 0 ] || exit $status
}

objects='' number=0
for file in $files; do
  number=$((number + 1))
  case $file in
    *.c) gcc -w $openmp -I"$binding" -c "$file" -o c$number.o || exit 1
      objects="$objects c$number.o" ;;
    *.o|*.a) objects="$objects $file" ;;
    *) translate -c "$file" -o f$number.o
      objects="$objects f$number.o" ;;
  esac
done
$is_linked || exit 0
translate $objects -o "$output"
