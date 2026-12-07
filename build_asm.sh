#!/bin/sh
# SYBIL Fortran 0.5.1 — version accélérée par l'assembleur (Linux + Windows)
# Prérequis : gfortran, nasm, gcc ; pour Windows : mingw-w64 (gfortran, gcc).
# Processeur requis : BMI1/BMI2/AVX2 (Intel Haswell 2013+, AMD Zen 3 2020+).
set -e
cd "$(dirname "$0")"
SRC="src/sybil_types.f90 src/sybil_bitboards.F90 src/sybil_zobrist.f90 src/sybil_params.f90 src/sybil_evaltab.f90 \
src/sybil_board.f90 src/sybil_movegen.f90 src/sybil_kpk.f90 src/sybil_eval.F90 src/sybil_perft.f90 src/sybil_tt.f90 \
src/sybil_search.f90 src/sybil_datagen.f90 src/sybil_uci.f90 src/sybil_main.F90"
F="-DPEXT -DASMGEN -Isrc -ffree-line-length-none -O3 -fwrapv -flto -fopenmp -march=x86-64-v3"
mkdir -p build/lin build/win bin
nasm -f elf64 src/sybil_gen.asm -o build/lin/gen.o
gcc -c src/sybil_pext.S -o build/lin/pext.o
gfortran $F -Jbuild/lin $SRC build/lin/pext.o build/lin/gen.o -o bin/sybil-asm
nasm -f win64 -DWIN src/sybil_gen.asm -o build/win/gen.o
x86_64-w64-mingw32-gcc -c src/sybil_pext.S -o build/win/pext.o
x86_64-w64-mingw32-gfortran $F -static -Wl,--stack,16777216 -Jbuild/win $SRC build/win/pext.o build/win/gen.o -o bin/sybil-asm.exe
x86_64-w64-mingw32-strip bin/sybil-asm.exe
# banc d'essai du noyau : Fortran complet / Fortran lite / assembleur
nasm -f elf64 src/sybil_core.asm -o build/lin/core.o
gfortran -DPEXT -Isrc -ffree-line-length-none -O3 -fwrapv -flto -fopenmp -march=x86-64-v3 -Jbuild/lin \
  src/sybil_types.f90 src/sybil_bitboards.F90 src/sybil_zobrist.f90 src/sybil_params.f90 src/sybil_evaltab.f90 \
  src/sybil_board.f90 src/sybil_movegen.f90 src/sybil_kpk.f90 src/sybil_eval.F90 src/sybil_perft.f90 \
  src/sybil_lite.f90 src/perft_compare.f90 build/lin/pext.o build/lin/core.o build/lin/gen.o -o bin/perft_compare
echo "OK : bin/sybil-asm, bin/sybil-asm.exe, bin/perft_compare"
