#!/bin/bash
# !!! has to be run from this directory !!!
cd ../../libpvn/src
make COMPILER=clang COMPILER_PREFIX=$1 NDEBUG=3 SAFE=SV2,NRM OPENMP=0 GMP=$HOME/gnu/lib MPFR=$HOME/gnu/lib clean
make COMPILER=clang COMPILER_PREFIX=$1 NDEBUG=3 SAFE=SV2,NRM OPENMP=0 GMP=$HOME/gnu/lib MPFR=$HOME/gnu/lib -j
cd ../../cgic
make -f Makefile.pvn clean all
cd ../AccJac/src
make CGIC=../../cgic LAPACK=../../lapack clean all
cd ../etc
