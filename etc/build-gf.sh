#!/bin/bash
# !!! has to be run from this directory !!!
cd ../../libpvn/src
gmake COMPILER=gcc COMPILER_SUFFIX=$1 NDEBUG=3 SAFE=SV2,NRM OPENMP=0 GMP=$HOME/gnu/lib MPFR=$HOME/gnu/lib clean
gmake COMPILER=gcc COMPILER_SUFFIX=$1 NDEBUG=3 SAFE=SV2,NRM OPENMP=0 GMP=$HOME/gnu/lib MPFR=$HOME/gnu/lib -j
cd ../../cgic
gmake -f Makefile.pvn clean all
cd ../AccJac/src
gmake CGIC=../../cgic clean all
cd ../etc
