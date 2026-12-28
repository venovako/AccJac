#!/bin/bash
# !!! has to be run from this directory (do NOT use as-is) !!!
cd ../../libpvn/src
make COMPILER=gcc COMPILER_SUFFIX=$1 NDEBUG=3 SAFE=SV2,NRM GMP=$HOME/gnu/lib MPFR=$HOME/gnu/lib STATIC="-s -z undefs" clean
make COMPILER=gcc COMPILER_SUFFIX=$1 NDEBUG=3 SAFE=SV2,NRM GMP=$HOME/gnu/lib MPFR=$HOME/gnu/lib STATIC="-s -z undefs" -j
cd ../../cgic
make -f Makefile.pvn clean all
cd ../AccJac/src
make CGIC=../../cgic clean all
cd ../etc
