#!/bin/bash
# Copyright 2026 Valerio Messina
# harb.sh v2026/12/27 script to build a single PRG file with xharbour
# this script is part of xharbour
# xharbour is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License ver 2
# 
# Syntax: $ harb.sh <source[.PRG]>

ver="2026/12/27"
HBver=1.3.2
echo "harb.sh v$ver build a single PRG file with xharbour v$HBver"

srcArg="$1"
if (test "$srcArg" = "") then
   echo ERROR: harb.sh need a PRG file name
   echo "Syntax: $ harb.sh <source[.PRG]>"
   echo "Syntax: $ harb.sh -h   # show env vars, quit"
   exit
fi

ext=`echo "$srcArg" | awk -F. '{print $NF}'`
if (test "$ext" = "PRG" || test "$ext" = "prg") then # has .PRG
   radix=`echo "$srcArg" | sed 's/.PRG$//' | sed 's/.prg$//'` # without PRG
   src="$srcArg"
else # miss .PRG
   radix="$srcArg"
   ext="PRG"
   if (! test -f $radix.$ext) then { ext="prg" ; } fi
   src=$radix.$ext
fi
#echo src:$src
#echo rad:$radix
#echo ext:$ext
SRC=$radix.c
OBJ=$radix.o
BIN=$radix
BINdyn=$BIN.dyn
BINstat=$BIN.stat
BINfull=$BIN.full

# needed HB specific variables
if (test "$HB_INSTALL_PREFIX" = "") then
   export HB_INSTALL_PREFIX="/opt/xharbour-${HBver}"
   export HB_INSTALL_PREFIX=""   # set the install path to your
fi
export HB_BIN_INSTALL=$HB_INSTALL_PREFIX/usr/bin
export HB_INC_INSTALL=$HB_INSTALL_PREFIX/usr/include/xharbour
export HB_LIB_INSTALL=$HB_INSTALL_PREFIX/usr/lib/xharbour
if (! test -d "$HB_LIB_INSTALL" && test -d "$HB_INSTALL_PREFIX/usr/lib64/xharbour") then # installed by buildxbuilder.sh
   export HB_LIB_INSTALL=$HB_INSTALL_PREFIX/usr/lib64/xharbour
fi
export PATH="$PATH:$HB_BIN_INSTALL"   # needed by hbmake
export LD_LIBRARY_PATH="$LD_LIBRARY_PATH:$HB_LIB_INSTALL"   # needed by hbmake

echo export HB_INSTALL_PREFIX="$HB_INSTALL_PREFIX"
echo export HB_BIN_INSTALL="$HB_BIN_INSTALL"
echo export HB_INC_INSTALL="$HB_INC_INSTALL"
echo export HB_LIB_INSTALL="$HB_LIB_INSTALL"
#echo export PATH="$PATH"
#echo export LD_LIBRARY_PATH="$LD_LIBRARY_PATH"
if (test "$srcArg" = "-h") then
   exit
fi

# other HB specific variables
export HB_COMPILER=gcc
export HB_ARCHITECTURE=linux
export HB_GT_LIB=gtcrs
export HB_MT=MT
export HB_LEX="SIMPLEX"
export HB_MULTI_GT=yes
export C_USR="-DHB_FM_STATISTICS_OFF -O3"

# Start building
echo "Using xharbour v${HBver}, building '$src'"
echo "$HB_BIN_INSTALL/harbour $src -I$HB_INC_INSTALL -a -es2 -gc0 -n -q -w3"
$HB_BIN_INSTALL/harbour $src -I$HB_INC_INSTALL -a -es2 -gc0 -n -q -w3 # generate C file only, with global variables when needed
ret=$? ; if (test "$ret" != 0) then { echo "ERROR: quit" ; exit ; } fi

echo "Generated '$SRC', Compiling ..."
echo "gcc -Wall -O3 -c $SRC -fPIC -I$HB_INC_INSTALL -o $OBJ"
gcc -Wall -O3 -c $SRC -fPIC -I$HB_INC_INSTALL -o $OBJ # Compile only
ret=$? ; if (test "$ret" != 0) then { echo "ERROR: quit" ; exit ; } fi

echo "Generated '$OBJ', Dynamic Linking ..."
echo "gcc $OBJ -L$HB_LIB_INSTALL -lxharbour -o $BINdyn"
gcc $OBJ -L$HB_LIB_INSTALL -lxharbour -o $BINdyn # generate a dynamic binary, depend on libxharbour.so
ret=$? ; if (test "$ret" != 0) then { echo "ERROR: quit" ; exit ; } fi
echo "Generated '$BINdyn' Dynamic binary"
echo "Strip '$BINdyn'"
strip $BINdyn

echo "Generated '$OBJ', Static Linking ..."
gcc $OBJ $HB_LIB_INSTALL/libxharbour.a -lm -lgpm -o $BINstat # generate a dynamic binary statically linked to libxharbour.a
ret=$? ; if (test "$ret" != 0) then { echo "ERROR: quit" ; exit ; } fi
echo "Generated '$BINstat' Static binary"
echo "Strip '$BINstat'"
strip $BINstat

echo "Generated '$OBJ', FullStatic Linking ..."
echo "gcc $OBJ -L$HB_LIB_INSTALL -lxharbour -lm -lgpm -static -o $BINfull"
gcc $OBJ -L$HB_LIB_INSTALL -lxharbour -lm -lgpm -static -o $BINfull # generate a static binary
ret=$? ; if (test "$ret" != 0) then { echo "ERROR: quit" ; exit ; } fi
echo "Generated '$BINfull' FullStatic binary"
echo "Strip '$BINfull'"
strip $BINfull

ls -lF ${radix}.* | grep *$
