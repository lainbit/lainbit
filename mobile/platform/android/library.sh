#!/bin/sh
set -eux

TARGET=x86_64-linux-android
GHC=/opt/ghc-android/bin/$TARGET-ghc
PKG=/opt/ghc-android/bin/$TARGET-ghc-pkg
OUT=/out
WORK=/work/app

cd /src/mobile/platform/android
cabal build lainbit-core lainbit-storage \
    --project-file=cabal.project \
    --with-compiler=$GHC --with-hc-pkg=$PKG \
    --builddir=$WORK/dist \
    --write-ghc-environment-files=always

ENV=$(ls -t .ghc.environment.* | head -1)
mkdir -p $WORK/objects $OUT
cd /src/mobile
$GHC -package-env /src/mobile/platform/android/$ENV \
    -package base -package bytestring -package containers -package text -package time -package transformers \
    -package lainbit-core -package lainbit-storage \
    -XGHC2021 -XDeriveAnyClass -XDerivingStrategies -XDuplicateRecordFields -XLambdaCase \
    -XNoFieldSelectors -XOverloadedRecordDot -XOverloadedStrings \
    -O1 -fPIC -shared -flink-rts -threaded \
    -isrc -odir $WORK/objects -hidir $WORK/objects -stubdir $WORK/stubs \
    src/Lainbit/Mobile/Android.hs \
    -L/rust -llainbit_glue -llog \
    -optl-Wl,-u,JNI_OnLoad \
    -optl-Wl,--no-undefined \
    -o $OUT/liblainbit.so

/ndk/toolchains/llvm/prebuilt/linux-x86_64/bin/llvm-strip --strip-unneeded $OUT/liblainbit.so
