#!/bin/sh
set -eux

TARGET=${ARCH:-x86_64}-linux-android
PREFIX=${PREFIX:-/opt/ghc-android}
GHC=$PREFIX/bin/$TARGET-ghc
PKG=$PREFIX/bin/$TARGET-ghc-pkg
OUT=/out
WORK=${WORK:-/work/app}

cd /src/mobile/platform/android
cabal build lainbit-core lainbit-storage \
    --project-file=cabal.project \
    --with-compiler=$GHC --with-hc-pkg=$PKG \
    --builddir=$WORK/dist \
    --write-ghc-environment-files=always

ENV=$(ls -t .ghc.environment.${ARCH:-x86_64}-* | head -1)
mkdir -p $WORK/objects $OUT
cd /src/mobile
$GHC -package-env /src/mobile/platform/android/$ENV \
    -XGHC2021 -XDeriveAnyClass -XDerivingStrategies -XDuplicateRecordFields -XLambdaCase \
    -XNoFieldSelectors -XOverloadedRecordDot -XOverloadedStrings \
    -O1 -fPIC -shared -flink-rts -threaded \
    -isrc -odir $WORK/objects -hidir $WORK/objects -stubdir $WORK/stubs \
    src/Lainbit/Mobile/Android.hs \
    cbits/load.c -optc-Wall \
    -llog \
    -optl-Wl,--no-undefined \
    -o $OUT/liblainbit.so

/ndk/toolchains/llvm/prebuilt/linux-x86_64/bin/llvm-strip --strip-unneeded $OUT/liblainbit.so
rm -f /src/mobile/platform/android/$ENV
[ -z "${OWNER:-}" ] || chown -R "$OWNER" $OUT
