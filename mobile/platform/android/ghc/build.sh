#!/bin/sh
set -eux

VERSION=9.10.3
API=28
TARGET=${ARCH:-x86_64}-linux-android
PREFIX=${PREFIX:-/opt/ghc-android}
TOOLS=/ndk/toolchains/llvm/prebuilt/linux-x86_64/bin

if ! command -v python3 >/dev/null; then
    sed -i '/security/d' /etc/apt/sources.list
    apt-get update -qq
    apt-get install -y -qq autoconf automake python3 xz-utils curl make patch >/dev/null
fi
if ! command -v happy >/dev/null; then
    cabal update -v0
    cabal install -v0 alex happy --installdir=/usr/local/bin --overwrite-policy=always
fi

cd /work
echo enable_exec_static_tramp=no >/work/config.site
export CONFIG_SITE=/work/config.site
if [ ! -d ghc-$VERSION ]; then
    curl -sSL https://downloads.haskell.org/ghc/$VERSION/ghc-$VERSION-src.tar.xz | tar xJ
fi
cd ghc-$VERSION

if ! grep -q "^python *= */" hadrian/cfg/system.config 2>/dev/null; then
    ./configure \
        --target=$TARGET \
        CC=$TOOLS/$TARGET$API-clang \
        CXX=$TOOLS/$TARGET$API-clang++ \
        LD=$TOOLS/ld.lld \
        AR=$TOOLS/llvm-ar \
        NM=$TOOLS/llvm-nm \
        RANLIB=$TOOLS/llvm-ranlib \
        OBJDUMP=$TOOLS/llvm-objdump \
        CC_STAGE0=gcc \
        LD_STAGE0=ld
fi

hadrian/build -j"${JOBS:-$(nproc)}" \
    --flavour=quick+native_bignum \
    --docs=none \
    "stage1.*.ghc.hs.opts += -fPIC" \
    "stage1.*.ghc.c.opts += -fPIC" \
    "stage1.rts.ghc.c.opts += -optc-DELF64_ST_VISIBILITY(o)=((o)&0x3)" \
    "stage1.*.cc.c.opts += -fPIC" \
    binary-dist-dir

rm -rf "$PREFIX"
cp -a _build/bindist/ghc-$VERSION-$TARGET "$PREFIX"
