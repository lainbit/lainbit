#!/bin/sh
set -eu

ARCH=${1:-x86_64}
case $ARCH in
    x86_64) ABI=x86_64 PREFIX=/opt/ghc-android WORK=/work/app ;;
    aarch64) ABI=arm64-v8a PREFIX=/opt/ghc-android-aarch64 WORK=/work/app-aarch64 ;;
    *) echo "usage: $0 [x86_64|aarch64]" >&2 && exit 1 ;;
esac

HERE=$(cd "$(dirname "$0")" && pwd)
ROOT=$(cd "$HERE/../../.." && pwd)
NDK=${ANDROID_NDK_HOME:-$HOME/Android/Sdk/ndk/28.2.13676358}
LIBS=$HERE/app/src/main/jniLibs/$ABI

mkdir -p "$LIBS"
docker run --rm \
    -v "$ROOT":/src \
    -v "$NDK":/ndk:ro \
    -v "$LIBS":/out \
    -v lainbit-ghc-work:/work \
    -v lainbit-ghc-opt:/opt \
    -v lainbit-cabal:/root/.local/state/cabal \
    -v lainbit-cabal-config:/root/.cabal \
    -e ARCH="$ARCH" -e PREFIX="$PREFIX" -e WORK="$WORK" -e OWNER="$(id -u):$(id -g)" \
    haskell:9.10 sh /src/mobile/platform/android/library.sh
