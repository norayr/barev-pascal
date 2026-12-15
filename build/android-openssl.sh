#!/usr/bin/env bash
set -euo pipefail

archive=$(realpath "${1:?usage: android-openssl.sh openssl-3.5.9.tar.gz output-directory}")
out=$(realpath -m "${2:?missing output directory}")
echo "603f5602e2eef00d77fbd429d34dcd5822bb301757a1bc9cdb24c670f1eb859a  $archive" | sha256sum -c -
export ANDROID_NDK_ROOT="${ANDROID_NDK_ROOT:-${ANDROID_HOME:?}/ndk/27.3.13750724}"
export PATH="$ANDROID_NDK_ROOT/toolchains/llvm/prebuilt/linux-x86_64/bin:$PATH"
mkdir -p "$out"
work=$(mktemp -d "$out/openssl.XXXXXXXX")
trap 'rm -rf "$work"' EXIT
tar -xf "$archive" -C "$work"

build() (
  local abi=$1 platform=$2 compiler=$3
  mkdir -p "$work/$abi" "$out/$abi"
  cd "$work/$abi"
  "$work/openssl-3.5.9/Configure" "$platform" -D__ANDROID_API__=24 -fPIC \
    no-shared no-module no-tests no-apps no-autoload-config no-legacy
  make -j"${JOBS:-4}" build_libs
  # A private SONAME keeps both libraries distinct from Android's system TLS.
  "$compiler" -shared -Wl,-soname,libbarevssl.so -Wl,-z,max-page-size=16384 \
    -Wl,-Bsymbolic -Wl,--no-undefined -Wl,--whole-archive libssl.a libcrypto.a \
    -Wl,--no-whole-archive -ldl -latomic -o "$out/$abi/libbarevssl.so"
  llvm-strip --strip-unneeded "$out/$abi/libbarevssl.so"
)

build arm64-v8a android-arm64 aarch64-linux-android24-clang
build armeabi-v7a android-arm armv7a-linux-androideabi24-clang
