#!/usr/bin/env bash
set -euo pipefail
archive=$(realpath "${1:?usage: android-sqlite.sh sqlite-src-3530400.zip output-directory}")
out=$(realpath -m "${2:?missing output directory}")
echo "d18fa15aec74d8c17e1463f861095adc01b5ad190256acb4f91d22f0368d232b  $archive" | sha256sum -c -
ndk="${ANDROID_NDK_ROOT:-${ANDROID_HOME:?}/ndk/27.3.13750724}"
export PATH="$ndk/toolchains/llvm/prebuilt/linux-x86_64/bin:$PATH"
mkdir -p "$out"
work=$(mktemp -d "$out/sqlite.XXXXXXXX")
trap 'rm -rf "$work"' EXIT
unzip -q "$archive" -d "$work"
cd "$work/sqlite-src-3530400"
./configure --disable-shared
make -j4 sqlite3.c
build() {
  mkdir -p "$out/$1"
  "$2" -O2 -shared -fPIC -DSQLITE_TEMP_STORE=3 -DSQLITE_OMIT_LOAD_EXTENSION \
    -Wl,-soname,libbarevdb.so -Wl,-z,max-page-size=16384 -Wl,--no-undefined \
    sqlite3.c -lm -o "$out/$1/libbarevdb.so"
  llvm-strip --strip-unneeded "$out/$1/libbarevdb.so"
}
build arm64-v8a aarch64-linux-android24-clang
build armeabi-v7a armv7a-linux-androideabi24-clang
