#!/usr/bin/env bash
set -euo pipefail

archive=$(realpath "${1:?usage: android-freetype.sh source-archive output-directory}")
out=$(realpath -m "${2:?missing output directory}")
echo "637f620577752d96b8254d7c8ec514a25f066140e600a9d1ce0dadef21220b30  $archive" | sha256sum -c -
ndk="${ANDROID_NDK_ROOT:-${ANDROID_HOME:?}/ndk/27.3.13750724}"
mkdir -p "$out"
work=$(mktemp -d "$out/freetype.XXXXXXXX")
trap 'rm -rf "$work"' EXIT

tar -xf "$archive" -C "$work" --strip-components=1
"$ndk/ndk-build" -C "$work/Android" -j"${JOBS:-4}" \
  'APP_ABI=armeabi-v7a arm64-v8a' APP_PLATFORM=android-24
for abi in arm64-v8a armeabi-v7a; do
  install -D "$work/Android/libs/$abi/libfreetype.so" "$out/$abi/libfreetype.so"
done
