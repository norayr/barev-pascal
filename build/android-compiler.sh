#!/usr/bin/env bash
set -euo pipefail

root=$(cd "$(dirname "$0")" && pwd)
input=$(realpath "${1:?usage: android-compiler.sh fpc-source-directory toolchain-directory}")
out=$(realpath -m "${2:?missing toolchain directory}")
mkdir -p "$out/bin"
work=$(mktemp -d "$out/fpc-source.XXXXXXXX")
trap 'rm -rf "$work"' EXIT

cp -r "$input"/* "$work/"
patch -d "$work" -p1 < "$root/fpc-android.patch"
for cpu in arm aarch64; do
  case "$cpu" in
    arm) prefix=arm-linux-gnueabi; opt='-Cg -CpARMV7A -CfVFPV3 -CaEABI' ;;
    aarch64) prefix=aarch64-linux-gnu; opt=-Cg ;;
  esac
  bindir=$(dirname "$(command -v "$prefix-as")")
  make -C "$work" -j"${JOBS:-2}" crossinstall OS_TARGET=android CPU_TARGET="$cpu" \
    INSTALL_PREFIX="$out" CROSSBINDIR="$bindir" BINUTILSPREFIX="$prefix-" \
    CROSSOPT="$opt" OPT=-O2
done
install -m 755 "$root/android-fpc" "$out/bin/fpc"
