#!/usr/bin/env bash
set -euo pipefail
umask 077

root=$(cd "$(dirname "$0")/.." && pwd)
libs=$(realpath "${1:?usage: android-play.sh native-library-directory [version] [version-code]}")
version=${2:-0.3}
code=${3:-3}
[[ $version =~ ^[0-9]+(\.[0-9]+)*$ ]] || exit 2
[[ $code =~ ^[1-9][0-9]*$ ]] || exit 2

manifest_version=$(sed -n 's/.*<version value="\([^"]*\)" code="\([0-9]*\)".*/\1/p' \
  "$root/app/CastleEngineManifest.xml")
manifest_code=$(sed -n 's/.*<version value="\([^"]*\)" code="\([0-9]*\)".*/\2/p' \
  "$root/app/CastleEngineManifest.xml")
[[ $manifest_version == "$version" && $manifest_code == "$code" ]] || {
  echo "Requested version $version ($code) does not match CastleEngineManifest.xml." >&2
  exit 2
}

keys=${BAREV_KEY_DIR:-"$HOME/.local/share/barev/play-upload"}
keys=$(realpath "$keys")
keystore=${BAREV_KEYSTORE:-"$keys/upload.p12"}
alias=${BAREV_KEY_ALIAS:-upload}
password=${BAREV_KEY_PASSWORD_FILE:-"$keys/upload.password"}
test -s "$keystore"
test -s "$password"

out="$root/build/android/barev-$version-$code.aab"
unsigned="$out.unsigned"
trap 'rm -f "$unsigned" "$out.signed"' EXIT
mkdir -p "$(dirname "$out")"

bash "$root/build/android-unsigned.sh" "$libs" "$unsigned" bundle
if unzip -Z1 "$unsigned" | grep -Eq '^META-INF/.*\.(SF|RSA|DSA|EC)$'; then
  echo 'The unsigned bundle unexpectedly contains a JAR signature.' >&2
  exit 1
fi
jarsigner -keystore "$keystore" -storetype PKCS12 \
  -storepass:file "$password" -signedjar "$out.signed" \
  -sigalg SHA256withRSA -digestalg SHA-256 "$unsigned" "$alias"
jarsigner -verify -keystore "$keystore" -storepass:file "$password" \
  -strict "$out.signed" "$alias"
mv "$out.signed" "$out"
echo "$out"
