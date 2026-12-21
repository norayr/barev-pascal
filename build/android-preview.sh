#!/usr/bin/env bash
set -euo pipefail
libs=$(realpath "${1:?usage: android-preview.sh native-library-directory [--migration]}")
migration=${2:-}
if [[ -n $migration && $migration != --migration ]] || [[ $# -gt 2 ]]; then
  echo 'usage: android-preview.sh native-library-directory [--migration]' >&2
  exit 2
fi
cd "$(dirname "$0")/../app"
app=$PWD
services="${CASTLE_ENGINE_PATH:?}/tools/build-tool/data/android/services"
stage=$(mktemp -d "${TMPDIR:-/tmp}/barev-preview.XXXXXXXX")
cleanup() {
  if [[ $(readlink "$services/barev_mobile" || true) == "$stage/barev_mobile" ]]; then
    unlink "$services/barev_mobile"
  fi
  rm -rf "$stage"
}
trap cleanup EXIT
cp -r android/barev_mobile "$stage/"
for abi in arm64-v8a armeabi-v7a; do
  dest="$stage/barev_mobile/app/src/main/jniLibs/$abi"
  mkdir -p "$dest"
  cp "$libs/$abi"/libbarev{ssl,db}.so "$dest/"
done
ln -sT "$stage/barev_mobile" "$services/barev_mobile"
export BAREV_FPC=$(command -v fpc)
export BAREV_LIBS=$libs
cat >"$stage/fpc" <<'EOF'
#!/usr/bin/env bash
for arg in "$@"; do
  case "$arg" in
    -Parm)     exec "$BAREV_FPC" "-Fl$BAREV_LIBS/armeabi-v7a" "$@" ;;
    -Paarch64) exec "$BAREV_FPC" "-Fl$BAREV_LIBS/arm64-v8a" "$@" ;;
  esac
done
exec "$BAREV_FPC" "$@"
EOF
chmod +x "$stage/fpc"
export PATH="$stage:$PATH"
test ! -e AndroidSigningProperties.txt
if [[ $migration == --migration ]]; then
  # Keep the original application ID and a higher version code so the
  # migration package can upgrade the old preview without clearing its data.
  variant="$stage/migration/app"
  mkdir -p "$variant/castle-engine-output/android"
  cp -r ./{*.dpr,*.lpr,*.pas,CastleEngineManifest.xml,data,icon.png} "$variant/"
  cp "$app"/castle-engine-output/android/libbarev_chat_android_{arm,aarch64}.so \
    "$variant/castle-engine-output/android/"
  sed -i -e 's/caption="Barev"/caption="Barev migration"/' \
    -e 's/qualified_name="am[.]norayr[.]barev"/qualified_name="am.norayr.barev.preview"/' \
    -e 's/<version value="0[.]1" code="1"/<version value="0.1" code="2"/' \
    "$variant/CastleEngineManifest.xml"
  (
    cd "$variant"
    castle-engine package --assume-compiled --target=android --mode=release \
      --compiler-option=-dCASTLE_DISABLE_LIBPNG
  )
  install "$variant/barev_chat-0.1-android-debug.apk" \
    "$app/am.norayr.barev.preview-0.1-migration.apk"
else
  castle-engine package --target=android --mode=release --compiler-option=-dCASTLE_DISABLE_LIBPNG
fi
