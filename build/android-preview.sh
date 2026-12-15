#!/usr/bin/env bash
set -euo pipefail
libs=$(realpath "${1:?usage: android-preview.sh native-library-directory}")
cd "$(dirname "$0")/../app"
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
castle-engine package --target=android --mode=release --compiler-option=-dCASTLE_DISABLE_LIBPNG
