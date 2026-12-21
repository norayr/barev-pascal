#!/usr/bin/env bash
set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
libs=$(realpath "${1:?usage: android-unsigned.sh native-library-directory [output] [apk|bundle]}")
format=${3:-apk}
case "$format" in
  apk|bundle) ;;
  *) echo 'usage: android-unsigned.sh native-library-directory [output] [apk|bundle]' >&2; exit 2 ;;
esac
if [[ $# -gt 3 ]]; then
  echo 'usage: android-unsigned.sh native-library-directory [output] [apk|bundle]' >&2
  exit 2
fi
if [[ $# -lt 2 ]]; then
  if [[ $format == bundle ]]; then
    output="$root/build/android/barev-unsigned.aab"
  else
    output="$root/build/android/barev-unsigned.apk"
  fi
else
  output=$(realpath -m "$2")
fi
engine="$root/third_party/castle-engine"
stage=$(mktemp -d "${TMPDIR:-/tmp}/barev-unsigned.XXXXXXXX")
trap 'rm -rf "$stage"' EXIT

export ANDROID_HOME=${ANDROID_HOME:-${ANDROID_SDK_ROOT:?}}
export CASTLE_ENGINE_PATH="$stage/engine"
export BAREV_FPC=$(command -v fpc)
export BAREV_LIBS=$libs
tool="$CASTLE_ENGINE_PATH/tools/build-tool"
services="$tool/data/android/services"

mkdir -p "$services" "$stage/project/app" "$stage/project/third_party" "$stage/bin"
cp -r "$engine"/{src,castle-fpc.cfg,castle-fpc-messages.cfg} "$CASTLE_ENGINE_PATH/"
cp -r "$engine/tools/common-code" "$CASTLE_ENGINE_PATH/tools/"
cp -r "$engine/tools/build-tool"/{code,embedded_images,embedded_templates,castle_engine.dpr,castle-engine_compile.sh} "$tool/"
cp -r "$engine/tools/build-tool/data"/{*.pas,standalone,default_launch_images} "$tool/data/"
cp -r "$engine/tools/build-tool/data/android"/{integrated,library_template_integrated.lpr} "$tool/data/android/"
cp -r "$engine/tools/build-tool/data/android/services/keyboard" "$services/"
mkdir -p "$services/freetype/app/src/main"
cp -r "$engine/tools/build-tool/data/android/services/freetype/app/src/main/java" \
  "$services/freetype/app/src/main/"
cp -r "$root/app/android/barev_mobile" "$services/"
for abi in arm64-v8a armeabi-v7a; do
  for lib in barevssl barevdb freetype; do
    service=barev_mobile
    if [[ $lib == freetype ]]; then service=freetype; fi
    install -D "$libs/$abi/lib$lib.so" "$services/$service/app/src/main/jniLibs/$abi/lib$lib.so"
  done
done

cat >"$stage/bin/fpc" <<'EOF'
#!/usr/bin/env bash
for arg in "$@"; do
  case "$arg" in
    -Parm)     exec "$BAREV_FPC" "-Fl$BAREV_LIBS/armeabi-v7a" "$@" ;;
    -Paarch64) exec "$BAREV_FPC" "-Fl$BAREV_LIBS/arm64-v8a" "$@" ;;
  esac
done
exec "$BAREV_FPC" "$@"
EOF
chmod +x "$stage/bin/fpc"
export PATH="$stage/bin:$PATH"

# Generate the Gradle project without resolving signing credentials. Gradle
# assembles the unsigned release against only the staged native libraries.
sed -i -e '/^  CalculateSigningProperties(PackageMode);$/d' \
  -e 's/^  RunGradle(PackageMode);$/  Exit;/' "$tool/code/toolandroid.pas"
sed -i 's/^  Result := Manifest.Dependencies;$/  Result := Manifest.Dependencies - [depPng];/' \
  "$tool/code/toolproject.pas"
(cd "$CASTLE_ENGINE_PATH" && ./tools/build-tool/castle-engine_compile.sh)

cp "$root"/*.pas "$stage/project/"
cp -r "$root/app"/{*.dpr,*.lpr,*.pas,*.xml,data,icon.png} "$stage/project/app/"
cp -r "$root/third_party/zxing" "$stage/project/third_party/"
cd "$stage/project/app"
"$tool/castle-engine" package --target=android --mode=release --compiler-option=-dCASTLE_DISABLE_LIBPNG
cd castle-engine-output/android/project
# The Pascal build and staged libraries supply all native targets.
sed -i -e '/^        externalNativeBuild {/,/^        }/d' \
  -e '/^    externalNativeBuild {/,/^    }/d' app/build.gradle
gradle=${GRADLE:-gradle}
if [[ $format == bundle ]]; then
  "$gradle" :app:bundleRelease
  install -D app/build/outputs/bundle/release/app-release.aab "$output"
else
  "$gradle" :app:assembleRelease
  install -D app/build/outputs/apk/release/app-release-unsigned.apk "$output"
fi
