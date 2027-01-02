#!/usr/bin/env bash
# Invoked by install-wan-vulkan.sh under its installation lock.
# Build from immutable Git objects so the user's existing CLI and build stay untouched.
set -euo pipefail
umask 077
src=${1:?Missing sd.cpp source}
root=${2:?Missing installation directory}
revision=96eeca11791fd14f30ef355706e9f9221aa99b4d
[[ $(git -C "$src" rev-parse HEAD) == "$revision" ]] || exit 1
patch_file="$(dirname "$0")/pi-h3-dwd.patch"
digest=$(sha256sum "$patch_file")
name="${revision:0:7}-pih3-dwd-${digest:0:16}"
variant="$root/variants/$name"
link="$root/bin/sd-cli-pih3-dwd"
if [[ -e "$link" || -L "$link" ]]; then
  if [[ ! -L "$link" || $(readlink "$link") != ../variants/96eeca1-pih3-dwd-*/sd-cli ]]; then
    echo "Refusing to replace a user-managed $link" >&2
    exit 1
  fi
fi
if [[ ! -x "$variant/sd-cli" ]]; then
  for tool in patch tar; do command -v "$tool" >/dev/null || exit 1; done
  mkdir -p "$root/variants"
  work=$(mktemp -d "$root/variants/.build-pih3-XXXXXXXX")
  trap 'rm -rf -- "$work"' EXIT
  git -C "$src" archive "$revision" | tar -x -C "$work"
  for module in ggml thirdparty/libwebm thirdparty/libwebp thirdparty/cutlass; do
    hash=$(git -C "$src" rev-parse "$revision:$module")
    if ! git -C "$src/$module" cat-file -e "$hash^{commit}" 2>/dev/null; then
      git -C "$src" submodule update --init --depth 1 -- "$module"
    fi
    mkdir -p "$work/$module"
    git -C "$src/$module" archive "$hash" | tar -x -C "$work/$module"
  done
  patch -s -d "$work" -p1 --fuzz=0 --batch < "$patch_file"
  cmake -S "$work" -B "$work/build" -DCMAKE_BUILD_TYPE=Release -DSD_VULKAN=ON -DSD_BUILD_EXAMPLES=ON
  cmake --build "$work/build" --target sd-cli --parallel "${JOBS:-4}"
  mkdir -p "$variant"
  install -m 700 "$work/build/bin/sd-cli" "$variant/sd-cli.new"
  mv -fT "$variant/sd-cli.new" "$variant/sd-cli"
fi
devices=$("$variant/sd-cli" --list-devices 2>&1)
grep -Eiq '^vulkan[0-9]+[[:space:]]' <<< "$devices"
catalog=$("$variant/sd-cli" -M dgl --list-builtins)
grep -Fq 'pi_h3::sample_dwd' <<< "$catalog" || {
  echo "Missing pi-H3 DWD audio/video support in $variant/sd-cli" >&2
  exit 1
}
ln -sfnT "../variants/$name/sd-cli" "$link"
