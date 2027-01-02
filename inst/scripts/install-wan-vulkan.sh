#!/usr/bin/env bash
# User-local Linux setup. No inference, provider credentials or root access.
set -euo pipefail
umask 077

root="${XDG_DATA_HOME:-$HOME/.local/share}/genflow/stable-diffusion.cpp"
tag=master-1282-96eeca1
revision=96eeca11791fd14f30ef355706e9f9221aa99b4d
src="$root/stable-diffusion.cpp-$tag"
cli="$root/bin/sd-cli"
fail() { printf '%s\n' "$*" >&2; exit 1; }
# No arguments preserves the original Wan-only installation.
if (( $# == 0 )); then set -- wan; fi
for profile in "$@"; do
  case "$profile" in
    wan|fastwan|hunyuan|h3|pika|hyperflow|pih3|pih3-dwd) ;;
    *) fail "Expected one or more of wan, fastwan, hunyuan, h3, pika, hyperflow, pih3, pih3-dwd." ;;
  esac
done
selected() { [[ " $profiles " == *" $1 "* ]]; }
profiles="$*"
for tool in git cmake g++ glslc curl sha256sum ffmpeg ffprobe flock; do
  command -v "$tool" >/dev/null || fail "Missing program: $tool"
done
mkdir -p "$root/bin" "$root/models"
exec 9>"$root/install.lock"
flock -n 9 || fail "Another video installation is running."
if [[ ! -d "$src/.git" ]]; then
  git clone --branch "$tag" --depth 1 https://github.com/leejet/stable-diffusion.cpp.git "$src"
fi
[[ $(git -C "$src" rev-parse HEAD) == "$revision" ]] || fail "Unexpected stable-diffusion.cpp revision."
if [[ ! -x "$src/build/bin/sd-cli" ]]; then
  git -C "$src" submodule update --init --recursive --depth 1 ||
    git -C "$src" submodule update --init --recursive
  cmake -S "$src" -B "$src/build" -DCMAKE_BUILD_TYPE=Release -DSD_VULKAN=ON -DSD_BUILD_EXAMPLES=ON
  cmake --build "$src/build" --target sd-cli --parallel "${JOBS:-4}"
fi
if [[ ! -e "$cli" && ! -L "$cli" ]]; then
  ln -s "../stable-diffusion.cpp-$tag/build/bin/sd-cli" "$cli"
fi
# A local Hunyuan launcher may delegate to the pinned cli. Check the original
# executable directly and leave the user-installed wrapper intact.
variant="$root/variants/${revision:0:7}-siglip-v1"
if [[ "$cli" -ef "$variant/sd-genflow" && "$variant/original" -ef "$src/build/bin/sd-cli" ]]; then
  cli="$src/build/bin/sd-cli"
fi
[[ "$cli" -ef "$src/build/bin/sd-cli" ]] || fail "Existing $cli points to another build."
devices=$("$cli" --list-devices 2>&1)
printf '%s\n' "$devices"
grep -Eiq '^vulkan[0-9]+[[:space:]]' <<< "$devices" || fail "No Vulkan device reported by sd-cli."

fetch_weight() {
  local url="https://huggingface.co/$1" hash="$2" file="$root/models/${3:-${1##*/}}"
  [[ ! -L "$file" && ! -L "$file.part" ]] || fail "Refusing to write through a symlink."
  if [[ -f "$file" ]]; then
    printf '%s  %s\n' "$hash" "$file" | sha256sum -c -
    return
  fi
  if [[ ! -f "$file.part" ]] || ! printf '%s  %s\n' "$hash" "$file.part" | sha256sum -c --status; then
    curl -q -fL --proto '=https' --proto-redir '=https' --retry 4 --connect-timeout 25 \
      -C - -o "$file.part" "$url"
  fi
  printf '%s  %s\n' "$hash" "$file.part" | sha256sum -c -
  mv -n -- "$file.part" "$file"
}

if selected wan || selected fastwan; then
  fetch_weight city96/umt5-xxl-encoder-gguf/resolve/main/umt5-xxl-encoder-Q8_0.gguf \
    2521d4de0bf9e1cc6549866463ceae85e4ec3239bc6063f7488810be39033bbc
  fetch_weight Comfy-Org/Wan-2.2/resolve/main/split_files/vae/wan2.2_vae.safetensors \
    e40321bd36b9709991dae2530eb4ac303dd168276980d3e9bc4b6e2b75fed156
fi
if selected wan; then
  fetch_weight QuantStack/Wan2.2-TI2V-5B-GGUF/resolve/main/Wan2.2-TI2V-5B-Q8_0.gguf \
    57bece983817ab2f957546683bb670f13be7d99022d45674840cd999a050ea8f
fi
if selected fastwan; then
  fetch_weight PatiPix/FastWan2.2-TI2V-5B-GGUF/resolve/8dd948e84ba5342cf3bf1cc0fcb3ce654100a611/FastWan2.2-TI2V-5B-Q6_K.gguf \
    219b7707993aab360e4b187e2a652a67831bab396f4c6e053a0dfaf40cce172f
fi
if selected hunyuan; then
  fetch_weight mradermacher/Qwen2.5-VL-7B-Instruct-GGUF/resolve/cfa2baa09946b211c107e6e104948987a64dd2c1/Qwen2.5-VL-7B-Instruct.Q4_K_M.gguf \
    0f00a930ba3108b6861ddadf74d8ebbd82e257c63eba728e62c3e8970f5eed94
  fetch_weight Comfy-Org/Hunyuan-Video-1.5/resolve/1405a2b738c29b890cf6d03fc038d8d3e92eeed7/split_files/vae/hunyuanvideo15_vae_fp16.safetensors \
    e7c3091949c27e2d55ae6d5df917b99dadfebbf308e5a50d0ade0d16c90297ae
  fetch_weight Comfy-Org/Hunyuan-Video-1.5/resolve/1405a2b738c29b890cf6d03fc038d8d3e92eeed7/split_files/text_encoders/byt5_small_glyphxl_fp16.safetensors \
    516910bb4c9b225370290e40585d1b0e6c8cd3583690f7eec2f7fb593990fb48
  fetch_weight jayn7/HunyuanVideo-1.5_I2V_480p-GGUF/resolve/f7b0990f99550d3bb65dc7285dd7a39436ae5362/480p_distilled/hunyuanvideo1.5_480p_i2v_cfg_distilled-Q4_K_M.gguf \
    1359573c2f612b9612bda85c73dde783838a19dca5839a28f67746fd8f1939f4
fi
if selected h3 || selected pika; then
  fetch_weight leejet/MiniMax-H3-GGUF/resolve/eee1dd2f05b755b28bd1b785925cbfeebfcba9d9/minimax_h3_ref2va_pruned-Q4_K_M.gguf \
    9ca1aef9f4609a56c2c751484013e1b20fe352f892122e5ab0a428fb95a7956e
fi
if selected pika; then
  fetch_weight Comfy-Org/MiniMax-H3/resolve/7361244d1a5a44bb6d1b3e72b9b2fe3d7bba968e/loras/pika_h3_flex_ref2va_v1_bf16.safetensors \
    de3745ceb7d8d5c20898dd8fa3a05f1c0b00089ccd55297b2a8bab95c766b0e0
fi
if selected hyperflow; then
  fetch_weight VideoRebirthAI/hyperflow-h3-flash/resolve/6834923e1a9ca4d15a2349a622b6677bea1404cb/ref2va_gguf/minimax_h3_ref2va_hyperflow_flash_14b-Q4_K_M.gguf \
    a6b3018230cfcc35c552d7c2b2c5533fe37067f03f413ce7f9ddf7fcdea6ec2d
fi
if selected pih3 || selected pih3-dwd; then
  fetch_weight leejet/MiniMax-H3-GGUF/resolve/eee1dd2f05b755b28bd1b785925cbfeebfcba9d9/minimax_h3_fl2va_pruned-Q4_K_M.gguf \
    dd948e08ad0ba3c71bd42f368e283dd82e790f5122a63b276e22a3e0283d0c10
  pi_repo=Lakonik/pi-H3/resolve/dc5e89e06d898f014f705e6b1108fa5b25f3b396
  if selected pih3; then
    fetch_weight "$pi_repo/pi_h3_1_5_2step_adapter/diffusion_pytorch_model.safetensors" \
      03b9dafc491dbd64502dc958c3bda01c4dad87a6c3aa9504ee019d0695be2f9e pi_h3_1_5_2step_adapter.safetensors
    fetch_weight "$pi_repo/pi_h3_1_5_4step_adapter/diffusion_pytorch_model.safetensors" \
      5cef4a7638cca4d8f0d2c26cc33ae02c3180ff7645d30d4bbb80b077ec4e0e65 pi_h3_1_5_4step_adapter.safetensors
  fi
  if selected pih3-dwd; then
    fetch_weight "$pi_repo/pi_h3_1_5_2step_dwd_adapter/diffusion_pytorch_model.safetensors" \
      5c01ab04dd17721394bd621d6b73ba247e16760800bc7b50ec8f046af5d9d9ad pi_h3_1_5_2step_dwd_adapter.safetensors
    fetch_weight "$pi_repo/pi_h3_1_5_4step_dwd_adapter/diffusion_pytorch_model.safetensors" \
      92fcc236b3dbe780e698f250795a51f40bf63f00d954af089da1d20677822d6b pi_h3_1_5_4step_dwd_adapter.safetensors
  fi
fi
if selected h3 || selected pika || selected hyperflow || selected pih3 || selected pih3-dwd; then
  fetch_weight unsloth/Qwen3-VL-4B-Instruct-GGUF/resolve/00c00da0690c4b14b5539b02c4ea5d7c9102b35e/Qwen3-VL-4B-Instruct-Q4_K_M.gguf \
    d4dcd426bfba75752a312b266b80fec8136fbaca13c62d93b7ac41fa67f0492b
  fetch_weight unsloth/Qwen3-VL-4B-Instruct-GGUF/resolve/00c00da0690c4b14b5539b02c4ea5d7c9102b35e/mmproj-F16.gguf \
    1b9f4e92f0fbda14d7d7b58baed86039b8a980fe503d9d6a9393f25c0028f1fc
  fetch_weight NicoLab28/ClipProj-MiniMax-H3/resolve/2ebdbcdc27a29a9607efdb221a9afcb9a0cdd808/mmh3-4b-ClipProj-v3.1.safetensors \
    0184e5c8d666a131962506d21949c2d8a8c6f33445b7b5e347e9a7e0a5baa819
  fetch_weight Comfy-Org/MiniMax-H3/resolve/7361244d1a5a44bb6d1b3e72b9b2fe3d7bba968e/vae/minimax_h3_video_vae_fp16.safetensors \
    7c1f131492e7eddacaac9069a61b81bdd39de5cc96561e677c5eab1cdce5e522
  fetch_weight Comfy-Org/MiniMax-H3/resolve/7361244d1a5a44bb6d1b3e72b9b2fe3d7bba968e/vae/minimax_h3_audio_vae_fp32.safetensors \
    8e505d95dd1561d47abd43d4238fd40d9bb1ae9e147ed0a4cba778d76ae4db48
fi
if selected pih3-dwd; then
  bash "$(dirname "$0")/build-pih3-dwd.sh" "$src" "$root"
fi
printf 'Verified video profiles (%s) in %s\n' "$profiles" "$root"
