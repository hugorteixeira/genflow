# Video generation

## Local video with Vulkan

The `local-native` service uses [stable-diffusion.cpp](https://github.com/leejet/stable-diffusion.cpp)
to generate MP4 video. All profiles take a movement prompt.
MiniMax, HyperFlow and Pika H3 Ref2VA and both π-H3 1.5 variants retain
generated audio as AAC. Describe sounds in the prompt. Wan, FastWan and
HunyuanVideo produce silent video. Check `video$has_audio` on
the returned result to determine whether the MP4 includes an audio stream.

| Model ID | Image input | Resolution | FPS | Steps | Installer argument |
| --- | --- | --- | --- | --- | --- |
| `wan2.2-ti2v-5b-q8_0` (default) | optional | 360p or 480p | 24 | 20 by default | `wan` |
| `fastwan2.2-ti2v-5b-q6_k` | optional | 360p or 480p | 16 | 3 fixed | `fastwan` |
| `hunyuanvideo1.5-i2v-480p-cfg-q4_k_m` | required | 480p | 24 | 50 by default | `hunyuan` |
| `minimax-h3-ref2va-pruned-q4_k_m` | 1–9 references | 768p | 24 | 20 by default | `h3` |
| `pika-h3-flex-ref2va-q4_k_m` | 1–9 references | 768p or 480p | 24 | 6 fixed | `pika` |
| `hyperflow-h3-flash-ref2va-q4_k_m` | 1–9 references | 768p | 24 | 3 (experimental), 4, 6 (default) or 8 | `hyperflow` |
| `pi-h3-1.5-fl2va-q4_k_m` | optional first and/or last frame | 480p or 768p | 24 | 2 (default) or 4 | `pih3` |
| `pi-h3-1.5-dwd-fl2va-q4_k_m` | optional first and/or last frame | 480p or 768p | 24 | 2 (default) or 4 | `pih3-dwd` |

Only Wan Q8_0 accepts a negative prompt. [FastWan](https://github.com/leejet/stable-diffusion.cpp/blob/master/docs/models/wan.md)
uses the three-step LCM schedule. First-frame conditioning for FastWan is
an extension in stable-diffusion.cpp. The [HunyuanVideo profile](https://github.com/Tencent-Hunyuan/HunyuanVideo-1.5/blob/main/ComfyUI/README.md)
uses the 480p CFG-distilled checkpoint with guidance 1 and flow shift 5.
Hunyuan decodes all frames together using spatial tiles. Extra SigLIP conditioning
requires a compatible local build and encoder, separate from the stock installer.
These profiles have separate weights and installation checks. Peak memory,
speed and output quality depend on the build, hardware and clip settings.

On Linux, install a working Vulkan driver for the GPU, a C++ toolchain,
Git, CMake, glslc, Vulkan and SPIR-V headers, the Vulkan loader, curl,
flock, sha256sum and FFmpeg with libx264 and ffprobe. On Arch with AMD,
the relevant packages include `base-devel git cmake shaderc spirv-headers
vulkan-headers vulkan-icd-loader vulkan-radeon curl ffmpeg`.
Allow 20 GB for the default Wan installation including the build. The installer
accepts one or more profile names. FastWan adds 4.14 GB to Wan by sharing
its UMT5 and VAE (11.59 GB of weights on its own). HunyuanVideo needs
12.73 GB including Qwen2.5-VL, ByT5 and its VAE. Allow 20.6 GB for H3,
including Qwen3-VL 4B, both visual projections and the video and audio VAEs.
Pika adds a 1.96 GB adapter to H3. HyperFlow uses its own 9.22 GB transformer
and shares the encoders and VAEs with H3. Either profile installs its own
dependencies and reuses already verified files.
Both [π-H3 1.5](https://huggingface.co/Lakonik/pi-H3) profiles share a separate
FL2VA Q4_K_M base (about 11.4 GB) and reuse the H3 encoders and VAEs.
The two conventional adapters add about 1 GB together. The DWD pair adds
about 7.6 GB. DWD builds a private variant of the pinned engine using
`git archive` and `patch`. Allow extra space for compilation.
Run as your user.

```r
setup <- system.file("scripts", "install-wan-vulkan.sh", package = "genflow", mustWork = TRUE)
# Without arguments the installer selects only Wan.
stopifnot(system2("bash", shQuote(setup)) == 0L)
# Optional additional downloads
# stopifnot(system2("bash", c(shQuote(setup), "fastwan", "hunyuan")) == 0L)
# stopifnot(system2("bash", c(shQuote(setup), "h3")) == 0L)
# stopifnot(system2("bash", c(shQuote(setup), "pika", "hyperflow")) == 0L)
# stopifnot(system2("bash", c(shQuote(setup), "pih3", "pih3-dwd")) == 0L)
genflow::gen_local_diagnostics(adapters = "local-native", check_endpoints = FALSE)
genflow::gen_update_models(provider = "local-native")
```

The installer checks the Git revision and each selected file’s SHA-256 hash. It can
resume a partial download. Inference runs offline in a private working directory.
Existing installations can use these settings instead of running the installer.
Paths below are relative to `$XDG_DATA_HOME/genflow/stable-diffusion.cpp`
(`~/.local/share/genflow/stable-diffusion.cpp` by default).

| Environment variable | Default |
| --- | --- |
| `GENFLOW_SDCPP_DWD_BIN` | `bin/sd-cli-pih3-dwd` (DWD only) |
| `GENFLOW_SDCPP_BIN` | `bin/sd-cli` or `sd-cli` on PATH |
| `GENFLOW_SDCPP_MODELS_DIR` | `models`, containing the selected files under their original names |
| `GENFLOW_SDCPP_BACKEND` | `vulkan0`, as shown by `sd-cli --list-devices` |
| `GENFLOW_SDCPP_MAX_VRAM` | `10` GiB of managed GPU memory, or `7` for DWD on Vulkan, with CPU weight offload |

```r
clip <- genflow::gen_video(
  "A breeze moves the flowers in the foreground. The camera stays still.",
  service = "local-native", model = "wan2.2-ti2v-5b-q8_0",
  image = "garden.png", duration_seconds = 2L, resolution = "360p",
  steps = 20L, seed = 42L, negative_prompt = "camera shake, flicker, text"
)
if (clip$status_api == "SUCCESS") print(clip$response_value) else message(clip$status_msg)
```

For [H3 Ref2VA](https://github.com/leejet/stable-diffusion.cpp/blob/master/docs/models/minimax_h3.md),
supply the scene as `image` and optional additional views in `add_img`. The model
uses these as visual references and can redraw the opening frame. Prompt tags
start at `<Picture 1>` for the scene and follow the order of `add_img`. H3 renders
on a 5 + 17k frame grid. The adapter trims excess frames and keeps the video stream.

For Pika H3 Flex, Genflow loads `pika_h3_flex_ref2va_v1_bf16.safetensors`
at strength 1 on the MiniMax H3 Ref2VA transformer and applies the six-step
LCM schedule. Supply plain movement prompts without LoRA directives.
HyperFlow H3 Flash uses `minimax_h3_ref2va_hyperflow_flash_14b-Q4_K_M.gguf`
with Euler and the sigma preset matching the requested step count.
The experimental three-step mode uses alternating points of the six-step
schedule (1, 0.914642572, 0.385223746, 0), supplied explicitly to sd-cli.
The standard four-, six- and eight-step presets are unchanged.
The same reference order and prompt tags apply to all three profiles.

H3 Ref2VA defaults to a five-second request at 768p and 16:9. The engine renders
the exact canvas listed in `gen_model_routes()` for the selected nominal
aspect ratio. The MP4 keeps those pixel dimensions. For a 1280 × 720
deliverable, use the separate video render step.

| Local model | 16:9 presets | Requested seconds |
| --- | --- | --- |
| [MiniMax H3](https://huggingface.co/MiniMaxAI/MiniMax-H3) | 1344 × 768 | 4–15 |
| [Pika H3 Flex](https://huggingface.co/Pika-Labs/Pika-H3-Flex) | 1344 × 768 or 832 × 480 | 5–15 |
| [HyperFlow H3 Flash](https://huggingface.co/VideoRebirthAI/hyperflow-h3-flash) | 1344 × 768 | 5–15 |
| π-H3 1.5 and DWD | 864 × 480 or 1344 × 768 | 2–15 |

Pika uses the [published canvas sizes](https://github.com/Pika-Labs/Pika-H3-Flex/blob/main/src/pika_h3/core/buckets.yaml).
For MiniMax and HyperFlow the menu uses the recommended 768-pixel tier.
The engines can also run other dimensions on a grid of 32 pixels. Explicit
360p and 480p preview settings from previous projects remain readable.
A new Pika 480p render uses the published size even if a previous preview
rendered at 864 × 480. The 720p crop in 0.0.61 is no longer accepted.

The H3 result in `video` reports
`render_width`, `render_height` and `render_frames` alongside the delivered
`width`, `height` and `frames`. For example, a ten-second request generates
243 frames and retains 241 including the initial frame.

Inspect the installed limits without starting the engine:

```r
model <- "hyperflow-h3-flash-ref2va-q4_k_m"
genflow::gen_model_routes("local-native", model)[[1]]$limits
genflow::gen_block_configuration("gen_video", "local-native", model)$arguments$properties$resolution
```

Higher resolutions and longer clips require more working memory. CPU weight
offload can slow generation and the active computation still needs to fit
on the GPU. The local call defaults to 1800 seconds including encoding.
Set `timeout_api` explicitly for long runs.

```r
clip <- genflow::gen_video(
  "The rabbit from <Picture 2> walks right in the orchard in <Picture 1>.",
  service = "local-native", model = "hyperflow-h3-flash-ref2va-q4_k_m",
  image = "orchard.png", add_img = list("rabbit.png"),
  resolution = "768p", aspect_ratio = "16:9", duration_seconds = 5L, seed = 42L
)
```

Omit `image` for text-to-video on Wan or FastWan. Wan, FastWan and HunyuanVideo
accept 2–5 whole seconds. Each model includes one initial frame plus the frames for that
duration at its own rate. The engine rounds dimensions to a 32-pixel grid.
For Wan, FastWan and HunyuanVideo, an omitted ratio follows the image within 9:16 to 16:9, or
defaults to 16:9 for text. The first-frame profiles pad the image to preserve its full extent.
Set `timeout_api` to cover generation and encoding. Use one worker per GPU.
The synchronous call returns an H.264 MP4 in `response_value`, with actual
dimensions, duration and sampling settings in `video`. If publication fails,
save the retained temporary file before the R session ends.

## Video with supplied audio

`gen_video()` supports these qualified image + audio endpoints:

- Fal: `fal-ai/kling-video/ai-avatar/v2/standard` and `/pro`.
- Replicate: `wan-video/wan-2.2-s2v`.

The input image must be one composed scene, not a character sheet. Use image
reference generation first when the source material is a character sheet.
Supply a local image and a local speech audio file, including output of
`gen_tts()`. The selected model must be qualified; arbitrary catalog video rows
are not assumed to support these inputs. Credentials are `FAL_API_KEY` (or
`FAL_KEY`) and `REPLICATE_API_TOKEN`.

```r
result <- gen_video("Gentle expressive movement", image="scene.png",
  audio="speech.wav", service="fal",
  model="fal-ai/kling-video/ai-avatar/v2/standard")
```

For durable orchestration, call `gen_video_submit()` once, save its receipt,
poll with `gen_video_poll()`, then use `gen_video_collect(receipt, audio=...)`.
The receipt stores the task ID and, for original audio, its SHA-256 as a plain
hexadecimal string. It excludes credentials and media. Polling and collection
also accept older RDS receipts with an OpenSSL class on that string.
Collection verifies the original audio hash and replaces the provider's
track with that audio (AAC in MP4). Polling and collection never submit another
prediction. An ambiguous submission must not be automatically repeated.
Provider outputs have limited retention: recover a completed result promptly.

Current input limits: image 10 MiB, audio 100 MiB; qualified clip duration at
most 300 seconds for Fal or 60 seconds for Replicate. These conservative local
limits do not guarantee a provider will accept every file. Returned videos must
have a duration consistent with the supplied audio and decode successfully.

`gen_video_compose(image,audio)` creates a narrated **still-frame** video
locally. It does not synthesize animation or lip motion. `gen_video_join(videos)`
normalizes an ordered collection to 16:9 H.264/AAC and writes one MP4. Both use
FFmpeg, accept 640/1280/1920 width and 24/25/30 fps, and run without API charges.
Studio exposes these as **Imagem com narração** and **Unir vídeos**.

Protocol tests use simulated provider responses and real local media. They do
not establish visual quality or constitute a live paid-provider acceptance test.

Provider references:
- https://fal.ai/models/fal-ai/kling-video/ai-avatar/v2/standard/api
- https://replicate.com/wan-video/wan-2.2-s2v/api
- https://replicate.com/docs/reference/http

### Pi-H3 1.5

Use a movement prompt by itself or supply either or both endpoints. An
`image` anchors the start and a `last_image` anchors the end. A frame guides
generation and may differ from the supplied pixels. FL2VA accepts one of
each endpoint. Use a Ref2VA profile for a list of style or character references.

```r
clip <- genflow::gen_video(
  "A white rabbit hops along the orchard path and smiles.",
  service = "local-native", model = "pi-h3-1.5-dwd-fl2va-q4_k_m",
  image = "orchard.png", last_image = "arrival.png",
  steps = 2L, duration_seconds = 5L, aspect_ratio = "16:9",
  resolution = "480p", seed = 8562L, persist = FALSE
)
```

Default duration is 5 seconds. The 16:9 grids are 864 × 480 and 1344 × 768.
The MP4 has one initial frame plus 24 frames per second. When a final frame
is present, trimming preserves both endpoints by dropping excess interior
frames. The joint sampler uses the [1.5 schedule](https://github.com/Lakonik/ComfyUI-piFlow/blob/main/docs/piH3.md)
and the matching adapter as both a projection override and a LoRA.
DWD uses normalized final video tokens and the adapter's Sol refiner.
The original H3 VAE still encodes input images. The DWD engine exposes
the final joint latent and the visual features in a single sampling pass.
Both profiles decode the audio latent with the H3 audio VAE. Sound follows
the same time interval as the selected frames.

For an existing DWD setup, rerun the updated `install-wan-vulkan.sh pih3-dwd`
on the rendering PC. Genflow checks for the `pi_h3::sample_dwd` operation
before inference. A custom `GENFLOW_SDCPP_DWD_BIN` must also provide it.

DWD is experimental. Check the preview for color changes and streaks around
moving subjects. Describe each action, the fixed elements of the background
and camera motion explicitly. Genflow passes the prompt through unchanged,
including the optional H3 `integrated_multimodal_description` format.
For DWD on Vulkan, Genflow also defaults
`GGML_VK_MAX_NODES_PER_SUBMIT` to `4` in the child process to reduce pressure
on the GPU queue. Explicit host settings take precedence. Managed memory
excludes additional compute buffers and the desktop. Start at 480p and two
steps, especially on 16 GiB GPUs.
