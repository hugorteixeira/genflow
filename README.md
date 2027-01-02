# 🌊 genflow — AI Generation Toolkit for R

[![Lifecycle: Experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R](https://img.shields.io/badge/R-%E2%89%A54.1-blue)](https://www.r-project.org/)
[![License: GPL v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)

> **Easy generative AI workflows for R.** Generate text, images, transcripts,
> speech, video and 3D models with cloud APIs or local models.

Use `gen_3d("front.png", views = list(left = "left.png", back = "back.png", right = "right.png"))`
for local TRELLIS. Multiple views require a Vulkan trellis.cpp build with `--view`.
`gen_3d_models("fal")` lists the supported cloud models. Pass `service = "fal"` and
the chosen model ID to use the configured `FAL_API_KEY` or `FAL_KEY`. For durable
jobs, call `gen_3d_submit()` once, then `gen_3d_poll()` and `gen_3d_collect()` with
the retained receipt. Meshy's optional `rigging = TRUE` requests a humanoid skeleton.

**genflow** connects R to OpenAI, OpenRouter, Gemini, Hugging Face, Replicate,
FAL, Ollama, llama.cpp, native speech engines, and custom OpenAI-compatible
servers. It also gives you reusable agents, parallel batches, model catalogs,
structured results, and a Shiny/RStudio management app.

### Literary screenplays

Use `gen_screenplay_prompt(text, mode = "develop", language = "pt-BR")` for a rough idea or `mode = "preserve"` for a written script. The prompt includes the same schema returned by `gen_screenplay_schema()`. Check the response with `gen_validate_screenplay(response, source_text = text)` before editorial review. Scenes and their elements preserve the order the audience experiences. The screenplay can then be used as the source for a storyboard.

Use `screenplay_extract` for transcription, `screenplay_analyze` for findings, and `screenplay_develop` to apply a review. The development model returns edits by stable scene and element ID. `gen_apply_screenplay_changes()` validates and assembles the complete screenplay.

### From screenplay to storyboard

The production document uses `genflow-storyboard` with `schema_version = 2`. Call `gen_decoupage_prompt(screenplay, "direction")` for the cast, locations, continuity and reveals. Validate the response with `gen_validate_decoupage_stage()`. For each source scene use stages `scene` and `review`, supplying the approved film direction and the previous scene for continuity. Pass the findings to `repair` when needed. Each prompt contains its JSON Schema, an unrelated example and the source material for that request.

Combine the direction and completed scenes with `gen_assemble_storyboard()`. The assembler checks the screenplay digest, source coverage, dialogue, reveal placement and timing. Pass real asset keys and provider profiles through the trusted `production` argument. `gen_compile_storyboard()` creates ordinary media and scene nodes offline. Authoring reports identify missing production settings under `requirements`.


### Storyboard subtitles

Set `faixa_legendas` on a storyboard episode or scene to build a shared, editable subtitle track from its dialogue. Scene speech crosses shot boundaries. Shot speech follows its shot when reordered. Each generated cue connects to a text input and follows the original voice clip through trims. A scene can also supply literal `trechos` with independent times in milliseconds, an optional `plan` and a speaker.

```json
{
 "faixa_legendas": {
  "estilo": {"size_pct": 4.2, "background": "#172335", "opacity": 86},
  "personagens": [{"quem": "lia", "cor": "#FFB4D4"}]
 }
}
```

The `subtitles@1` block produces portable `genflow-subtitles` JSON. Connect it to the optional `subtitles` input on `scene@2`. Existing `scene@1` definitions and storyboards using only the original boolean `legendas` retain their authored cuts.

<p align="center">
  <a href="#-getting-started">Getting started</a> ·
  <a href="#-everyday-examples">Examples</a> ·
  <a href="#-asr-for-real-world-recordings">ASR</a> ·
  <a href="#-reusable-agents">Agents</a> ·
  <a href="#-function-reference">Reference</a>
</p>

## ✨ Why genflow?

- 🚀 **One interface:** a shared result contract across text, image, STT, and TTS
- 🌐 **Cloud and local:** switch providers without rebuilding your R workflow
- 🎙️ **Serious ASR:** long-audio chunking, resume, retries, diarization, and
  explicit chunk-local speaker labels
- 🧠 **Reusable agents:** save setups and content, then pipe them into generators
- ⚡ **Parallel batches:** separate task count from worker concurrency and
  checkpoint individual results
- 🔄 **Model catalogs:** discover cloud models and manage downloaded native
  speech models
- 👁️ **Built-in viewer:** inspect generated text and media without leaving R
- 🖥️ **Interactive app:** manage credentials, models, local runtimes, and agents

| Create | Function | Typical use |
|:--:|---|---|
| ✍️ | `gen_txt()` | Text, reasoning, vision, and tool-aware prompts |
| 🖼️ | `gen_img()` | Image generation from prompts and optional references |
| 🎙️ | `gen_stt()` | Cloud or local speech-to-text |
| 🔊 | `gen_tts()` | Speech synthesis |
| 🎵 | `gen_music()` / `gen_sfx()` | Music and sound effects |

Runtime contracts, migration notes, and the boundaries for embedding Genflow
in a separate application are described in
[the runtime contract](inst/doc/runtime-contract.md). Version 0.0.9 shares
request preparation between direct calls and batches, exposes
`gen_capabilities()`, and distinguishes inference failures from file-save
failures without discarding generated content.

## Declarative validation

Version 0.0.11 adds an offline, versioned block catalog shared by execution and
workflow validation. `gen_validate_call("gen_img", list(prompt = "A garden"))`
returns prepared defaults and all argument errors without generating an image.
`gen_validate_structure(document)` checks a JSON workflow, fragment, or complete
Studio export bundle with its agents, prompts and subworkflows,
including connections, types and cycles. Direct generators perform the same
argument checks before provider work.

Version 0.0.14 adds `gen_materialize_structure(document, prefix, node_ids)`:
validate and prepare a selected workflow fragment, including its ancestors,
without executing it. It preserves authored arguments, namespaces identifiers
and returns the same portable format for an application to preview and apply.

Version 0.0.23 adds `gen_extract_structure(document, node_ids)`: keep exactly the
selected pieces, expose their typed input/output boundaries and reuse the result
as an ordinary workflow. `subworkflow` and `foreach` use a stable `workflow_id`;
the application resolves publications and freezes execution. Reference discovery
and remapping are shared through `gen_definition_references()` and
`gen_remap_definition()`.

Workflow pieces now have a fixed purpose and a configurable origin. `content`
contains inline AI settings, ordered primary parts and explicit typed additions.
`text.join` and `list` are deterministic transformations. Only the current
contract for each block is supported; incompatible documents are rejected without
automatic conversion. Omitted versions resolve to the current contract, and
prepared documents record that exact version.

See [block contracts and the workflow format](inst/doc/block-contracts.md) for
examples, supported schema keywords, validation limits and versioning.

Version 0.0.15 adds [canonical diagnostics](inst/doc/diagnostics.md): stable codes,
pt-BR messages, rule parameters, original document paths, piece/field context
and nested causes. `gen_error_catalog()` exposes the schema and message catalog;
`gen_error_summary()` formats a diagnostic for people. Execution decisions use
explicit outcome and retry fields, independently of translated explanations.

Service/model [parameter schemas](inst/doc/parameter-schemas.md) add immutable
revisions, validated `model_options` and portable snapshots to the same contracts.
They reuse the existing model catalog directory and the public management API;
workflows can carry their selected schema without installing it globally.

## 🚀 Getting Started

### Installation

```r
# install.packages("pak")
pak::pak("hugorteixeira/genflow")
```

### Your first call

Keep cloud credentials in environment variables rather than scripts. The app
can add, import, or remove supported keys from your user `.Renviron`:

```r
library(genflow)
gen_interface()
```

Open **Models > Credentials**, save the key, refresh that provider's catalog,
and select a model in a setup or agent.

<details>
<summary><strong>Prefer to configure credentials manually?</strong></summary>

```text
OPENAI_API_KEY=...
GOOGLE_API_KEY=...       # GEMINI_API_KEY is also accepted
HUGGINGFACE_API_TOKEN=...
REPLICATE_API_TOKEN=...
FAL_API_KEY=...
```

Use `usethis::edit_r_environ()`, then restart R or reload the file with
`readRenviron("~/.Renviron")`. Secrets are not stored in agents, catalogs,
local-inference settings, or ordinary configuration bundles.

### Move selected keys to another installation

In **Models > Credentials > Transfer keys**, choose **Export**, select the
fields to include and confirm a unique password of at least 12 characters.
Use **Import** on the destination, preview the file, choose the fields and
confirm any replacements. The two installations can use different files.
Keep the password separate from the downloaded `.gfcred`. Anyone with both
can recover the selected credentials.

The transfer reads the configured file only. It ignores unrelated variables,
custom provider fields, server URLs and values present only in the R process.
Only registered built-in provider keys, tokens and account IDs are eligible.
Use the local manager in a trusted session. Web applications must restrict
both directions to administrators. Never put the file or password in a
workflow, prompt, repository or log. The Linux console importer requires
Python 3 and a terminal. Building the R package on Ubuntu requires
`libsodium-dev` for the sodium dependency.

In R, inspect `gen_preview_credentials()$fields`, then call
`gen_export_credentials(selection, password)` with a character vector of
field names and a password from an interactive password prompt. The result
is the encrypted string to save. On the destination, call
`gen_preview_credentials(archive, password)` and pass its revision to
`gen_import_credentials(selection, archive = archive, password = password,
expected_revision = preview$revision, set_session = FALSE)`. An existing
field requires `overwrite = TRUE`. A changed file requires a fresh preview.
By default the previous destination is backed up locally with private file
permissions. Protect that backup as carefully as the original.

</details>

Generate text and inspect the normalized result:

```r
result <- gen_txt(
  context = "Explain why reproducible backtests need point-in-time data.",
  service = "openai",
  model = "gpt-5-mini",
  reasoning = "medium"
)

result$status_api
result$response_value
```

OpenAI text calls accept `max_output_tokens` to cap generated tokens, including
reasoning. For example, use `reasoning = "minimal", max_output_tokens = 1024`
for a small test. This cap also works in saved agents and batches; inspect
`truncated` before using incomplete output. Other services currently reject
this explicit parameter. `NULL` keeps the provider default.

Every high-level generator returns a list with `response_value`, `service`,
`model`, `duration`, `status_api`, and `status_msg`. Text adds token estimates;
successful media calls add saved-file information.

Generated files default to `~/.genflow`. Change the root globally with:

```r
options(genflow.output_dir = "/absolute/path/to/genflow-output")
```

## 💡 Everyday Examples

### Local text with Ollama or llama.cpp

```r
ollama_result <- gen_txt(
  "Summarize this release note in five bullets.",
  service = "ollama",
  model = "llama3.2"
)

llamacpp_result <- gen_txt(
  "Draft a concise incident report.",
  service = "llamacpp",
  model = "local-model"
)
```

The default endpoints are `http://127.0.0.1:11434` for Ollama and
`http://127.0.0.1:8080` for llama.cpp. genflow talks to these servers; it does
not install or supervise them.

### Image generation

```r
image_result <- gen_img(
  prompt = "A clean isometric diagram of a reproducible data pipeline",
  service = "openai",
  model = "gpt-image-2",
  h = 1024,
  y = 1024
)

gen_view(image_result)
```

References may be paths, HTTP(S) URLs or image data URIs. Pass one string or an
ordered vector/list, including `previous_image$response_value`. Reference support
is model-specific; inspect `gen_capabilities(service, model)$image_references`.
Supported models include OpenAI GPT Image (up to 16 references), local FLUX 3
Image Klein (up to ten) and `fal-ai/flux-2/edit` (up to four). Models without
reference support reject these inputs.

```r
scene <- gen_img("Reference 1 is the rabbit; reference 2 is the cat, in a garden",
                 add_img = c("rabbit.png", "cat.png"),
                 service = "openai", model = "gpt-image-2")
```

Image calls require FFmpeg and ffprobe. A successful result is one decoded PNG,
JPEG or WebP, even when delivered as a URL, base64, bytes or a ZIP with one image.
`result$image` contains actual format, MIME and dimensions; `dimensoes` now reports
the real image dimensions. Sources are bounded to 50 MiB and 64 million pixels.
A ZIP is streamed without extracting provider-controlled paths. Multiple outputs
are rejected explicitly; use separate calls to generate alternatives.

If generation succeeded but download/validation/publication failed, the result
retains `inference_status = "SUCCESS"`, `status_api = "ERROR"` and an
`image_receipt`. `gen_img_recover(result, persist = FALSE)` reprocesses that receipt
without another inference. Receipts can contain expiring URLs or image bytes;
store them with your job, not in public diagnostics. Batch automatic recovery
retains these failures for explicit media recovery. Invalid media stays invalid.

#### Image and video size discovery

A model list update also refreshes the sizing metadata. The update reads
the provider's catalog and published schemas once. Both full and single-model
updates use the same schema reader. Missing fields stay unavailable. A failed
audit leaves the previous CSV in place. No generation requests are made.

```r
updated <- gen_update_models("openrouter", fail_on_error = TRUE)
attr(updated, "media_sizes")$openrouter

cfg <- gen_block_configuration("gen_video", "openrouter", "google/veo-3.1")
size <- cfg$arguments[["x-ui"]]$media_size
size$resolutions
size$ratios
size$exact
```

The coverage report separates models with documented controls, suggested
sizes, and provider-controlled output. If an endpoint publishes an exact size,
pass it as `resolution = "1280x720"` with no aspect ratio. For other endpoints
choose a published tier and ratio. The adapter restores the provider's
spelling and data type. Previews use a known canvas or the native generator's
own calculation. An omitted option retains the model's default.

For fal and Replicate, `pixel_options` can accompany a named size menu.
Use `image_preset = list(width = 1024L, height = 768L)` on supported image
models. Both axes are checked against the discovered bounds, increments and
enumerations before submission. Use the explicit preset for a provider grid
even if its size happens to match the old generic defaults. The presence of
two field names alone does not establish a valid grid.

#### Choosing image sizes

Read the installed model's options offline via the same configuration used
by the editor. A numeric choice is stored as a width (`y`) and height (`h`).
Existing calls that supply those fields keep their sizing behavior.

```r
model <- "flux-3-image-klein-q8_0"
cfg <- gen_block_configuration("gen_img", "local-native", model, resolve = TRUE)
sizes <- cfg$arguments[["x-ui"]]$media_size
sizes$presets

wide <- list(aspect_ratio = "16:9", resolution = "1K")
gen_image_dimensions("local-native", model, wide)  # y = 1360, h = 768
```

The `pixels` mode includes the step and suggested dimension pairs. Klein
follows the [official resolution selector](https://huggingface.co/spaces/black-forest-labs/flux-3-image-klein/commit/c4366152fee6bc732edda1e3dc96bf85dd795dc1)
for 1K, 2K and 4K. The pixel budget is based on an equivalent square.
Edges are rounded to multiples of 16 and capped at 4096 for these presets.
Choose `720p` or `UHD` for exact 1280 × 720 or 3840 × 2160 output at 16:9.
Large outputs require more GPU memory. For automatic framing, pass
`image_preset = list(aspect_ratio = "auto", resolution = "1K")` and
`add_img` to `gen_img()`. Only the first reference sets the aspect ratio.

The `fixed` mode offers exact size pairs. In `choices` mode, use the tokens
in `ratios` and `resolutions`, for example `image_preset = list(aspect_ratio =
"9:16", resolution = "2K")` on an OpenRouter model advertising both options.
The provider determines final pixel dimensions. The full update includes size enums. To refresh one fal or Replicate
model separately, use `gen_refresh_model_schema()`. The `provider` mode has no confirmed size control. The request is
validated again when it runs, so an unavailable choice fails before submission.

#### Local FLUX 3 Image Klein

```r
cup <- gen_img("A blue ceramic mug beside an orange",
               service = "local-native", model = "flux-3-image-klein-q8_0",
               y = 768L, h = 512L, model_options = list(seed = 7031L))
if (cup$status_api == "SUCCESS") {
  yellow <- gen_img("Change the mug to lemon yellow, keep the orange",
                    service = "local-native", add_img = cup$response_value,
                    y = 768L, h = 512L)
}
```

This profile uses stable-diffusion.cpp with FLUX 3 support and Vulkan. It
defaults to 1024 × 1024, Euler, 16 steps, CFG 1 and a random seed (`-1`).
Use multiples of 16 for width (`y`) and height (`h`). Each call publishes one
PNG. Use `max_poll_seconds` to budget setup and inference (default 600 seconds).

Install `sd-cli` in `$XDG_DATA_HOME/genflow/stable-diffusion.cpp/bin` or on
`PATH`, or set `GENFLOW_SDCPP_BIN`. Genflow looks for the following files in
the sibling `models` directory and in `~/SwarmUI/Models`. It does not download
or copy weights. The default for `XDG_DATA_HOME` is `~/.local/share`.

- `unet/flux-3-image-klein-Q8_0.gguf`
- `text_encoders/Qwen3-VL-4B-Instruct-Q4_K_M.gguf`
- `VAE/Flux/flux2-vae.safetensors`

For a custom root, set `GENFLOW_SDCPP_IMAGE_MODELS_DIR` (image only) or
`GENFLOW_SDCPP_MODELS_DIR` (shared with video). Flat directories also work.
Host settings `GENFLOW_SDCPP_BACKEND` and `GENFLOW_SDCPP_MAX_VRAM` default to
`vulkan0` and 10 GiB. Use `gen_model_choices("local-native", "image.generate")`
for the current installation status. A compatible build can also select
a local device such as `cuda0`, `metal` or `cpu` in `GENFLOW_SDCPP_BACKEND`.
Use a device that appears in `sd-cli --list-devices`. For discovery without
downloading models, refreshing catalogs or starting inference, call
`gen_native_media()$models`. The result lists complete local image and
video profiles. An application may use a personal worker address in its
portable definition. Direct calls to `gen_img()` and `gen_video()` always
use the native model ID on the computer that runs inference.

### Cloud speech-to-text

```r
transcript <- gen_stt(
  "interview.ogg",
  service = "openai",
  model = "whisper-1"
)

transcript$response_value
```

### Text-to-speech

```r
speech <- gen_tts(
  "The validation run completed successfully.",
  service = "openai",
  model = "gpt-4o-mini-tts",
  voice = "alloy"
)
```

For a local [Drama 3 dialogue](inst/doc/local-inference.md#native-dialogue-with-fish-audio-drama-3),
use an audio.cpp GGUF and keep the speaker turns in one request.

```r
episode <- gen_tts(
  "<|speaker:0|> Você já se perdeu de propósito? <|speaker:1|> Já. Chamei de viagem.",
  service = "local-native", model = "drama-3-backbone-8bit-experts-Q2_K.gguf",
  format = "wav", native_device = "vulkan", timeout_api = 900
)
```

For local VoxCPM2, set `service = "local-native"` and describe the voice with
`instructions = "A young woman with a gentle and warm voice"`. Genflow formats
the engine input automatically. Use `reference_audio` to reuse a character's
voice; this adapter has no named `voice` catalog. See
[native TTS](inst/doc/local-inference.md#native-speech-synthesis-voxcpm2) and
[service/model schemas](inst/doc/parameter-schemas.md#example-reusable-voice-descriptions)
for free-form descriptions or registered choices.

Voice content blocks expose direction through the `voice_instructions` role,
separately from their spoken content. Its single value accepts inline text, a
text/JSON asset, or a connection to another block, and binds to `instructions`.
The model schema still controls accepted values. A literal agent parameter is
allowed when this role is absent; specifying both sources is rejected.

### Music and sound effects

```r
# Set ELEVENLABS_API_KEY in the environment, never in a saved workflow.
sfx <- gen_sfx("Small bird flapping its wings", duration_seconds = 2)
music <- gen_music("Gentle piano and flute, a children's story", duration_seconds = 30)
song <- gen_music("Gentle acoustic folk", instrumental = FALSE,
                  lyrics = "Hello, my friend\nLet us play again", duration_seconds = 30)

# Existing ACE-Step 1.5 REST server. No model installation/loading is performed.
local_music <- gen_music("Gentle piano", service = "acestep",
                         model = "acestep-v15-turbo", format = "wav")

forest <- gen_sfx("Leaves rustling in a light breeze", service = "local-native",
                  model = "moss-soundeffect-v2.0", duration_seconds = 3)
theme <- gen_music("Soft acoustic guitar and flute", service = "local-native",
                   model = "stable-audio-3-medium", duration_seconds = 12)
```

Native sound uses the `audiocpp_cli` executable from [audio.cpp](https://github.com/0xShug0/audio.cpp/releases/tag/v0.9.6).
Place it on PATH or set `GENFLOW_AUDIOCPP_BIN` for the worker. Hardware
selection uses `GENFLOW_AUDIOCPP_BACKEND` (for example `vulkan`, `cuda` or `cpu`).
Put these files under `$XDG_CACHE_HOME/genflow/audio.cpp/models` (on Linux,
`~/.cache/genflow/audio.cpp/models` by default), or set `GENFLOW_AUDIOCPP_MODELS_DIR`.

| Workflow model | Operation | Required files relative to the models directory |
| --- | --- | --- |
| `acestep-v15-turbo` | Music, optionally sung | `ACE-Step1.5-GGUF/turbo/ace-step-1.5-turbo-q8_0.gguf` |
| `stable-audio-3-medium` | Instrumental music up to 380 s, effects | `Stable-Audio-3-Medium-GGUF/stable-audio-3-medium-q8_0.gguf` |
| `yue2-3b` | Music, optionally sung | `Yue2-3B-GGUF/` with the Q8_0 model, F16 VAE and four configuration/tokenizer files in `sidecars/` |
| `moss-soundeffect-v2.0` | Effects | `MOSS-SoundEffect-v2-GGUF/moss-soundeffect-v2-q8_0.gguf` |

The [audio.cpp model collection](https://huggingface.co/audio-cpp/audio.cpp-gguf)
and [YuE2 package](https://huggingface.co/audio-cpp/Yue2-3B-GGUF) provide the
weights. Installation is separate from generation. A native effect with
unspecified duration targets ten seconds. Native music accepts an optional seed.
The original WAV is retained in the recovery receipt if encoding or publication fails.

`gen_sfx/2` and `gen_music/2` own defaults and validation, just like the other
block contracts. They return the common result fields plus `audio` metadata.
`duration` is elapsed execution time; `audio$duration_seconds` is measured
media duration, and `audio$requested_duration_seconds` records the request.
The actual format is detected from bytes; a provider returning a different
valid format is reported accurately rather than given a misleading extension.
FFmpeg and ffprobe are required. One output up to 150 MB and 660 seconds is
validated and decoded before publication.

ElevenLabs supports SFX models `eleven_text_to_sound_v2` and
`eleven_text_to_sound_v3` (default), and music models `music_v1`, `music_v2`,
`music_v2_5` (default). Music defaults to instrumental; vocals require explicit
lyrics and `instrumental = FALSE`. The lyrics adapter sends one section/chunk,
limited to 120 seconds, 30 lines and 200 characters per line. Instrumental
music supports 3–600 seconds; SFX supports 0.5–30 seconds or automatic length.
Music accepts MP3/Opus; SFX also accepts WAV. Account entitlements still apply.
Seed is supported for explicit lyrics, not the ElevenLabs prompt-only route.

ACE-Step uses `ACESTEP_BASE_URL` (default `http://127.0.0.1:8001`) and optional
`ACESTEP_API_KEY`. It supports 10–600 seconds and MP3/WAV/Opus/FLAC/AAC. The
adapter submits one text-to-music task, with automatic lyric/caption rewriting
and thinking modes disabled. It polls the same task and downloads only from
the same server's `/v1/audio` endpoint. Local hardware and server installation
are managed outside Genflow. `ELEVENLABS_BASE_URL` or explicit `base_url` can
override the corresponding API endpoint; endpoints are part of runtime/cache
identity, while credentials are not saved in receipts.

A timeout after submission may have an unknown outcome. If the result contains
`audio_receipt`, `gen_audio_recover(result, persist = FALSE)` queries/downloads
and publishes the **existing** result; it never submits another generation.
Without a receipt, Genflow cannot safely recover a missing provider response.
Batch automatic recovery preserves ambiguous or successful inferences instead
of resubmitting them. Use agents of type `Music` or `SFX`; these use the same
functions in sequential or PSOCK batches. `gen_update_models()` supports both
services: ElevenLabs lists documented adapter models (not account availability),
while ACE-Step lists models already loaded on its server.

Provider contracts: [ElevenLabs SFX](https://elevenlabs.io/docs/api-reference/text-to-sound-effects/convert),
[ElevenLabs Music](https://elevenlabs.io/docs/api-reference/music/compose),
[ACE-Step REST API](https://github.com/ace-step/ACE-Step-1.5/blob/main/docs/en/API.md).
Volume, fades and timeline composition are separate from generation.

## 🎙️ ASR for real-world recordings

Gemini and OpenRouter transcribe prerecorded files directly. Set
`GOOGLE_API_KEY` (or `GEMINI_API_KEY`) or `OPENROUTER_API_KEY` for the selected
service. Refresh its catalog to discover compatible file models.

```r
gen_update_models(provider = "openrouter")
choices <- gen_model_choices("openrouter", "audio.transcribe", "audio")
choices$model[choices$compatible & !choices$needs_inputs]

gen_stt("note.mp3", service = "gemini", model = "gemini-transcribe-1")
gen_stt("note.mp3", service = "openrouter", model = "google/gemini-3.5-transcribe")
```

Gemini sends inline audio and supports speaker labels for up to 15 minutes per
request. For larger recordings, use compressed audio and an explicit
`chunk_segment_seconds` within the limits of the selected service.
`timestamps = TRUE` requests word timings on Gemini or segment timings on
OpenRouter where supported. Neither adapter accepts a free-form prompt.
Streaming and batch-only models are excluded from these choices.

`gen_stt()` can prepare a recording, split it into contiguous fixed-duration
chunks when requested, resume completed parts, retry transient failures,
namespace independently produced speaker labels, and return one auditable
result. It does not overlap chunks or guess speaker identity between them.

### Choose where transcription runs

| Path | `service` | Best for |
|---|---|---|
| ☁️ Managed API | `openai`, `groq`, `assemblyai`, `cloudflare`, `voicegain`, `hf`, `replicate` | Minimal local setup |
| 🏠 Native CLI | `local-native` | GGUF speech models through CrispASR or moss-transcribe.cpp |
| 🔌 Your server | `local-openai` | Any server implementing the OpenAI multipart transcription contract |

### Native ASR quick start

Configure a compiled native engine once, diagnose it, and then select a
compatible downloaded model:

```r
gen_local_config(
  stt_native_engine = "crispasr",
  stt_native_crispasr_executable =
    "/absolute/path/to/CrispASR/build-vulkan/bin/crispasr",
  stt_native_device = "vulkan"
)

gen_local_diagnostics(
  adapters = "local-native",
  check_endpoints = FALSE
)

native_result <- gen_stt(
  "meeting.wav",
  service = "local-native",
  model = "granite-speech-4.1-2b-q4_k.gguf",
  timeout_api = 1800
)
```

The app keeps the CrispASR and moss-transcribe.cpp executable paths separately
under **Local > Native STT**, so switching engines does not erase either setup.
Model compatibility is owned by the selected engine; a GGUF file is not
automatically compatible just because it came from Hugging Face.

### Long audio, speakers, and resumable work

This is the complete durable path for a long, multi-speaker recording:

```r
meeting <- gen_stt(
  "meeting.wav",
  service = "local-native",
  model = "moss-transcribe-diarize-0.9b-q8_0.gguf",
  native_engine = "crispasr",
  diarize = TRUE,
  timestamps = TRUE,
  chunking = "auto",
  chunk_segment_seconds = 600,
  chunk_format = "mp3",
  checkpoint_dir = "meeting-stt-work",
  checkpoint_retention = "results",
  output = "transcript",
  timeout_api = 1800
)

meeting$response_value
meeting$diarized_transcript
meeting$saved_metadata_file
meeting$metadata$chunking
meeting$metadata$chunk_merge
```

`output = "transcript"` is still a structured result — never a character
shortcut. It keeps the common runtime fields plus normalized transcript,
segments, diarization, chunking, and chunk-merge metadata.

```mermaid
flowchart LR
  A[Original audio] --> B[Prepare and validate]
  B --> C{Longer than requested duration?}
  C -->|No| D[STT adapter]
  C -->|Yes| E[Contiguous fixed-duration chunks]
  E --> D
  D --> F[Validated checkpoints]
  F --> G[Sequential merge]
  G --> H[Plain transcript]
  G --> I[Chunk-local labels, timestamps, metadata]
```

#### Speaker-aware output

Models with native speaker metadata expose readable turns through
`diarized_transcript` while preserving the plain text in `response_value`.
For one input, labels are normalized to `S01`, `S02`, and so on. If Genflow
must split the recording into independent model inputs, labels become
`C01:S01`, `C02:S01`, and so on: the prefix states the chunk scope and does not
claim that equal local numbers are the same person. The original provider label
remains in `speaker_local`. With
`save_txt = TRUE`, a JSON sidecar in `saved_metadata_file` preserves the
structured transcript and audit metadata.

Only speaker labels returned by the selected provider/model are retained.
Genflow does not run an auxiliary speaker segmentation or voice-embedding
pipeline. Each independently transcribed chunk therefore keeps an explicit
chunk-local namespace.

<details>
<summary><strong>What the long-audio pipeline guarantees</strong></summary>

- **Explicit splitting:** `chunking = "auto"` splits only when
  `chunk_segment_seconds` is set and the recording is longer than that value.
  Chunks are contiguous, have no overlap, and preserve source order.
- **Safe resume:** persistent checkpoints are validated against the source,
  effective configuration, model/executable signature, size, duration, and
  chunk fingerprint before reuse.
- **Bounded ownership:** one run has one writer. Stale locks are recovered
  conservatively, and cleanup is limited to Genflow-owned files for that source.
- **Useful retention:** `checkpoint_retention = "results"` removes prepared
  chunk audio only after final success. Completed parts remain easy to inspect
  as `part_NNNN.txt`, while hidden structured checkpoints preserve safe resume.
- **Mechanical stitching:** every chunk transcript is concatenated in source
  order. No boundary text is removed and no speaker is mapped from one
  independently transcribed chunk to another.
- **Honest output:** chunk timestamps become recording timestamps. Speaker
  labels stay recording-scoped for one input and explicitly chunk-scoped for
  multiple inputs.

Persistent runs use readable names containing the requested service, effective
model, creation time, and an eight-character code. The full collision-resistant
key remains inside `manifest.rds`. Checkpoint folders contain prepared audio and
transcript data; treat them as sensitive and budget their disk usage accordingly.

</details>

<details>
<summary><strong>Formats, limits, and native model notes</strong></summary>

- `chunk_format = "auto"` uses PCM mono 16 kHz WAV for native calls and compact
  mono 16 kHz MP3 for remote calls. CrispASR also accepts explicit MP3;
  moss-transcribe.cpp requires WAV.
- All STT models split only when `chunk_segment_seconds` is explicitly set.
  Without it, Genflow sends the recording as one input; choose a segment
  duration appropriate to the model's documented input limits.
- MOSS Diarize defaults its CrispASR KV cache to `q8_0`. Explicit `f16`,
  `q8_0`, or `q4_0` wins; `q4_0` is supported but not recommended because
  degraded output has been observed.
- The default timeout grows with audio duration. Use
  `timeout_per_audio_minute = 0` only when you intentionally want a fixed
  timeout.
- `gen_stt_capabilities()` exposes adapter-owned input constraints, while
  `gen_stt_signature()` gives downstream caches a secret-free fingerprint of
  the effective STT configuration.

</details>

For the full runtime precedence, model-download workflow, Vulkan notes, and
security boundaries, see [Local inference](inst/doc/local-inference.md). The
complete argument and return contract lives in [`gen_stt()`](man/gen_stt.Rd).

## 🧠 Reusable Agents

Save provider settings and content once, then pipe the resulting agent into
generators:

```r
set_setup(
  sname = "reviewer",
  service = "openai",
  model = "gpt-5-mini",
  reasoning = "medium",
  type = "Chat"
)

set_content(
  cname = "release_notes",
  context = "Review these release notes for ambiguity and missing risks."
)

agent <- set_agent(
  name = "release_reviewer",
  setup = "reviewer",
  content = "release_notes"
)

agent |> gen_txt()
agent |> gen_img(prompt_override = "A minimal release dashboard")
```

Setups, content, and agents persist below
`tools::R_user_dir("genflow", "cache")` and survive across R sessions.

Launch the manager from R or the **Launch Genflow Agent Interface** RStudio
addin:

```r
gen_interface()
```

<p align="center">
  <img src="./gen_interface.png"
       alt="Genflow interface for creating and reusing agents"
       width="900">
</p>

## 👁️ Easy Object Visualization

Pass one or many structured results to `gen_view()`:

```r
gen_view(result, image_result, transcript)
```

<p align="center">
  <img src="./gen_view.png"
       alt="Genflow viewer displaying generated objects"
       width="900">
</p>

## ⚡ Parallel Batches

```r
agent <- get_agent("release_reviewer")

results <- agent |> gen_batch_agent(
  qty = 12,
  instructions = "Write a concise release announcement.",
  workers = 3,
  persist = FALSE
)

gen_view(results)
```

`qty` is the number of tasks; `workers` is the concurrency ceiling. The default
PSOCK backend is safe for provider networking on every operating system. Use
`checkpoint_each` for one atomic RDS checkpoint per task when a caller needs
durable partial progress.

## 🔄 Models and Local Runtimes

```r
gen_update_models(
  provider = c("openai", "hf", "local-native"),
  fail_on_error = TRUE
)

gen_show_models(provider = "hf", type = "Chat")
gen_show_models(provider = "local-native", type = "Audio")
```

Remote Hugging Face inference (`hf`) and downloaded native audio models
(`local-native`) are intentionally separate catalogs. In the app, use
**Models** to choose provider/model pairs and **Local** to configure or diagnose
the runtime that executes them.

### Model capabilities across services

`gen_models(include_tags = TRUE)` returns one row per service and exact model
ID. `gen_capabilities(service, model)$model_record` exposes the same tags, their
sources, routes and pending capabilities. These reads are offline. They combine
provider metadata and all qualified endpoints for one ID, keeping services separate.
A model can be listed with tags even when Genflow has no transport for it.
The `operations` column lists integrations. Use `gen_model_match()` with the
intended input roles before running a request.
Use `directory` to select a particular catalog. Existing six-column consumers
can keep calling `gen_models()` without arguments.

```r
catalog <- gen_models(include_tags = TRUE)
vision <- vapply(catalog$tags, function(x) "vision" %in% x, logical(1))
catalog[vision, c("service", "model", "canonical_id")]
choices <- gen_model_choices("gemini", "text.generate", "add_img")
choices$model[choices$compatible %in% TRUE & !choices$needs_inputs]
gen_capabilities("local-native", "stable-audio-3-medium")$model_record$tags
```

For an editor, use the same role names when querying the selected model.
Repeat each role once per attachment. Pass newly opened slots that still
need a connection in `empty_inputs`. Both functions operate offline.

```r
slots <- c("image", rep("add_img", 8))
model <- "pika-h3-flex-ref2va-q4_k_m"
choices <- gen_model_choices("local-native", "video.generate", slots)
check <- gen_model_inputs("local-native", model, "video.generate", slots)
check$status
check$blocked$add_img
```

The status covers media inputs only. Keep `unverified` separate from
`ready`, and use `reason` to explain missing or incompatible inputs.
`blocked` applies to prospective additions. Existing references remain
editable. Use `gen_validate_call()` for the complete call before running it.
For a video piece, the first reference can supply the scene for H3 profiles.
Direct calls to `gen_video()` retain their explicit `image` argument.

| Tag | Meaning |
| --- | --- |
| `decision`, `classification`, `scoring`, `rerank` | Structured decisions, classification, scoring and ranking |
| `text.generate`, `vision` | Text generation and image understanding |
| `audio.input`, `video.input`, `pdf` | Context accepted for text generation |
| `reasoning`, `tools` | Model features. Check `adapter_features` for available controls. |
| `image.generate`, `image.edit` | Image output and image references |
| `audio.transcribe`, `audio.speak` | File transcription and speech synthesis |
| `audio.music`, `audio.sfx` | Music and sound effects |
| `video.generate`, `video.edit`, `video.extend`, `video.upscale` | Video generation, editing, extension and upscaling |
| `model3d.generate`, `model3d.edit` | 3D reconstruction or editing |
| `image.output`, `video.output`, `audio.output` | Known output medium with no more specific task identified |

For example, a Gemini `createDecision` method maps to `decision`. The
[Qwen decision model](https://docs.qwencloud.com/models/decision-model-stable)
also declares classification and scoring. A thinking flag alone yields
`reasoning`. A generic `generateContent` method cannot identify the output
medium. For catalogs that supply IDs only, reviewed exceptions fill gaps.

The updater translates Hugging Face pipeline tags, fal endpoint categories,
[Replicate schemas](https://replicate.com/docs/reference/http/) and
[OpenRouter video tasks](https://openrouter.ai/docs/api/api-reference/video-generation/list-videos-models).
It reads MIME types or file extensions from examples without downloading
files. A generic URI is insufficient. A live Hub entry served only by a
third party may have a tag but no matching native inference transport.

```r
models <- gen_models(include_tags = TRUE)
models[vapply(models$tags, function(x) "decision" %in% x, logical(1)),
       c("service", "model", "tags", "operations")]
gen_show_models(type = c("image.edit", "video.extend"))
```

The tag list describes the model. `gen_model_choices()` and
`gen_model_match()` evaluate a specific operation, its transport and input
requirements. A single model may have multiple endpoints with different
required arguments. Only qualified routes can enable an operation. Empty tags
mean insufficient evidence. A `pending_tags` entry means that a particular
capability is still unverified. The legacy Vision type is displayed as Chat.
Use `gen_show_models(type = "vision")` or `gen_show_models(type = "reasoning")`
to filter by tag. The Shiny Models table marks pending tags with a question
mark. `gen_native_models(include_tags = TRUE)` also identifies auxiliary
weights for voice activity detection, speaker segmentation and punctuation.

`gen_update_models()` refreshes the chosen service. For example, the
[OpenRouter catalog](https://openrouter.ai/docs/guides/overview/models) supplies
modalities and supported parameters, [Gemini](https://ai.google.dev/api/models)
can supply a base ID and thinking support, and
[Claude](https://platform.claude.com/docs/en/api/models/list) publishes
capabilities per model. Local discovery reads
[Ollama model details](https://docs.ollama.com/api-reference/show-model-details)
within a time budget and the
[llama.cpp server catalog](https://github.com/ggml-org/llama.cpp/blob/master/tools/server/README.md).
A local filename or a custom server's vision setting alone cannot confirm
image input. Native speech choices use the current managed inventory.

#### OpenAI model capabilities

The [Models endpoint](https://developers.openai.com/api/reference/resources/models/methods/list/)
supplies the IDs visible to an account. The installed OpenAI registry qualifies
those IDs and their documented snapshots when opening or updating the catalog.
An update never adds a reviewed ID that the account did not list.

```r
record <- gen_capabilities("openai", "gpt-6.2-sol")$model_record
record$tags  # text.generate, vision, reasoning
catalog <- gen_models("openai", include_tags = TRUE)
choices <- gen_model_choices("openai", "text.generate", "add_img")
choices$model[choices$compatible %in% TRUE]
```

`model` stays the exact provider ID and `canonical_id` identifies its family
record. The legacy `type` column remains available. `vision` means image input
for text generation. It is distinct from `image.generate`, `image.edit`,
`audio.transcribe` and `audio.speak`. The legacy `gen_show_models(type = "vision")`
filter uses this tag. Model choices expose `capability_tags` and distinguish
supported (`TRUE`), incompatible (`FALSE`) and unverified (`NA`) inputs.
Unreviewed IDs and configuration-specific pending tags remain unconfirmed.
Inspect `record$source` for the reference. A documented capability does not
guarantee account access. GPT-6.2 Sol and Astra omit temperature, and
Responses-only text models select the Responses endpoint automatically.

## 🔧 Function Reference

Management is also available through the [public R management API](inst/doc/management-api.md),
shared with the Shiny app. Inspect credentials, read full catalogs, manage
favorites and verify/download native model files without launching the app.

| Function | Purpose |
|---|---|
| `gen_txt()` | Generate text with cloud and local providers |
| `gen_img()` | Generate images from prompts and optional references |
| `gen_stt()` | Transcribe audio with cloud, native, or local-server adapters |
| `gen_stt_capabilities()` | Inspect adapter-owned audio limits |
| `gen_stt_signature()` | Fingerprint the effective secret-free STT configuration |
| `gen_tts()` / `gen_tts_voices()` | Synthesize speech and inspect supported voices |
| `gen_music()` / `gen_sfx()` / `gen_audio_recover()` | Generate music/effects or recover an existing result |
| `gen_batch()` / `gen_batch_agent()` | Run parallel, checkpointable workloads |
| `set_*()` / `get_*()` / `list_*()` | Persist setups, content, agents, and providers |
| `gen_local_config()` | Read or update non-secret local runtime settings |
| `gen_local_diagnostics()` | Check native executables, devices, and endpoints |
| `gen_update_models()` / `gen_show_models()` | Refresh and browse model catalogs |
| `gen_models()` / `gen_model_favorites()` | Read full catalog data and manage favorite selections |
| `gen_credentials()` / `gen_save_credentials()` | Inspect masked credential state and save registered fields |
| `gen_detect_credentials()` / `gen_import_credentials()` / `gen_delete_credentials()` | Detect, import or remove credentials |
| `gen_native_models()` / `gen_native_model_*()` / `gen_native_download_*()` | Manage native model files and download jobs |
| `gen_interface()` | Launch the interactive management app |
| `gen_view()` | View structured generation results |
| `gen_stats()` / `gen_stats_rm()` | Inspect or remove daily usage logs |
| `gen_export_bundle()` / `gen_import_bundle()` | Move validated portable bundles |
| `gen_vote()` | Extract and rank structured vote markers |

See [Architecture and runtime contract](inst/doc/architecture-and-runtime-contract.md)
for provider boundaries, persistence rules, and the integration checklist.

## 🛡️ Best Practices

- 🔐 Keep API keys in environment variables, never in agents or source code.
- 🧪 Pin important models and smoke-test the exact provider path you deploy.
- 📦 Use persistent checkpoints for expensive ASR and batch workloads.
- 📊 Inspect `status_api` and `status_msg` instead of assuming a returned object
  means success.
- 🧹 Protect transcript/checkpoint directories and remove sensitive artifacts
  according to your own retention policy.

genflow is experimental. Provider APIs, model schemas, and local engines can
change independently, so production workflows should validate the exact
versions they use.

## 🤝 Contributing

Bug reports, focused fixes, documentation improvements, and provider
integrations are welcome. Please include a reproducible example and avoid real
credentials or sensitive transcripts.

## 📄 License

GPL (>= 3), as declared in [DESCRIPTION](DESCRIPTION).

## 👨‍💻 About the Author

Hi, I'm Hugo. I build tools around trading, backtesting, and generative models
in R to iterate faster and create cool stuff. Feedback and ideas are always
welcome.

---

Project: [github.com/hugorteixeira/genflow](https://github.com/hugorteixeira/genflow)

<p align="center">Flow into the future of AI with ❤️ and ☕ in R</p>

### Model capabilities

Use `gen_model_choices("openrouter", "video.generate", inputs = "source_video")`
to browse a catalog for a piece. `gen_model_routes()` returns the roles,
required inputs, adapter and evidence for each operation. `gen_model_match()`
checks the complete set before execution. Refresh catalogs with `gen_update_models()`.
Use `gen_refresh_model_schema()` to re-inspect a fal or Replicate model.

### Local video with Vulkan

Use [Wan 2.2 or FastWan](inst/doc/video.md#local-video-with-vulkan) for a silent
MP4 from text or an initial image. HunyuanVideo 1.5 I2V requires an initial
image and uses 480p. MiniMax H3 Ref2VA uses an image plus up to eight
additional references in `add_img`. Pika H3 Flex takes six steps and HyperFlow H3
Flash offers four, six or eight, plus an experimental three-step schedule.
All three Ref2VA profiles default to 1344 × 768 at 16:9. Pika also offers 832 × 480.
MiniMax H3 accepts 4–15 seconds and HyperFlow and Pika accept 5–15 seconds.
[π-H3 1.5](inst/doc/video.md#pi-h3-15) accepts text and optional initial
and final frames. Choose two or four steps, 480p or 768p and 2–15 seconds.
Ref2VA and both π-H3 variants preserve the generated soundtrack in the MP4.
Check `clip$video$has_audio` for the actual output. To enable sound on a
previous DWD installation, rebuild its engine with the updated Genflow
installer and the `pih3-dwd` profile.
Use `gen_model_routes()` to inspect exact dimensions per aspect ratio.
Install the engine and selected weights once. Inference
runs on the selected Vulkan device without contacting a provider.

```r
clip <- gen_video("Wind gently moves the leaves in a sunlit garden",
                  service = "local-native", image = "garden.png",
                  duration_seconds = 2L, seed = 42L)
clip$response_value
```

### MiniMax H3 through vgenv

Use `gen_model_choices("vgenv", "video.generate")` to browse Base and
Cinematic offline. Each model ID includes a tier such as `base/swift` or
`cinematic/standard`. After configuring the project key in `VGENV_API_KEY`,
run `gen_update_models("vgenv")` to list authorized tiers, including Origin
when enabled. An empty or malformed refresh preserves the previous catalog.

```r
# Offline, in millionths of USD for the entire batch
estimate <- gen_video_estimate("base/swift", duration_seconds = 8, qty = 20)
estimate$amount_micros / 1e6

# Sends the supplied content to the project for a quote, without creating a job
prompt <- "Wind moves the leaves of an apple tree in morning light."
quote <- gen_video_quote(prompt, model = "base/swift", duration_seconds = 8)
quote$currency
quote$amount_micros / 1e6

# Paid generation
video <- gen_video(prompt, service = "vgenv", model = "base/swift",
                   duration_seconds = 8, resolution = "768p", audio_mode = "mute")
video$response_value
video$video_receipt
```

The defaults are 5 seconds, 768p and 16:9. Use 2–15 seconds at 768p, 4–15
at 480p or 5–15 at 1080p on Base and Cinematic. Use `image` and/or
`last_image` for keyframes. For ordered references use `add_img` (up to
nine PNG, JPEG or WebP images), `reference_clip` (one MP4 below 1080p)
and `reference_sound` (up to three WAV or MP3 tracks). For speech guidance
use `audio` with supported keyframes and optionally `audio_mode = "guide_only"`.
The provider determines available combinations. Quoting actual media sends
images inline and uploads audio and video as project assets.

The [public price table](https://vgenv.com/pricing) is an estimate. Before
each paid request Genflow checks the [V4 quote](https://vgenv.com/developers/docs)
for the exact payload. Creation rechecks the tariff. The receipt keeps
`quote` and `price` in the currencies returned by the project, usually USD
or CNY. Inspect the project ledger for settlement after a failure.

For asynchronous work, save the receipt from `gen_video_submit()` and use
`gen_video_poll()` and `gen_video_collect()` to resume without paying for
another generation. `gen_video_cancel()` requests cancellation of preparing
or queued vgenv jobs. For batches, pass a Video agent to `gen_batch_agent()`,
choose `workers` independently of `qty` and use `checkpoint_each` for durable
per-item results. Check the project before repeating an uncertain submission.

### Image to video on a private Modal deployment

The `modal` service uses an authenticated Modal workspace and the Python SDK
(tested with 1.6.3). Set `GENFLOW_MODAL_PYTHON` in the worker environment to
the absolute path of the Python interpreter with that SDK. Authenticate the SDK
as the worker user. Keep credentials out of workflow definitions.

To set up your own app, run the following from the installed package's
`system.file("scripts", package = "genflow")` directory, using the same SDK.
These commands create private resources. Preparation downloads about 126 GB of
public weights to a Modal Volume. Storage, compute and transfers may incur fees.

```sh
modal run genflow_modal_prepare.py
modal deploy genflow_modal_wan.py
```

The deployed app scales to zero. Its default maximum is one H200. Set
`GENFLOW_MODAL_MAX_CONTAINERS` at deployment to change the maximum.
The model is Wan 2.2 I2V A14B with the four-step LightX2V 720p weights.
The motion prompt and the single source image determine the seed. References are
center-cropped to 16:9. A nominal five-second clip contains 81 frames at 16 fps
(5.0625 seconds), silent H.264 at 1280 by 720.

```r
clip <- gen_video("Wind gently moves the leaves while the camera stays still.",
                  image = "garden.png", service = "modal",
                  duration_seconds = 5, resolution = "720p", aspect_ratio = "16:9")
```

Each submission starts a billable job. Keep the receipt returned by
`gen_video_submit()` to poll and collect the same call. The app commits the
MP4 to the private `genflow-wan-results-v1` volume before acknowledging it.
Collection checks the SHA-256 digest before publishing. Collect promptly while
Modal retains the call result. Downloading does not remove the remote copy.
After verifying a local copy, manage retained files through your Modal workspace.

### Video with your own audio

`gen_video()` accepts a scene image and custom speech audio through qualified
Fal and Replicate models. Its submit/poll/collect API supports durable recovery.
`gen_video_compose()` creates narrated still-frame clips and `gen_video_join()`
assembles an ordered MP4 locally. See [video contracts and examples](inst/doc/video.md).
