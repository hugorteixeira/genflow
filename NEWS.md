# genflow 0.0.75

- Coordinate provider credential edits across applications with a revision
  check under the file lock. A dedicated shared provider directory is opt-in.
- Identify missing credentials when refreshing provider catalogs.

- Preserve native H3 audio during MP4 conversion. Standard π-H3 1.5 and
  DWD decode sound from the same sampling pass as the video. Existing DWD
  installations need the updated `pih3-dwd` engine.

# genflow 0.0.74

- Catalog updates refresh image and video size controls and audit them before
  publication. The result includes per-provider `media_sizes` counts.
- Added shared `media_size` form metadata, exact remote dimensions, typed
  OpenAPI options, pixel grid validation and previews for native video.

# genflow 0.0.73

- Added model-specific image sizes to `gen_block_configuration()`, including
  Klein presets and automatic framing from the first reference.
- Added `gen_image_dimensions()` and optional `gen_img(image_preset = ...)`.
  The OpenRouter image transport now sends selected resolution tiers.
  FAL and Replicate schema refreshes retain supported image size choices.

# genflow 0.0.72

- Added MiniMax H3 video through vgenv, including model discovery, offline
  estimates, project quotes, keyframes, ordered references and audio controls.
- Added idempotent creation, resumable receipts, pending-job cancellation
  and protection against duplicate vgenv submissions during batch recovery.

# genflow 0.0.71

- Added local π-H3 1.5 FL2VA and DWD video generation with independent
  `image` and `last_image` inputs and matching two- and four-step adapters.
  Both profiles are available to paired workers with the matching runtime.

# genflow 0.0.70

- The private `mimi-5` speech profile uses the matching local reference,
  seed 20261109, 10 steps and CFG 2. Direct calls and paired devices reject
  conflicting voice controls and missing or altered files. The package
  contains no recordings or model weights.

# genflow 0.0.69

- Check connected and empty input slots, per-route limits and incompatible
  combinations with `gen_model_inputs()`. Catalog choices count repeated roles.
- Keep specific media requirements in portable validation diagnostics, including
  missing input, conflicting roles and the number of images over the limit.

# genflow 0.0.68

- H3 video blocks now use the first visual reference as the scene when
  there is no explicit frame. This works locally and on a paired Worker.
  The model picker, validation and prepared inputs follow the same rule.

# genflow 0.0.67

- Pair a Worker account, select a device and model, submit local speech and media tasks, manage approvals and collect results from R.

# genflow 0.0.66

- List ready local image and video profiles with `gen_native_media()`. Hosts
  may select CUDA, Vulkan, Metal or CPU on a compatible sd-cli build.
- Validate local media definitions routed to a personal worker against the
  same model rules as the corresponding native profile. Direct generators
  still require the actual local model ID.

# genflow 0.0.65

- Keep the Shiny manager connected while the provider selector initializes
  or a previously selected provider is removed.
- Let administrator interfaces save selected built-in provider keys directly
  with the same lock and revision checks used for encrypted imports.

# genflow 0.0.64

- Transfer selected provider keys with password-protected `.gfcred` files.
  The local manager and R API support preview, explicit replacement and
  revision checks. Ordinary agent and configuration exports still omit secrets.
- Building the sodium dependency on Linux requires libsodium development
  headers (on Ubuntu, install `libsodium-dev`).

# genflow 0.0.63

- Generate and edit images locally with FLUX 3 Image Klein Q8 and
  stable-diffusion.cpp on Vulkan. Choose dimensions, steps and seed, and
  pass up to ten reference images through the image block or `gen_img()`.

# genflow 0.0.62

- Show H3 generation presets and exact dimensions per aspect ratio. Default to
  768p, 16:9 and a five-second request. Use the published 480p canvas on Pika.
  Remove the 720p crop from H3 generation. Select 720p during final rendering.

# genflow 0.0.61

- Local MiniMax H3, Pika H3 Flex and HyperFlow H3 Flash accept 2–15 seconds
  and add 720p and 768p. The model routes and block controls expose these
  limits. H3 results include the native canvas and frame count before trimming.

# genflow 0.0.60

- Synthesize multi-speaker dialogue locally with Fish Audio Drama 3 GGUFs for audio.cpp via `gen_tts()`. The native catalog checks the GGUF family and exposes the matching model controls.

- Generate local Ref2VA video with Pika H3 Flex (six steps) or HyperFlow H3
  Flash (experimental three-step mode and four, six or eight steps). The installer, diagnostics, catalog and
  block configuration recognize each profile and its required weights.

# genflow 0.0.59

- Optionally normalize the final stereo mix for narration in `video.render`.
- Keep the initial silence of delayed audio after speed changes, including
  clips trimmed from the same voice recording and scene-level tracks.
- Forward the reviewed OpenAI image quality, complexity and raster options for generation and reference edits. Validate GPT Image 2 dimensions before any request and preserve their exact aspect ratio.
- Share the configured deadline across local video operations, report process timeouts and failures separately and keep provider upload limits off local output files.
- Animate still image layers in timed scenes with optional zoom and pan presets.

# genflow 0.0.58

- Generate silent MP4 clips with MiniMax H3 Ref2VA on local Vulkan devices.
  Use the scene image followed by up to eight additional pictures in prompt order.
  Decode HunyuanVideo 1.5 continuously to avoid periodic horizontal bands.

# genflow 0.0.57

- Add opt-in FastWan 2.2 5B and HunyuanVideo 1.5 I2V 480p CFG Distilled
  profiles to local Vulkan video. Validate each profile's inputs, sampling
  controls and frame rate. Keep Wan 2.2 Q8_0 as the default.

# genflow 0.0.56

- Run Wan 2.2 TI2V 5B locally through `gen_video(service = "local-native")`
  with stable-diffusion.cpp and Vulkan. Accept text and an optional initial
  image, expose the native model in catalogs and diagnostics, and validate
  decoded frames before publishing the MP4.

# genflow 0.0.55

- Translate provider tasks, methods, modalities and OpenAPI schemas into
  capability tags during discovery. Keep declared features separate from
  executable operations, including decision models, media and Hub tasks.
- Preserve evidence from each endpoint when a provider lists the same ID
  multiple times. Read older catalogs without requiring network access.

# genflow 0.0.54

- Share model records, capability tags and pending capabilities across built-in,
  local and custom services. Preserve request IDs and combine multiple endpoints.
- Read declared modalities and model features during catalog updates. Tag
  managed native models and server defaults even without a catalog refresh.
- Expose the same decisions to model choices, model inspection and legacy
  vision filters. Preserve the default six columns of `gen_models()`.

# genflow 0.0.53

- Resolve OpenAI model and snapshot IDs to tagged capabilities. Existing
  catalogs gain image-input, transcription and synthesis decisions offline.
- Select Responses for Responses-only models and omit unsupported sampling
  controls for GPT-6, including GPT-6.2 Sol and Astra.

# genflow 0.0.52

- Add Gemini and OpenRouter file transcription to `gen_stt()`, model discovery,
  capability checks, call validation and cache signatures. Keep streaming and
  batch-only endpoints out of synchronous file choices.

# genflow 0.0.44

- Expose 3D reconstruction to the shared Studio model selector and agent library, with model-specific resolution and rigging controls.

# genflow 0.0.43

- Add `gen_3d()` for local TRELLIS and textured Meshy 7.1 or Hunyuan3D 3.1 Pro jobs on fal. The model block accepts named views, publishes self-contained GLBs and retains API receipts. Meshy can optionally return a humanoid rig.
- Preserve approved appearance references when compiling a staged shot for an image-to-video model.

# genflow 0.0.42

- Generate textured GLBs from a single image with the standalone Vulkan trellis.cpp runtime and local TRELLIS.2 GGUF weights. Image-to-model blocks can select a view from a character sheet with a pixel crop.

# genflow 0.0.41

- Add reusable GLB models and editable, timed 3D stages with typed frame, video and depth outputs. Storyboard shots share model assets and connect camera guides to supported generation inputs.
- Add a structured direction prompt, local ComfyUI image-to-model submission and portable model references.

# genflow 0.0.40

- Replace the audiovisual storyboard with version 2. English authoring fields cover stable links to literary elements, screen presence, character scale, continuity, shots, sound and timed performances.
- Add offline direction, shot planning, review and repair contracts for screenplay adaptations. Structured prompts include the corresponding schema and a worked example. Generated reference images can feed multiple shots and linked scene workflows.

# genflow 0.0.39

- Separate screenplay analysis and development contracts. A review identifies the base screenplay and development applies validated edits by scene and element ID.

# genflow 0.0.38

- Studio definitions and compact graphs share a 10,000-node limit.
- Screenplay analysis and development offer editorial presets for scene clarity, continuity and character intent, alongside optional author guidance.

# genflow 0.0.37

- Added extraction, scoped editorial reviews and revisions of screenplays as JSON-producing content pieces.

- Added the Genflow Screenplay v1 literary format, an offline authoring prompt,
  and validation of cast references, stable IDs and source line ranges.

# genflow 0.0.36

- Added timed, multi-speaker subtitle tracks and an optional subtitle input on version 2 of the scene block.

# genflow 0.0.35

- Music and sound-effect blocks can run ACE-Step 1.5 Turbo, Stable Audio 3
  Medium, YuE2-3B and MOSS-SoundEffect v2.0 locally through audio.cpp.

# genflow 0.0.34

- `gen_compile_storyboard()` converts a versioned cast, shot list, camera and
  performance directions, timed dialogue, music and effects into a workflow.
  `gen_storyboard_schema()` provides the JSON Schema for authors and LLMs.
  `gen_storyboard_source()` exports the source again with editorial adjustments
  and content hashes. Validation and materialization accept the same document.

# genflow 0.0.32

- Added model discovery by operation and input role, multimodal text attachments, and Gemini and OpenRouter media adapters.

# genflow 0.0.25

- Fixed-purpose `content` pieces use one active origin (inline, asset or AI).
  Inline AI configuration reuses generator and service/model contracts; explicit
  primary parts and typed additions replace hidden prompt interpolation.
- `text.join@2` combines ordered text, files and lists. `list@1` combines items
  and lists. `judge@2`, `vote@2` and `select@2` consume collections directly;
  ballot ports distinguish registered votes from arbitrary JSON.
- `gen_txt(add_img)` accepts ordered image references with verified MIME types.
  Unsupported adapters reject images before inference, without silent discards.
- Removed retired workflow conversion and historical function contracts. Each
  block has one supported contract; explicit incompatible versions are rejected.
  Omitted versions select the current contract and are pinned during preparation.

# genflow 0.0.24

- Portable workflow validation, extraction and materialization accept an explicit
  `purpose = "authoring"`. Structural errors remain blocking; incomplete
  configuration is returned as `requirements`, with `ready = FALSE`. Execution
  remains strict by default.
- Generator and judge nodes can persist canonical `agent_drafts` (agent bodies
  and optional prompts), mutually exclusive with saved agent references. Their
  operations define known port types; proposals must be saved as agent versions
  before execution. Reference discovery/remapping includes draft prompt references.

# genflow 0.0.23

- `gen_extract_structure()` extracts exactly the selected pieces into an ordinary
  reusable workflow, declaring typed boundary inputs and outputs and retaining
  only the required resources and media references. It does not execute nodes.
- `gen_definition_references()` and `gen_remap_definition()` centralize portable
  reference discovery and remapping for validation, extraction and materialization.
- Development-format change: `subworkflow` and `foreach` now author a stable
  `workflow_id`, also used as the workflow resource key in portable bundles.
  Applications resolve publications and freeze their execution plans; the
  library validates the supplied documents offline. No parallel legacy contract.

# genflow 0.0.22

- VoxCPM2 accepts voice descriptions through `instructions`, with automatic
  native prefix encoding and validation of the complete input length.
- Native voice controls use an installed JSON capability schema; registered
  service/model schemas can customize descriptions, choices and defaults.

# genflow 0.0.21

- `gen_tts@4` defaults to reference consent and marking responsibility enabled,
  with the spoken disclaimer disabled. Explicit choices and v2/v3 workflow
  behavior are preserved.
- Document that the native VoxCPM2 adapter uses reference audio rather than a
  named preset-voice catalog.

# genflow 0.0.20

- `gen_block_configuration()` exposes an offline projection of block contracts,
  pinned service/model schemas and adapter restrictions for editable forms.
  Existing snapshots and explicit invalid values are preserved.
- Share adapter argument restrictions and provider defaults between form
  projection and validation; keep connected inputs pending where appropriate.
- Validation diagnostics retain the actual block contract version, including
  direct calls and portable agent definitions.

# genflow 0.0.19

- `gen_load_credentials()` lets server processes reload registered credential assignments through the public API, without exposing values or changing unrelated environment variables.
- Compatible provider catalogs accept minimal model responses containing only an identifier column.

# genflow 0.0.18

- Expose ordinary R APIs for credentials, full model catalogs, favorites and
  native model files/download jobs. The Shiny manager consumes these APIs;
  existing provider and local-runtime APIs remain the shared source of truth.
- Imports recheck detected credential sources before writing. Favorite writes
  use atomic replacement; native removal protects saved references in the
  library, including unreadable-state failures. Public download status retains
  completion semantics and returns safe diagnostics instead of raw stderr.
- Consolidate catalog reading and remove duplicated Shiny storage/formatting
  helpers. Existing files and storage locations remain compatible. See
  `inst/doc/management-api.md` for API ownership and session semantics.

# genflow 0.0.16

- `gen_img()` uses contract v2 and accepts optional ordered `add_img` references
  in direct, agent and batch calls. OpenAI GPT Image edits and FAL FLUX.2 edit
  have documented mappings and limits; unsupported models fail before inference.
  Contract v1 remains readable. Provider overrides cannot replace canonical
  prompts, references or output counts in the current runtime.
- All image adapters share bounded URL/base64/data URI/byte/ZIP handling and
  FFmpeg decoding. PNG, JPEG and WebP retain their real format and dimensions.
  Invalid media and multiple outputs are errors, with recoverable receipts.
- `gen_img_recover()` retries only download, validation and publication. Completed
  inference survives output/storage failures; automatic batch recovery never
  submits those image calls again. FFmpeg and ffprobe are required for images.

# genflow 0.0.15

- Added the versioned diagnostic schema and pt-BR catalog, exported through
  `gen_error_catalog()`, `gen_error_message()`, `gen_diagnostic()` and
  `gen_error_summary()`. Schema errors carry rule parameters and original
  document paths, node labels and field titles; nested causes survive adapters.
- Generator, voting and validation boundaries share structured conditions and
  results. Provider failures preserve execution outcome independently of their
  translated message, optional HTTP status and a redacted log reference.
  Batch summaries retain diagnostics alongside compatible error strings.
- Unknown exceptions have safe public explanations. Persistence failures retain
  generated content and successful inference; translating errors does not change
  retry policy. See `inst/doc/diagnostics.md` for extension and compatibility rules.

# genflow 0.0.13

- Compare JSON objects and schemas by exact values and property names, with
  object ordering ignored. Call/port validators reject missing contract IDs.
- Preserve invalid explicit counts, prepare static graph metadata once, and
  separate incomplete root diagnostics from envelope/dependency failures.
- Export `gen_validate_agent_definition()` so consumers reuse agent preparation.
  Runtime-owned agent parameters use `x-owner`, independently of form visibility.
- Include shared portable examples for contract parity tests and verify pinned
  contract versions independently.

# genflow 0.0.12

- `gen_validate_structure()` now accepts complete `genflow-studio-definition` v1
  bundles and self-contained Studio workflow bodies using the existing contract
  and typed graph engine. It validates all resources offline, reports original
  document paths and returns a prepared copy plus resource dependency order.
- Added cross-resource checks for agent arguments, prompts, candidate schemas,
  subworkflow interfaces and asset manifests. Preserved v1 empty-object and
  plural-agent-reference compatibility without modifying stored documents.
- Added an R-side `check_capabilities` policy for isolated fixture validation;
  serialized documents cannot change this policy. No contracts or defaults changed.

# genflow 0.0.11

- Added versioned block contracts with shared defaults, typed connections and
  presentation metadata, exposed through `gen_block_contracts()`.
- Added offline `gen_validate_call()`, `gen_validate_structure()`,
  `gen_block_ports()`, `gen_check_schema()` and `gen_validate_schema()`. Validation
  accumulates independent errors and never executes the described operations.
- Generator and voting entry points now validate with the same contracts before
  provider or file work. Omitted arguments receive defaults; invalid explicit
  types/ranges and unknown arguments raise structured `genflow_validation_error`
  conditions. Silent scalar/list and numeric-string coercions are removed.
- Portable workflows pin contract versions, validate nested definitions and
  preserve connected values as pending until execution. See
  `inst/doc/block-contracts.md` for the bounded schema vocabulary and limits.

# genflow 0.0.10

- Added an explicit OpenAI `max_output_tokens` cap for direct, agent, and batch
  text calls, including reasoning tokens. Chat Completions uses
  `max_completion_tokens`; Responses uses `max_output_tokens`. Unsupported
  providers reject the parameter before inference.

# genflow 0.0.9

- Unified direct/agent/batch request preparation, complete-field overrides,
  and byte-sensitive batch input identity. PSOCK workers receive a frozen
  provider/local configuration, including custom option paths.
- Consolidated ten OpenAI-compatible providers and their catalogs around a
  shared registry; exposed `gen_capabilities()`. Shiny UI is constructed only
  when launched, while its public entrypoints remain available.
- Added typed internal text responses, normalized result/error/persistence
  fields, provider usage and request metadata, bounded text retries, and
  explicit refusal/truncation handling. Literal error-like generated text is
  no longer treated as transport failure.
- All generated artifacts use unique contained paths and staged publication.
  Inference success survives a storage failure without reporting overall
  success or automatically repeating paid work. Image/TTS support temporary
  output via `persist = FALSE`.
- Fixed vector voting, failed-response and candidate filtering; added quorum,
  explicit tie policies and structured decisions. The default tie policy now
  returns no winner; `ties = "first"` explicitly restores legacy tie selection.
- Saved/exported configurations reject executable values and credential
  fields. Provider registry edits lock the full read/modify/write transaction;
  failed exports preserve existing archives.
- Corrected Hugging Face chat/STT routes and catalog executability; omitted
  unsupported OpenAI sampling parameters. Removed legacy `*_dir_mkt` behavior.

## Changes carried forward from 0.0.8.9000

- Persistent STT run folders now identify their service, model, creation time,
  and a short code. Each completed chunk publishes a readable
  `part_NNNN.txt`; the structured resume envelope is retained as the hidden
  `.part_NNNN.checkpoint.rds`, and legacy opaque runs remain resumable.
- Simplified STT chunking to one explicit rule: when
  `chunk_segment_seconds` is set, Genflow prepares the audio and splits it into
  contiguous chunks of that duration. There is no overlap, adaptive byte-size
  planner, or implicit model-duration policy. Without that argument, the
  recording is sent as one model input.
- Removed the auxiliary Python/Pyannote/TitaNet speaker paths and all
  cross-chunk voice linking. Multi-chunk results retain model-provided labels
  under honest `C01:S01`, `C02:S01`, ... namespaces, rebase timestamps, and
  concatenate text in source order without boundary deduplication. The merge
  signature is now `sequential-chunks-v1`.
- MOSS Diarize now defaults its CrispASR KV cache to `q8_0` when
  `native_kv_quant` is `NULL`, reports the source as `model-default`, and still
  gives priority to explicit `f16`, `q8_0`, or `q4_0`. The new implicit default
  changes the STT signature/checkpoint key; explicit `f16` preserves the former
  policy.

# genflow 0.0.8
# genflow 0.0.7

- Added semantic `chunk_format = "auto"`, `"wav"`, or `"mp3"` selection.
  CrispASR can now receive compact native MP3 chunks; moss-transcribe.cpp
  rejects MP3 early because its CLI requires WAV.
- Added operational `checkpoint_retention = "results"` cleanup, which removes
  only safe Genflow-owned prepared/chunk audio after a successful result while
  retaining manifests and per-part transcript checkpoints. Its structured
  `checkpoint_media_cleanup_complete` result prevents downstream retention
  markers from treating partial cleanup as complete.

# genflow 0.0.6

- `gen_stt()` now owns large-audio preparation, chunk planning, overlap,
  checkpoint resume, retry, deduplication, and conservative speaker-label
  reconciliation.
- Added persistent checkpoint locking, validation, adaptive size reduction,
  safe per-recording retention, and a model-aware 60-minute MOSS Diarize
  policy.
- Added `gen_stt_signature()` so downstream caches can track the effective
  endpoint, native runtime, model, executable, and semantic STT configuration
  without storing credentials.
- Added the compact `output = "transcript"` projection while preserving common
  status, service, model, elapsed-time, and saved-artifact fields.
- Native executable paths remain independently configurable for CrispASR and
  moss-transcribe.cpp.
