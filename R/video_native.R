# Runtime paths are host settings. Only the portable model ID goes into a job.
.gen_native_video_profiles <- local({
  wan <- c("--t5xxl" = "umt5-xxl-encoder-Q8_0.gguf", "--vae" = "wan2.2_vae.safetensors")
  # The keys are nominal aspect ratios. Canvas sizes are exact (width, height).
  # https://github.com/Pika-Labs/Pika-H3-Flex/blob/main/src/pika_h3/core/buckets.yaml
  canvases <- function(wide) {
    portrait <- lapply(wide[names(wide) != "1:1"], rev)
    names(portrait) <- sub("^([0-9]+):([0-9]+)$", "\\2:\\1", names(portrait))
    c(wide, portrait)
  }
  full <- canvases(list("16:9" = c(1344L,768L), "4:3" = c(1024L,768L), "1:1" = c(768L,768L),
                        "21:9" = c(1536L,672L), "3:2" = c(1152L,768L), "5:4" = c(960L,768L)))
  small <- canvases(list("16:9" = c(832L,480L), "4:3" = c(640L,480L), "1:1" = c(480L,480L),
                         "21:9" = c(960L,416L), "3:2" = c(704L,480L), "5:4" = c(608L,480L)))
  profiles <- list(
    "wan2.2-ti2v-5b-q8_0" = list(
      name = "Wan 2.2", fps = 24L, steps = 20L, durations = 2:5, resolutions = c("360p", "480p"),
      weights = c("--diffusion-model" = "Wan2.2-TI2V-5B-Q8_0.gguf", wan),
      negative = TRUE, sampling = c("--sampling-method", "euler", "--cfg-scale", "6.0", "--flow-shift", "3.0")),
    "fastwan2.2-ti2v-5b-q6_k" = list(
      name = "FastWan 2.2", fps = 16L, steps = 3L, fixed_steps = TRUE, durations = 2:5, resolutions = c("360p", "480p"),
      weights = c("--diffusion-model" = "FastWan2.2-TI2V-5B-Q6_K.gguf", wan),
      sampling = c("--sampling-method", "lcm", "--cfg-scale", "1", "--sigmas", "1,0.757,0.522,0",
                   "--flash-attn", "off,diffusion=on")),
    "hunyuanvideo1.5-i2v-480p-cfg-q4_k_m" = list(
      name = "HunyuanVideo 1.5", fps = 24L, steps = 50L, durations = 2:5, resolutions = "480p", first_frame = TRUE, continuous = TRUE,
      weights = c("--diffusion-model" = "hunyuanvideo1.5_480p_i2v_cfg_distilled-Q4_K_M.gguf",
                  "--llm" = "Qwen2.5-VL-7B-Instruct.Q4_K_M.gguf",
                  "--t5xxl" = "byt5_small_glyphxl_fp16.safetensors",
                  "--vae" = "hunyuanvideo15_vae_fp16.safetensors"),
      sampling = c("--sampling-method", "euler", "--cfg-scale", "1", "--flow-shift", "5")),
    "minimax-h3-ref2va-pruned-q4_k_m" = list(
      name = "MiniMax H3 Ref2VA", fps = 24L, steps = 20L, durations = 4:15,
      canvases = list("768p" = full), default_duration = 5L,
      references = 9L, continuous = TRUE,
      weights = c("--diffusion-model" = "minimax_h3_ref2va_pruned-Q4_K_M.gguf",
                  "--llm" = "Qwen3-VL-4B-Instruct-Q4_K_M.gguf",
                  "--llm_vision" = "mmproj-F16.gguf",
                  "--embeddings-connectors" = "mmh3-4b-ClipProj-v3.1.safetensors",
                  "--vae" = "minimax_h3_video_vae_fp16.safetensors",
                  "--audio-vae" = "minimax_h3_audio_vae_fp32.safetensors"),
      sampling = c("--sampling-method", "euler", "--cfg-scale", "1", "--rng", "cpu", "--mmap"))
  )
  h3 <- profiles[["minimax-h3-ref2va-pruned-q4_k_m"]]
  h3$steps <- 6L
  flash <- h3
  flash$name <- "HyperFlow H3 Flash Ref2VA"
  flash$durations <- 5:15
  flash$weights[["--diffusion-model"]] <- "minimax_h3_ref2va_hyperflow_flash_14b-Q4_K_M.gguf"
  # The sigma schedule determines the effective number of steps in sd-cli.
  # Experimental three-step Euler schedule: every second point of the
  # six-step preset, including its two endpoints. sd-cli has no named preset
  # for three steps and the explicit schedule overrides --steps.
  flash$sigmas <- c(
    "3" = "1.0,0.914642572,0.385223746,0.0",
    "4" = "hyperflow-h3-flash-4", "6" = "hyperflow-h3-flash-6",
    "8" = "hyperflow-h3-flash-8")
  flash$step_choices <- as.integer(names(flash$sigmas))
  profiles[["hyperflow-h3-flash-ref2va-q4_k_m"]] <- flash
  flex <- h3
  flex$name <- "Pika H3 Flex Ref2VA"
  flex$durations <- 5:15
  flex$canvases[["480p"]] <- small
  flex$step_choices <- 6L
  flex$lora <- "pika_h3_flex_ref2va_v1_bf16.safetensors"
  flex$sampling <- c("--sampling-method", "lcm", "--cfg-scale", "1", "--rng", "cpu", "--mmap",
                     "--lora-apply-mode", "forward", "--sigmas", "1.0,0.972973,0.923077,0.8,0.571429,0.333333,0.0")
  profiles[["pika-h3-flex-ref2va-q4_k_m"]] <- flex
  pi <- h3
  pi$references <- NULL
  pi$weights[["--diffusion-model"]] <- "minimax_h3_fl2va_pruned-Q4_K_M.gguf"
  pi$steps <- 2L
  pi$step_choices <- c(2L, 4L)
  pi$durations <- 2:15
  small[["16:9"]] <- c(864L, 480L)
  small[["9:16"]] <- c(480L, 864L)
  pi$canvases <- list("480p" = small, "768p" = full)
  pi$dwd <- FALSE
  pi$name <- "π-H3 1.5 FL2VA"
  profiles[["pi-h3-1.5-fl2va-q4_k_m"]] <- pi
  pi$dwd <- TRUE
  pi$name <- "π-H3 1.5 DWD FL2VA"
  profiles[["pi-h3-1.5-dwd-fl2va-q4_k_m"]] <- pi
  lapply(profiles, function(p) {
    if (!is.null(p$canvases)) {
      p$resolutions <- names(p$canvases)
      p$aspect_ratios <- names(p$canvases[[1L]])
      # Accept previously saved low-resolution previews without promoting
      # them to the list of recommended model outputs.
      if (is.null(p$dwd)) p$previews <- setdiff(c("360p", "480p"), p$resolutions)
    }
    p
  })
})

# H3 consumes a single ordered sequence of pictures. At the piece boundary
# the first reference can supply the scene, including on a paired machine.
# Direct gen_video() calls still use the explicit image / add_img contract.
.gen_video_reference_limit <- function(service, model) {
  if (!identical(service, "local-native") || !.gen_scalar(model)) return(NULL)
  profile <- .gen_media_profile(service, model, "gen_video")
  .gen_native_video_profiles[[profile]]$references
}

# Resolve the model's nominal tiers to the actual pixel grid for this ratio.
# API clients can read the entire table from gen_model_routes() without a UI.
.gen_h3_controls <- function(schema, profile, args) {
  ratio <- if (.gen_scalar(args$aspect_ratio) && args$aspect_ratio %in% profile$aspect_ratios)
    args$aspect_ratio else "16:9"
  labels <- lapply(profile$resolutions, function(tier) {
    size <- profile$canvases[[tier]][[ratio]]
    sprintf("%s · %d × %d", tier, size[1L], size[2L])
  })
  names(labels) <- profile$resolutions
  preview <- .gen_scalar(args$resolution) && args$resolution %in% profile$previews
  if (preview) labels[[args$resolution]] <- paste(args$resolution, "· prévia antiga")
  props <- schema$properties
  props$image[["x-ui"]]$first_reference_as_scene <- !is.null(profile$references)
  props$resolution[["x-ui"]]$enum_labels <- labels
  props$resolution$default <- profile$resolutions[[1L]]
  props$resolution$description <- paste(
    "Dimensões geradas diretamente pelo modelo para a proporção escolhida.",
    "Para entregar em 1280 × 720, escolha 720p na exportação.")
  if (!preview) props$aspect_ratio$default <- "16:9"
  props$duration_seconds$default <- profile$default_duration
  props$duration_seconds$description <- sprintf(
    "Faixa recomendada de %d a %d segundos. O H3 gera lotes de quadros a 24 fps. O MP4 conserva o quadro inicial e a duração pedida.",
    min(profile$durations), max(profile$durations))
  schema$properties <- props
  schema[["x-ui"]]$help <- paste(
    "O padrão do H3 em 16:9 é 1344 × 768. As proporções são aproximadas na grade de 32 pixels.",
    "Confira a memória disponível e o tempo máximo antes de executar.")
  if (!is.null(profile$dwd)) {
    schema$properties$image$title <- "Quadro inicial"
    schema$properties$steps$description <- "Cada opção usa um adaptador próprio do π-H3 1.5."
    schema$properties$duration_seconds$description <- paste(
      "De 2 a 15 segundos a 24 fps. Ao usar um quadro final, o MP4 preserva os dois extremos do clipe.")
    schema[["x-ui"]]$help <- paste(
      "O π-H3 aceita texto sozinho, quadro inicial, quadro final ou ambos.",
      "Descreva a cena, o movimento e o que deve ficar parado. O vídeo é silencioso.",
      if (profile$dwd) "O DWD é experimental. Produz os pixels no último passo e pode alterar cores e contornos." else "O VAE decodifica o vídeo.")
  }
  schema
}

.gen_native_video_job_profile <- function(model, profile) {
  # Keep pending Studio jobs frozen before native canvases were recorded on
  # their original defaults and sizing rules. Never recreate a 720p crop.
  snapshot <- getOption("genflow.model_routes")
  if (!is.null(profile$canvases) && identical(snapshot$service, "local-native") &&
      identical(snapshot$model, model) && length(snapshot$routes)) {
    limits <- snapshot$routes[[1L]]$limits
    if (is.null(limits$canvases) && "360p" %in% unlist(limits$resolutions)) {
      profile$default_duration <- 2L
      profile$resolutions <- c("360p", "480p", "768p")
      profile$canvases[["480p"]] <- NULL
    }
  }
  profile
}

.gen_native_video_runtime <- function(model) {
  profile <- .gen_native_video_profiles[[model]]
  if (is.null(profile)) return(list(problem = "Modelo de vídeo desconhecido."))
  dir <- path.expand(.genflow_first_env("GENFLOW_SDCPP_MODELS_DIR", file.path(.gen_sdcpp_root(), "models")))
  files <- file.path(dir, profile$weights)
  extra <- profile$lora
  if (!is.null(profile$dwd)) extra <- .gen_pih3_adapter(profile$step_choices, profile$dwd)
  runtime <- .gen_sdcpp_runtime(files, if (length(extra)) file.path(dir, extra), dwd = isTRUE(profile$dwd))
  c(list(profile = profile), runtime)
}

.gen_native_video_catalog <- function(installed_only = FALSE) {
  ids <- names(.gen_native_video_profiles)
  rows <- lapply(ids, function(model) {
    runtime <- .gen_native_video_runtime(model)
    profile <- runtime$profile
    steps <- paste(profile$step_choices %||% profile$steps, collapse = "/")
    info <- runtime$problem %||% paste(
      if (!is.null(profile$dwd)) "texto, quadro inicial e/ou final"
      else if (!is.null(profile$references)) sprintf("1 a %d imagens de referência", profile$references)
      else if (isTRUE(profile$first_frame)) "imagem inicial obrigatória" else "texto ou imagem inicial",
      paste(profile$fps, "fps"), paste(steps, "passos"),
      sprintf("%d–%d s", min(profile$durations), max(profile$durations)),
      paste(profile$resolutions, collapse = "/"), sep = " · ")
    row <- data.frame(service = "local-native", model = model, type = "Video", pricing = "",
      description = paste("stable-diffusion.cpp ·", runtime$backend, "·", info))
    if (installed_only && !is.null(runtime$problem)) row[FALSE, , drop = FALSE] else row
  })
  do.call(rbind, rows)
}

.gen_native_video_size <- function(ratio, resolution, image, profile) {
  if (!is.null(profile$canvases[[resolution]])) {
    size <- profile$canvases[[resolution]][[ratio %||% "16:9"]]
    if (is.null(size)) stop("Unknown native aspect ratio.")
    return(size)
  }
  if (is.null(ratio)) {
    ratio <- if (is.null(image)) 16 / 9 else image$width / image$height
  } else {
    parts <- as.numeric(strsplit(ratio, ":", fixed = TRUE)[[1L]])
    ratio <- parts[1L] / parts[2L]
  }
  edge <- switch(resolution, "360p" = 360L, "480p" = 480L,
                 stop("Unknown native video resolution."))
  ratio <- min(16 / 9, max(9 / 16, ratio))
  size <- edge * c(max(1, ratio), max(1, 1 / ratio))
  as.integer(round(size / 32) * 32)
}

.gen_native_video_generate <- function(a) {
  setup_error <- function(reason) .gen_stop("video_native_setup", params = list(reason = reason),
    stage = "preflight", outcome = "not_started")
  timeout <- function() .gen_stop("video_native_timeout", stage = "inference", outcome = "failed")
  invalid <- function() .gen_stop("video_native_output", stage = "output_validation", outcome = "failed")
  deadline <- Sys.time() + a$timeout_api
  budget <- function() {
    left <- as.numeric(difftime(deadline, Sys.time(), units = "secs"))
    if (left <= 0) timeout()
    left
  }
  runtime <- .gen_native_video_runtime(a$model)
  if (!is.null(runtime$problem)) setup_error(runtime$problem)
  profile <- .gen_native_video_job_profile(a$model, runtime$profile)
  .gen_image_tools()
  files <- normalizePath(runtime$files, mustWork = TRUE)
  bin <- normalizePath(runtime$binary, mustWork = TRUE)
  if (isTRUE(profile$dwd)) {
    # Check the local CLI before loading weights. An older DWD engine exposes
    # only sample(), which discards the joint latent needed for audio.
    ops <- processx::run(bin, c("-M", "dgl", "--list-builtins"), timeout = min(10, budget()),
                         cleanup_tree = TRUE, error_on_status = FALSE)
    if (isTRUE(ops$timeout)) timeout()
    if (ops$status != 0L || !grepl("pi_h3::sample_dwd", ops$stdout, fixed = TRUE))
      setup_error("Atualize o motor de áudio e vídeo do π-H3 DWD com install-wan-vulkan.sh pih3-dwd.")
  }
  work <- tempfile("genflow-video-")
  if (!dir.create(work, mode = "0700")) setup_error("Não foi possível criar a pasta temporária.")
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  image <- if (!is.null(a$image)) .gen_video_probe(a$image, "image", min(30, budget()))
  size <- .gen_native_video_size(a$aspect_ratio, a$resolution %||% profile$resolutions[[1L]], image, profile)
  # H3 takes ordered pictures with independent aspect ratios, including the scene.
  references <- !is.null(profile$references)
  inputs <- NULL
  if (references) {
    extra <- unlist(a$add_img, use.names = FALSE)
    for (path in extra) .gen_video_probe(path, "image", min(30, budget()))
    pictures <- normalizePath(c(a$image, extra), mustWork = TRUE)
    inputs <- as.vector(rbind("--ref-image", pictures))
  } else if (!is.null(image) || !is.null(a$last_image)) {
    first <- file.path(work, "first.png")
    filter <- sprintf(paste0("scale=%d:%d:force_original_aspect_ratio=decrease:flags=lanczos,",
      "pad=%d:%d:(ow-iw)/2:(oh-ih)/2:color=0xc8c4bc,setsar=1,format=rgb24"),
      size[1L], size[2L], size[1L], size[2L])
    prepare <- function(path, out) .gen_video_ffmpeg(c("-i", normalizePath(path), "-map", "0:v:0",
      "-vf", filter, "-frames:v", "1", "-threads", "1", "-update", "1", out), budget)
    if (!is.null(image)) {
      prepare(a$image, first)
      inputs <- c("-i", first)
    }
    if (!is.null(a$last_image)) {
      .gen_video_probe(a$last_image, "image", min(30, budget()))
      prepare(a$last_image, file.path(work, "last.png"))
    }
  }

  fps <- profile$fps
  frames <- 1L + fps * (a$duration_seconds %||% profile$default_duration %||% profile$durations[[1L]])
  # H3 decodes 5 + 17 * k frames. Round up, then trim without changing fps.
  render_frames <- if (!is.null(profile$canvases)) 5L + 17L * ceiling((frames - 5L) / 17L) else frames
  # Temporal tiling introduced horizontal bands every 12 frames on Hunyuan.
  tile <- if (isTRUE(profile$continuous) && render_frames > 73L) "192x192" else "256x256"
  seed <- a$seed %||% 42L
  steps <- a$steps %||% profile$steps
  avi <- file.path(work, "video.avi")
  prompt <- .genflow_prepare_prompt(a$prompt, a$add)
  if (!is.null(profile$lora) || !is.null(profile$dwd)) {
    # Only this profile's fixed adapter may be selected by the native engine.
    if (grepl("<[[:space:]]*lora[[:space:]]*:", prompt, ignore.case = TRUE))
      setup_error("O perfil de vídeo já define o adaptador LoRA.")
    if (!is.null(profile$lora)) prompt <- paste0("<lora:", profile$lora, ":1.0>", prompt)
  }
  engine_env <- NULL
  if (isTRUE(profile$dwd) && startsWith(runtime$backend, "vulkan")) {
    # DWD adds ~1.5 GiB of projections. Smaller submissions and additional
    # CPU offload reduce the risk of a stalled compute queue on RDNA 4.
    runtime$vram <- .genflow_first_env("GENFLOW_SDCPP_MAX_VRAM", "7")
    if (!nzchar(Sys.getenv("GGML_VK_MAX_NODES_PER_SUBMIT"))) {
      engine_env <- c("current", GGML_VK_MAX_NODES_PER_SUBMIT = "4")
    }
  }
  args <- if (!is.null(profile$dwd)) {
    .gen_pih3_args(work, runtime, files, prompt, seed, size, render_frames, steps)
  } else c("-M", "vid_gen", "--backend", runtime$backend,
    as.vector(rbind(names(profile$weights), files)),
    if (!is.null(profile$lora)) c("--lora-model-dir", normalizePath(dirname(runtime$files[[1L]]))),
    inputs, "-p", prompt,
    if (nzchar(a$negative_prompt %||% "")) c("-n", a$negative_prompt),
    profile$sampling,
    if (!is.null(profile$sigmas)) c("--sigmas", profile$sigmas[[as.character(steps)]]),
    "--steps", as.character(steps), "--seed", as.character(as.integer(seed)),
    "-W", as.character(size[1L]), "-H", as.character(size[2L]),
    "--video-frames", as.character(render_frames), "--fps", as.character(fps),
    "--offload-to-cpu", "--max-vram", runtime$vram, if (!isTRUE(profile$continuous)) "--temporal-tiling",
    "--vae-tiling", "--vae-tile-size", tile, "-o", avi)
  run <- processx::run(bin, args, wd = work, env = engine_env, timeout = budget(),
    cleanup_tree = TRUE, error_on_status = FALSE)
  if (isTRUE(run$timeout)) timeout()
  if (run$status != 0L && any(grepl("ErrorDeviceLost|DeviceLostError|device lost on Vulkan",
      c(run$stdout, run$stderr), ignore.case = TRUE))) {
    .gen_stop("video_native_device_lost", stage = "inference", outcome = "failed")
  }
  if (run$status != 0L) .gen_stop("video_native_failed", stage = "inference", outcome = "failed",
    params = list(status = run$status))
  if (!isTRUE(file.size(avi) > 0)) invalid()

  mp4 <- tempfile("genflow-video-", fileext = ".mp4")
  retained <- FALSE
  on.exit(if (!retained) unlink(mp4), add = TRUE)
  # Keep generated audio when the native engine supplies it. Trim both streams
  # together. With an end keyframe we instead compress the whole time interval.
  stretch <- !is.null(a$last_image) && render_frames > frames
  decimal <- function(x) formatC(x, format = "f", digits = 9L, decimal.mark = ".")
  sound <- c(if (stretch) paste0("atempo=", decimal(render_frames / frames)),
             paste0("atrim=duration=", decimal(frames / fps)))
  .gen_video_ffmpeg(c("-xerror", "-i", avi, "-map", "0:v:0", "-map", "0:a:0?", "-map_metadata", "-1",
    if (stretch) c("-vf",
      sprintf("select='eq(n,round(selected_n*%d/%d))',setpts=N/(%d*TB)", render_frames-1L, frames-1L, fps))
    else if (render_frames > frames) c("-vf", paste0("trim=end_frame=", frames)),
    "-af", paste(sound, collapse = ","), "-c:a", "aac", "-b:a", "192k",
    "-c:v", "libx264", "-crf", "16", "-preset", "fast", "-pix_fmt", "yuv420p", "-movflags", "+faststart", mp4), budget)
  meta <- .gen_video_probe(mp4, "video", budget(), local_output = TRUE)
  if (isTRUE(profile$dwd) && !isTRUE(meta$has_audio)) invalid()
  decoded <- processx::run("ffprobe", c("-v", "error", "-select_streams", "v:0", "-count_frames",
    "-show_entries", "stream=nb_read_frames", "-of", "csv=p=0", mp4), timeout = budget(), error_on_status = FALSE)
  if (decoded$status != 0L || nzchar(decoded$stderr) || trimws(decoded$stdout) != as.character(frames) ||
      meta$width != size[1L] || meta$height != size[2L] || abs(meta$duration_seconds - frames / fps) > 0.01) invalid()
  meta <- c(meta, list(frames = frames, fps = fps, seed = seed, steps = steps, backend = runtime$backend))
  if (!is.null(profile$canvases)) meta <- c(meta, list(render_width = size[1L], render_height = size[2L],
                                       render_frames = as.integer(render_frames)))
  result <- .gen_video_publish(mp4, meta, a$directory, a$label, a$persist, a$service, a$model)
  retained <- identical(result$response_value, mp4)
  result
}
