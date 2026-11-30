# The IDs in workflows are independent of host paths. These are the layouts
# published for audio.cpp v0.9.6. YuE2 opens a directory with a separate VAE.
.gen_native_sound <- list(
  "acestep-v15-turbo" = list(family = "ace_step", type = "Music", lyrics = TRUE,
    folder = "ACE-Step1.5-GGUF/turbo", files = "ace-step-1.5-turbo-q8_0.gguf"),
  "stable-audio-3-medium" = list(family = "stable_audio", type = "Music/SFX", lyrics = FALSE,
    folder = "Stable-Audio-3-Medium-GGUF", files = "stable-audio-3-medium-q8_0.gguf"),
  "yue2-3b" = list(family = "yue2", type = "Music", lyrics = TRUE,
    folder = "Yue2-3B-GGUF", files = c("yue2-3b-q8_0.gguf", "yue2-vae-f16.gguf",
      paste0("sidecars/yue2-", c("model-config.json", "generation-config.json", "qwen.tiktoken", "vae-config.json")))),
  "moss-soundeffect-v2.0" = list(family = "moss_soundeffect", type = "SFX", lyrics = FALSE,
    folder = "MOSS-SoundEffect-v2-GGUF", files = "moss-soundeffect-v2-q8_0.gguf")
)

.gen_native_sound_path <- function(spec) {
  root <- Sys.getenv("GENFLOW_AUDIOCPP_MODELS_DIR",
    file.path(Sys.getenv("XDG_CACHE_HOME", "~/.cache"), "genflow", "audio.cpp", "models"))
  folder <- file.path(path.expand(root), spec$folder)
  files <- file.path(folder, spec$files)
  info <- file.info(files)
  if (anyNA(info$size) || any(info$isdir | info$size == 0) || any(file.access(files, 4L) != 0L))
    return(NULL)
  normalizePath(if (length(files) == 1L) files else folder, mustWork = TRUE)
}

.gen_native_sound_catalog <- function(installed_only = FALSE) {
  present <- vapply(.gen_native_sound, function(s) !is.null(.gen_native_sound_path(s)), logical(1))
  rows <- data.frame(service = "local-native", model = names(.gen_native_sound),
    type = vapply(.gen_native_sound, `[[`, "", "type"), pricing = "",
    description = ifelse(present, "audio.cpp · pesos instalados", "audio.cpp · precisa instalar os pesos"),
    row.names = NULL, stringsAsFactors = FALSE)
  if (installed_only) rows[present, , drop = FALSE] else rows
}

.gen_native_sound_routes <- function(model) {
  spec <- .gen_native_sound[[model]]
  if (is.null(spec)) return(list())
  kinds <- tolower(strsplit(spec$type, "/", fixed = TRUE)[[1L]])
  lapply(kinds, function(kind) .gen_route(paste0("audio.", kind),
    if (kind == "music" && spec$lyrics) "lyrics" else character(), "audio", transport = "local-native",
    source = paste0("https://github.com/0xShug0/audio.cpp/blob/v0.9.6/docs/models/", spec$family, ".md")))
}

.gen_native_sound_generate <- function(a, budget) {
  spec <- .gen_native_sound[[a$model]]
  model <- .gen_native_sound_path(spec)
  if (is.null(model)) .gen_stop("sound_native_model_missing", stage = "preflight", params = list(model = a$model))
  bin <- unname(Sys.which(Sys.getenv("GENFLOW_AUDIOCPP_BIN", "audiocpp_cli")))
  if (!nzchar(bin)) .gen_stop("sound_native_runner_missing", stage = "preflight")
  backend <- .genflow_first_env("GENFLOW_AUDIOCPP_BACKEND", "best")
  duration <- a$duration_seconds %||% 10
  seconds <- format(duration, scientific = FALSE, trim = TRUE, decimal.mark = ".")
  tmp <- tempfile("genflow-audiocpp-")
  dir.create(tmp, mode = "0700")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  wav <- file.path(tmp, "generated.wav")
  lyrics <- if (isTRUE(a$instrumental)) "[Instrumental]" else a$lyrics
  generation <- switch(spec$family,
    ace_step = c("--task-route", "text2music", "--text", a$prompt, "--lyrics", lyrics,
      "--request-option", "enable_thinking=false", "--request-option", "use_cot_caption=false",
      "--duration-seconds", seconds),
    stable_audio = c("--text", a$prompt, "--duration-seconds", seconds),
    moss_soundeffect = c("--text", a$prompt, "--request-option", paste0("duration_sec=", seconds)),
    yue2 = {
      # The codec emits 25 frames/s. Both limits matter for short shots, as
      # the upstream minimum otherwise forces at least 200 frames.
      frames <- max(1L, as.integer(round(duration * 25)))
      c("--lyrics", lyrics, "--request-option", paste0("style=", a$prompt), "--request-option", "cot=off",
        "--request-option", paste0("semantic_min_tokens=", frames),
        "--request-option", paste0("semantic_max_tokens=", frames))
    })
  args <- c("--task", "gen", "--family", spec$family, "--model", model, "--backend", backend,
    generation, if (!is.null(a$seed)) c("--seed", as.character(a$seed)), "--out", wav)
  run <- processx::run(bin, args, wd = tmp, timeout = budget(), cleanup_tree = TRUE, error_on_status = FALSE)
  if (isTRUE(run$timeout)) .gen_stop("sound_deadline", stage = "inference", outcome = "failed")
  if (run$status != 0L) .gen_stop("sound_native_failed", stage = "inference", outcome = "failed",
    params = list(model = a$model, status = run$status))
  .gen_sound_file_source(wav)
}

.gen_native_sound_encode <- function(path, format, budget) {
  if (identical(format, "wav")) return(path)
  codec <- switch(format, mp3 = "libmp3lame", opus = "libopus", flac = "flac", aac = "aac")
  if (is.null(codec)) .gen_stop("sound_format_unsupported")
  output <- tempfile("genflow-audio-", fileext = paste0(".", format))
  success <- FALSE
  on.exit(if (!success) unlink(output), add = TRUE)
  run <- processx::run("ffmpeg", c("-nostdin", "-v", "error", "-xerror", "-f", "wav", "-i", path,
    "-map", "0:a:0", "-c:a", codec, output), timeout = budget(), error_on_status = FALSE)
  if (run$status != 0L || !file.exists(output))
    .gen_stop("sound_native_encode", stage = "output_validation", outcome = "succeeded", retryable = TRUE)
  success <- TRUE
  output
}
