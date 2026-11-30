test_that("native sound authoring and validation use each model's actual inputs", {
  root <- withr::local_tempdir()
  withr::local_envvar(c(GENFLOW_AUDIOCPP_MODELS_DIR = root))
  choices <- function(op, roles = character()) {
    df <- gen_model_choices("local-native", op, inputs = roles, directory = root)
    df$model[df$compatible]
  }
  expect_setequal(choices("audio.music"), c("acestep-v15-turbo", "yue2-3b", "stable-audio-3-medium"))
  expect_setequal(choices("audio.music", "lyrics"), c("acestep-v15-turbo", "yue2-3b"))
  expect_setequal(choices("audio.sfx"), c("stable-audio-3-medium", "moss-soundeffect-v2.0"))
  validate <- function(op, ...) gen_validate_call(op, c(list(prompt = "forest", service = "local-native"), list(...)))
  expect_identical(validate("gen_music")$args$model, "acestep-v15-turbo")
  expect_identical(validate("gen_sfx")$args$model, "moss-soundeffect-v2.0")
  expect_false(validate("gen_music", model = "moss-soundeffect-v2.0")$valid)
  expect_false(validate("gen_sfx", model = "../arbitrary.gguf")$valid)
  expect_false(validate("gen_music", model = "stable-audio-3-medium", duration_seconds = 381)$valid)
  expect_false(validate("gen_music", model = "stable-audio-3-medium", instrumental = FALSE, lyrics = "Olá")$valid)
  expect_false(validate("gen_sfx", loop = TRUE)$valid)
  expect_false(validate("gen_sfx", prompt_influence = 0.9)$valid)
  expect_false(validate("gen_sfx", base_url = "http://localhost:8000")$valid)
  expect_true(gen_validate_agent_definition(list(operation = "audio.music", service = "local-native",
    model = "yue2-3b", parameters = list(instrumental = FALSE)))$valid)
  expect_equal(gen_sfx("forest", service = "local-native", persist = FALSE)$error$code, "sound_native_model_missing")
})

test_that("native sound routes execute once and can recover the original WAV", {
  skip_on_os("windows")
  skip_if(!all(nzchar(Sys.which(c("ffmpeg", "ffprobe", "Rscript")))))
  root <- withr::local_tempdir()
  bin <- file.path(root, "audiocpp_cli")
  log <- file.path(root, "calls.jsonl")
  wav <- file.path(root, "tone.wav")
  processx::run("ffmpeg", c("-v", "error", "-f", "lavfi", "-i", "sine=frequency=400:duration=0.2", wav))
  writeLines(c("#!/usr/bin/env Rscript",
    "args <- commandArgs(TRUE)",
    "cat(jsonlite::toJSON(args), '\\n', file=Sys.getenv('TEST_AUDIOCPP_LOG'), append=TRUE)",
    "mode <- Sys.getenv('TEST_AUDIOCPP_MODE')",
    "if (mode == 'timeout') Sys.sleep(5)",
    "if (mode == 'fail') quit(status=7L)",
    "out <- args[match('--out', args) + 1L]",
    "if (mode == 'invalid') writeLines('invalid', out) else invisible(file.copy(Sys.getenv('TEST_AUDIOCPP_WAV'), out))"), bin)
  Sys.chmod(bin, "0755")
  withr::local_envvar(c(GENFLOW_AUDIOCPP_BIN = bin, GENFLOW_AUDIOCPP_MODELS_DIR = root,
    GENFLOW_AUDIOCPP_BACKEND = "vulkan", TEST_AUDIOCPP_WAV = wav, TEST_AUDIOCPP_LOG = log, TEST_AUDIOCPP_MODE = ""))
  specs <- genflow:::.gen_native_sound
  for (spec in specs) {
    files <- file.path(root, spec$folder, spec$files)
    for (f in files) { dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE); writeBin(charToRaw("fixture"), f) }
  }
  expect_setequal(genflow:::.gen_native_sound_catalog(TRUE)$model, names(specs))
  prompt <- "Soft strings, rustling leaves & a bird"
  lyrics <- "[Verse]\nBom dia, meu amigo"
  args <- function() jsonlite::fromJSON(tail(readLines(log), 1))
  after <- function(flag) { x <- args(); x[match(flag, x) + 1L] }
  for (id in names(specs)) {
    spec <- specs[[id]]
    fx <- spec$type == "SFX"
    result <- if (fx) gen_sfx(prompt, service = "local-native", model = id, persist = FALSE) else
      gen_music(prompt, service = "local-native", model = id, instrumental = !spec$lyrics,
        lyrics = if (spec$lyrics) lyrics, duration_seconds = 3, seed = 42L, format = "opus", persist = FALSE)
    expect_identical(result$status_api, "SUCCESS", info = result$status_msg)
    expect_identical(result$audio$format, if (fx) "mp3" else "opus")
    expect_identical(after("--family"), spec$family)
    expect_identical(after("--backend"), "vulkan")
    if (fx) expect_true("duration_sec=10" %in% args()) else expect_identical(after("--seed"), "42")
    if (spec$lyrics) expect_identical(after("--lyrics"), lyrics)
    if (spec$family == "yue2") {
      expect_true(all(c(paste0("style=", prompt), "semantic_min_tokens=75", "semantic_max_tokens=75") %in% args()))
      expect_false("--text" %in% args())
    } else expect_identical(after("--text"), prompt)
    unlink(result$response_value)
  }
  agent <- structure(list(type = "SFX", service = "local-native", model = "stable-audio-3-medium",
    context = prompt, format = "wav", duration_seconds = 0.5), class = "genflow_agent")
  effect <- gen_sfx(agent, persist = FALSE)
  expect_identical(effect$audio$format, "wav")
  expect_identical(after("--duration-seconds"), "0.5")
  unlink(effect$response_value)
  expect_length(readLines(log), 5L)
  batch <- gen_batch_agent(agent, qty = 1, workers = 1, persist = FALSE, verbose = FALSE, always_fix_errors = FALSE)
  expect_identical(batch[[1L]]$status_api, "SUCCESS")
  unlink(batch[[1L]]$response_value)
  # A regular file obstructs the requested publication directory.
  broken <- gen_music(prompt, service = "local-native", directory = wav, format = "flac", persist = TRUE)
  expect_identical(broken$inference_status, "SUCCESS")
  expect_identical(broken$status_api, "ERROR")
  expect_null(broken$audio_receipt$base_url)
  expect_identical(broken$audio_receipt$source$kind, "base64")
  Sys.setenv(TEST_AUDIOCPP_MODE = "fail")
  recovered <- gen_audio_recover(broken, directory = root, persist = TRUE)
  expect_identical(recovered$status_api, "SUCCESS", info = recovered$status_msg)
  expect_identical(recovered$audio$format, "flac")
  expect_length(readLines(log), 7L)
  expect_identical(gen_sfx("rain", service = "local-native", persist = FALSE)$error$code, "sound_native_failed")
  Sys.setenv(TEST_AUDIOCPP_MODE = "invalid")
  expect_identical(gen_sfx("rain", service = "local-native", format = "wav", persist = FALSE)$status_api, "ERROR")
  Sys.setenv(TEST_AUDIOCPP_MODE = "timeout")
  timeout <- gen_sfx("rain", service = "local-native", timeout_api = 0.4, persist = FALSE)
  expect_identical(timeout$error$code, "sound_deadline")
  unlink(broken$response_value)
})
