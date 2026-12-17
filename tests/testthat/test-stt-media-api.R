test_that("Gemini and OpenRouter expose file STT defaults and reject other operations", {
  withr::local_options(list(genflow.models_dir = withr::local_tempdir()))
  for (service in c("gemini", "openrouter")) {
    expect_true(gen_capabilities(service)$modalities[["stt"]])
    active <- gen_validate_call("gen_stt", list(service = service), bound = "audio")
    expect_true(active$valid)
    expect_identical(active$args$model, .stt_default_model(service))
    expect_identical(gen_stt_signature(service), gen_stt_signature(service, active$args$model))
    expect_false(gen_validate_call("gen_stt", list(service = service, prompt = "X"), bound = "audio")$valid)
    choices <- gen_model_choices(service, "audio.transcribe", "audio")
    expect_true(active$args$model %in% choices$model[choices$compatible & !choices$needs_inputs])
  }
  for (id in c("gemini-transcribe-live-1", "gemini-3.5-transcribe-live", "gemini-3.8-flash-tts", "gemini-3.5-flash")) {
    expect_false(gen_validate_call("gen_stt", list(service = "gemini", model = id), bound = "audio")$valid)
  }
  expect_false(gen_validate_call("gen_stt", list(service = "openrouter", model = "vendor/unknown"), bound = "audio")$valid)
})

test_that("Gemini catalog separates synchronous transcription from bidirectional streaming", {
  dir <- withr::local_tempdir()
  withr::local_envvar(c(GOOGLE_API_KEY = "catalog-key"))
  model <- function(name, method) list(name = paste0("models/", name), supportedGenerationMethods = list(method))
  testthat::local_mocked_bindings(
    GET = function(...) list(),
    status_code = function(...) 200L,
    content = function(...) list(models = list(
      model("gemini-transcribe-1", "generateContent"),
      model("gemini-3.5-transcribe", "generateContent"),
      model("gemini-transcribe-live-1", "bidiGenerateContent"),
      model("gemini-3.5-flash", "generateContent")
    )), .package = "httr"
  )
  .update_models_gemini(dir, FALSE)
  choices <- gen_model_choices("gemini", "audio.transcribe", "audio", dir)
  expect_setequal(choices$model[choices$compatible], c("gemini-transcribe-1", "gemini-3.5-transcribe"))
  expect_true(all(choices$type[choices$compatible] == "STT"))
  expect_false(gen_model_match("gemini", "gemini-transcribe-1", "text.generate", directory = dir)$compatible)
})

test_that("OpenRouter discovers STT separately and never submits to a batch-only route", {
  dir <- withr::local_tempdir()
  withr::local_options(list(genflow.models_dir = dir))
  urls <- character()
  row <- function(id, path) list(id = id, endpoints = list(path),
    architecture = list(input_modalities = list("audio"), output_modalities = list("transcription")))
  testthat::local_mocked_bindings(.gen_catalog_get = function(url, service) {
    urls <<- c(urls, url)
    if (endsWith(url, "output_modalities=transcription")) return(list(data = list(
      row("vendor/fresh", "/api/v1/audio/transcriptions"),
      row("openai/whisper-1", "/api/v1/batches"),
      row("vendor/wrong", "/api/v1/audio/speech")
    )))
    list(data = list(list(id = "vendor/other")))
  })
  .update_models_openrouter(dir, FALSE)
  expect_true("https://openrouter.ai/api/v1/models?output_modalities=transcription" %in% urls)
  choices <- gen_model_choices("openrouter", "audio.transcribe", "audio", dir)
  expect_identical(choices$model[choices$compatible], "vendor/fresh")
  valid <- function(id) gen_validate_call("gen_stt", list(service = "openrouter", model = id), bound = "audio")$valid
  expect_true(valid("vendor/fresh"))
  expect_false(valid("openai/whisper-1"))
  expect_false(valid("vendor/wrong"))
})

test_that("file adapters use separate authenticated POSTs, parse speaker turns and timestamps", {
  withr::local_options(list(genflow.models_dir = withr::local_tempdir()))
  withr::local_envvar(c(GOOGLE_API_KEY = NA, GEMINI_API_KEY = "gem-test", OPENROUTER_API_KEY = "or-test"))
  audio <- withr::local_tempfile(fileext = ".mp3")
  writeBin(charToRaw("abc"), audio)
  calls <- list()
  parts <- list(list(thought = TRUE, text = "skip"),
    list(audioTranscription = list(speakerLabel = "1", text = "Bom dia", languageCode = "pt-BR",
      words = list(list(word = "Bom", startOffset = "0.1s", endOffset = "0.3s"),
        list(word = "dia", startOffset = "0.3s", endOffset = "1.2s")))),
    list(text = "Oi", audioTranscription = list(speakerLabel = "2", text = "Oi")))
  testthat::local_mocked_bindings(
    POST = function(url, headers, ..., body, encode) {
      calls[[length(calls) + 1L]] <<- list(url = url, headers = headers$headers, body = body, encode = encode)
      payload <- if (grepl("googleapis", url)) {
        list(candidates = list(list(finishReason = "STOP", content = list(parts = parts))))
      } else list(text = "Olá", segments = list(list(start = 0, end = 1, text = "Olá")))
      list(status = 200L, content = payload)
    }, .package = "httr"
  )
  run <- function(service, ...) gen_stt(audio, service = service, save_txt = FALSE, timestamps = TRUE, ...)
  gem <- run("gemini", language = "pt-BR")
  expect_identical(gem$status_api, "SUCCESS")
  expect_identical(gem$response_value, "Bom dia Oi")
  expect_match(gem$diarized_transcript, "S02")
  expect_equal(gem$metadata$segments[[1L]]$start, 0.1)
  expect_equal(gem$metadata$segments[[1L]]$end, 1.2)
  post <- calls[[1L]]
  expect_identical(post$url, "https://generativelanguage.googleapis.com/v1beta/models/gemini-transcribe-1:generateContent")
  expect_identical(post$headers[["x-goog-api-key"]], "gem-test")
  expect_identical(post$encode, "json")
  expect_identical(post$body$contents[[1]]$parts[[1]]$inlineData, list(mimeType = "audio/mp3", data = "YWJj"))
  expect_equal(post$body$generationConfig$audioTranscriptionConfig,
    list(mode = "VERBATIM", diarization = TRUE, wordTimestamp = TRUE, languageCodes = list("pt-BR")))

  routed <- run("openrouter", model = "google/gemini-3.5-transcribe", language = "pt")
  expect_identical(routed$response_value, "Olá")
  expect_equal(routed$metadata$segments[[1L]]$end, 1)
  expect_length(calls, 2L)
  post <- calls[[2L]]
  expect_identical(post$url, "https://openrouter.ai/api/v1/audio/transcriptions")
  expect_identical(post$headers[["Authorization"]], "Bearer or-test")
  expect_identical(post$body, list(model = "google/gemini-3.5-transcribe",
    input_audio = list(format = "mp3", data = "YWJj"), language = "pt",
    response_format = "verbose_json", timestamp_granularities = list("segment")))
})

test_that("empty and truncated results cannot become successful transcripts", {
  withr::local_options(list(genflow.models_dir = withr::local_tempdir()))
  audio <- withr::local_tempfile(fileext = ".wav")
  writeBin(charToRaw("abc"), audio)
  testthat::local_mocked_bindings(.gen_media_request = function(...) list(
    text = "  ", candidates = list(list(finishReason = "MAX_TOKENS",
      content = list(parts = list(list(text = "private partial")))))))
  for (service in c("gemini", "openrouter")) {
    result <- gen_stt(audio, service = service, save_txt = FALSE)
    expect_identical(result$status_api, "ERROR")
    expect_identical(result$error$code, "provider_response_invalid")
    expect_false(grepl("private partial", result$status_msg))
  }
})
