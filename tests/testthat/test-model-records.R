test_that("tagged views share records across service boundaries and route kinds", {
  root <- withr::local_tempdir()
  id <- "vendor/many"
  text <- .gen_openrouter_row(list(id = id, canonical_slug = "vendor/exact-123",
    supported_parameters = list("reasoning", "tools"),
    architecture = list(input_modalities = list("text", "image", "audio", "video", "file"),
                        output_modalities = list("text"))), "models")
  image <- .gen_openrouter_row(list(id = id,
    supported_parameters = list(input_references = list(max = 2L))), "images/models")
  stt <- .gen_catalog_row("openrouter", id, "STT", "", list(.gen_stt_route("openrouter", "fixture")))
  .gen_catalog_write(list(text, image, stt), "openrouter", root)
  write.csv(data.frame(service = "llamacpp", model = id, type = "Vision"), file.path(root, "llamacpp.csv"), row.names = FALSE)
  all <- gen_models(directory = root, include_tags = TRUE)
  expect_equal(nrow(all), 2L)
  expect_false(any(all$type == "Vision"))
  expected <- c("text.generate", "vision", "audio.input", "video.input", "pdf", "reasoning",
                "tools", "image.generate", "image.edit", "audio.transcribe")
  r <- gen_capabilities("openrouter", id, directory = root)$model_record
  expect_setequal(r$tags, expected)
  expect_setequal(names(r$tag_sources), expected)
  expect_identical(r$model, id)
  expect_identical(r$canonical_id, "vendor/exact-123")
  expect_identical(all$tags[[match("openrouter", all$service)]], r$tags)
  for (op in c("text.generate", "image.generate", "audio.transcribe")) {
    choice <- gen_model_choices("openrouter", op, directory = root)
    i <- match(id, choice$model)
    expect_identical(choice$capability_tags[[i]], r$tags)
    expect_true(choice$compatible[i])
    expect_identical(choice$needs_inputs[i], op == "audio.transcribe")
  }
  legacy <- gen_model_choices("llama-cpp", "text.generate", "add_img", root)
  expect_identical(legacy$capability_tags[[1]], "text.generate")
  expect_identical(legacy$pending_tags[[1]], "vision")
  expect_true(is.na(legacy$compatible))
  suppressMessages(capture.output(vision <- gen_show_models(type = "vision", directory = root)))
  expect_identical(vision$provider, "openrouter")
})

test_that("local discovery distinguishes positive, negative and missing evidence", {
  root <- withr::local_tempdir()
  .update_models_ollama(root, FALSE, base_url = "http://127.0.0.1:12345",
    fetch_tags = function(url) list(models = data.frame(name = c("plain", "llava", "missing", "embed"))),
    fetch_features = function(base_url, model) {
      if (model == "missing") stop("old server")
      caps <- switch(model, plain = c("completion", "vision", "thinking", "tools"),
                     llava = "completion", embed = "embedding")
      .gen_discovered_features(list(capabilities = caps), "ollama")
    })
  options <- gen_model_choices("ollama", "text.generate", "add_img", root)
  expect_identical(options$compatible, c(TRUE, FALSE, NA, FALSE))
  expect_setequal(options$capability_tags[[1]], c("text.generate", "vision", "reasoning", "tools"))
  expect_identical(options$capability_tags[[4]], "embedding")
  expect_false(gen_capabilities("ollama", "plain", directory = root)$adapter_features[["tools"]])
  expect_false(gen_capabilities("ollama", "llava", directory = root)$adapter_features[["vision"]])
  expect_true(gen_model_match("ollama", "plain", "text.generate", "add_img", directory = root)$compatible)
  expect_identical(gen_capabilities("ollama", "missing", directory = root)$model_support, "partial")

  body <- list(data = list(
    list(id = "plain", architecture = list(input_modalities = list("text","image"), output_modalities = list("text"))),
    list(id = "vision-model", architecture = list(input_modalities = list("text"), output_modalities = list("text")))))
  testthat::local_mocked_bindings(GET = function(...) {
    structure(list(url = "http://localhost/v1/models", headers = list("content-type" = "application/json"), status_code = 200L, content = charToRaw(jsonlite::toJSON(body, auto_unbox = TRUE))),
              class = "response")
  }, .package = "httr")
  .update_models_llamacpp(root, FALSE)
  choices <- gen_model_choices("llama_cpp", "text.generate", "add_img", root)
  expect_identical(choices$compatible, c(TRUE, FALSE))
  expect_identical(choices$capability_tags[[1]], c("text.generate", "vision"))
  expect_false(gen_model_match("llamacpp", "vision-model", "text.generate", "add_img", directory = root)$compatible)
})

test_that("nontext adapters, defaults, custom adapters and route limits stay separate", {
  root <- withr::local_tempdir()
  tags <- function(service, id) gen_capabilities(service, id, directory = root)$model_record$tags
  expect_setequal(tags("gemini", "gemini-3.5-flash"), c("text.generate", "vision", "audio.input", "video.input", "pdf"))
  expect_identical(tags("gemini", "gemini-transcribe-1"), "audio.transcribe")
  expect_identical(tags("qwen", "qwen-image-edit-max"), c("image.generate", "image.edit"))
  expect_setequal(tags("local-native", "stable-audio-3-medium"), c("audio.music", "audio.sfx"))
  expect_identical(tags("local-native", "TRELLIS.2-4B"), "model3d.generate")
  expect_identical(tags("elevenlabs", "music_v1"), "audio.music")
  expect_identical(tags("groq", "whisper-large-v3"), "audio.transcribe")
  expect_length(tags("gemini", "unknown-vision"), 0L)
  for (service in .gen_server_stt) {
    choice <- gen_model_choices(service, "audio.transcribe", "audio", root)
    expect_true(choice$compatible)
    expect_identical(choice$capability_tags[[1]], "audio.transcribe")
  }
  testthat::local_mocked_bindings(.genflow_get_custom_provider = function(id)
    list(id = id, supports_vision = FALSE, supports_tools = FALSE), .package = "genflow")
  write.csv(data.frame(service = "mine", model = "same", type = "Chat",
                       features = "vision|tools"), file.path(root, "mine.csv"), row.names = FALSE)
  expect_identical(tags("mine", "same"), "text.generate")
  expect_false(gen_model_choices("mine", "text.generate", "add_img", root)$compatible)
  expect_setequal(names(gen_models(directory = root)), c("service", "model", "type", "pricing", "description", "source_file"))
})

test_that("unknown provider schemas and disabled routes cannot advertise executable tags", {
  root <- withr::local_tempdir()
  .gen_catalog_write(list(.gen_catalog_row("openrouter", "disabled", "STT", "",
    list(.gen_stt_route("openrouter", "fixture", available = FALSE)))), "openrouter", root)
  expect_length(gen_models("openrouter", root, TRUE)$tags[[1]], 0L)
  expect_false(gen_model_choices("openrouter", "audio.transcribe", "audio", root)$compatible)
  for (id in list_providers(include_custom = FALSE)$id) {
    caps <- gen_capabilities(id, "new-model", directory = root)
    expect_identical(caps$model_record$canonical_id, "new-model", info = id)
    expect_length(caps$model_record$tags, 0L)
    options <- gen_model_choices(id, "text.generate", directory = root)
    expect_true(all(c("canonical_id", "capability_tags", "pending_tags", "compatible") %in% names(options)))
  }
})

test_that("fresh and cached metadata retain actual input roles and the exact model ID", {
  root <- withr::local_tempdir()
  old <- .gen_route("text.generate", c("add_img", "context_video"), "text", transport = "qwencloud")
  .gen_catalog_write(list(.gen_catalog_row("qwencloud", "qwen3.7-max", "Vision", "", list(old))),
                     "qwencloud", root)
  text <- gen_capabilities("qwencloud", "qwen3.7-max", directory = root)
  expect_false(text$adapter_features[["vision"]])
  expect_equal(text$model_record$tags, c("text.generate", "reasoning"))
  expect_false(gen_model_match("qwencloud", "qwen3.7-max", "text.generate", "add_img", directory = root)$compatible)
  expect_true(gen_model_match("qwencloud", "qwen3.6-flash", "text.generate", "add_img", directory = root)$compatible)
  expect_false("add_img" %in% .qwencloud_classify_discovered("qwen3.9-vl")$routes[[1]]$inputs)
  expect_true("add_img" %in% .qwencloud_classify_discovered("custom", metadata =
    list(input_modalities = list("text", "image")))$routes[[1]]$inputs)
  expect_identical(gen_models("qwencloud", root)$type, "Chat")
  suppressMessages(capture.output(found <- gen_show_models(type = "reasoning", directory = root)))
  expect_identical(found$model, "qwen3.7-max")

  write.csv(data.frame(service = "hf", model = "001", type = "Chat", description = "task=image-text-to-text; providers=one"),
            file.path(root, "hf.csv"), row.names = FALSE)
  hf <- gen_models("hf", root, TRUE)
  expect_identical(hf$model, "001")
  expect_identical(hf$tags[[1]], c("text.generate", "vision"))
  expect_identical(gen_capabilities("hf", "001", directory = root)$model_record$tags, hf$tags[[1]])
})

test_that("auxiliary weights are tagged without granting transcription routes", {
  root <- withr::local_tempdir()
  path <- file.path(root, "ggml-silero-v6.2.0.bin")
  writeBin(as.raw(1L), path)
  df <- gen_native_models(cache_dirs = root, include_tags = TRUE)
  expect_identical(df$tags[[match(basename(path), df$filename)]], "audio.vad")
  ctx <- .gen_record_context("local-native", root)
  item <- .gen_model_record(ctx, basename(path), native_path = path)
  expect_length(item$routes, 0L)
  expect_identical(item$type, "Auxiliary")
  expect_false(.gen_choice_decision(item, "audio.transcribe", "audio")$compatible)
})

test_that("refresh stores explicit provider features and ignores unrelated fields", {
  record <- list(capabilities = list(image_input = list(supported = TRUE),
                                    thinking = list(supported = TRUE), other = "secret"))
  expect_setequal(.gen_discovered_features(record, "anthropic"), c("vision", "reasoning"))
  expect_identical(.gen_discovered_features(list(capabilities = list(image_input = list(supported = FALSE))),
                                            "anthropic"), "text.only")
  root <- withr::local_tempdir()
  withr::local_envvar(c(GOOGLE_API_KEY = "fixture"))
  model <- list(name = "models/my-alias", baseModelId = "models/gemini-3.5-flash",
                supportedGenerationMethods = list("generateContent"), thinking = TRUE)
  testthat::local_mocked_bindings(GET = function(...) list(), status_code = function(...) 200L,
    content = function(...) list(models = list(model)), .package = "httr")
  .update_models_gemini(root, FALSE)
  row <- gen_models("gemini", root, TRUE)
  expect_identical(row$model, "my-alias")
  expect_identical(row$canonical_id, "gemini-3.5-flash")
  expect_true(all(c("reasoning", "vision", "text.generate") %in% row$tags[[1]]))
})
