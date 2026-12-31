test_that("Drama 3 reports its own TTS controls and portable profile", {
  withr::local_options(list(genflow.models_dir = withr::local_tempdir(), genflow.runtime_snapshot = NULL))
  model <- "drama-3-backbone-8bit-experts-Q2_K.gguf"
  expect_identical(gen_capabilities("local-native", model)$model_options$gen_tts, "fish_drama3")
  preview <- gen_block_configuration("gen_tts", "local-native", model)
  expect_true(preview$valid)
  expect_null(preview$parameter_schema)
  expect_match(preview$arguments[["x-ui"]]$help, "<|speaker:0|>", fixed = TRUE)
  controls <- preview$arguments$properties
  expect_match(controls$executable$title, "audio.cpp", fixed = TRUE)
  expect_setequal(unlist(controls$format$enum), c("mp3", "wav", "opus", "aac"))
  for (key in c("voice", "instructions", "speed", "reference_audio", "steps"))
    expect_true(controls[[key]][["x-ui"]]$unsupported)
  expect_false(isTRUE(controls$model_options[["x-ui"]]$disabled))
  defaults <- list(cpu_expert_layers = 24, context_length = 2048, text_chunk_size = 128,
    max_tokens = 1024, temperature = 1, top_p = 0.9, top_k = 4097)
  expect_equal(lapply(controls$model_options$properties, `[[`, "default"), defaults)
  form <- gen_block_configuration("gen_tts", "local-native", model, resolve = TRUE)
  expect_true(form$valid)
  expect_identical(form$parameter_schema, gen_resolve_parameter_schema("local-native", model, "gen_tts"))
  profile <- jsonlite::parse_json(jsonlite::toJSON(form$parameter_schema, auto_unbox = TRUE, null = "null"), simplifyVector = FALSE)
  args <- list(text = "<|speaker:0|> Oi!\n<|speaker:1|> E aí?", service = "local-native",
    model = model, parameter_schema = profile, model_options = list(temperature = 0.8, max_tokens = 500))
  check <- gen_validate_call("gen_tts", args)
  expect_true(check$valid)
  expect_equal(check$args$model_options$temperature, 0.8)
  expect_equal(check$args$model_options$max_tokens, 500)
  expect_equal(check$args$model_options$top_k, 4097)
  args$model <- "voxcpm2.gguf"
  expect_false(gen_validate_call("gen_tts", args)$valid)
  expect_identical(gen_capabilities("local-native", args$model)$model_options$gen_tts, "voxcpm2")
  expect_null(gen_resolve_parameter_schema("local-native", args$model, "gen_tts"))
})

test_that("Drama 3 enforces local parameter restrictions independently of saved profiles", {
  withr::local_options(list(genflow.models_dir = withr::local_tempdir(), genflow.runtime_snapshot = NULL))
  model <- "drama-3-backbone-8bit-experts-Q2_K.gguf"
  validate <- function(..., bound = character()) gen_validate_call("gen_tts",
    list(text = "Oi", service = "local-native", model = model, ...), bound = bound)
  bad <- validate(model_options = list(top_p = 0, top_k = 1.5, temperature = -1, max_tokens = 0,
    text_chunk_size = 0, context_length = 262145, cpu_expert_layers = 41, cfg = 1, command = "run"))
  keys <- c("top_p", "top_k", "temperature", "max_tokens", "text_chunk_size", "context_length", "cpu_expert_layers", "cfg", "command")
  expect_false(bad$valid)
  expect_setequal(vapply(bad$errors, `[[`, "", "path"), paste0("/args/model_options/", keys))
  expect_false(validate(bound = "reference_audio")$valid)
  expect_false(validate(voice = "Ana", instructions = "Fale devagar", steps = 10)$valid)
  expect_true(validate(model_options = list(top_p = 1, temperature = 0, cpu_expert_layers = 0))$valid)
  schema <- list(type = "object", additionalProperties = FALSE, properties = list(
    model_options = list(type = "object", additionalProperties = FALSE, properties = list(
      temperature = list(type = "number", minimum = -1), cpu_expert_layers = list(type = "integer", maximum = 80),
      arbitrary = list(type = "string")))))
  expect_error(gen_save_parameter_schema("local-native", schema, block = "gen_tts"), class = "genflow_validation_error")
  gen_save_parameter_schema("local-native", schema, model = model, block = "gen_tts")
  form <- gen_block_configuration("gen_tts", "local-native", model, resolve = TRUE)
  expect_true(form$valid)
  options <- form$arguments$properties$model_options$properties
  expect_equal(options$temperature$minimum, 0)
  expect_equal(options$cpu_expert_layers$maximum, 40)
  expect_true(options$arbitrary[["x-ui"]]$unsupported)
  expect_false(validate(model_options = list(temperature = -0.1))$valid)
  expect_false(validate(model_options = list(arbitrary = "value"))$valid)
  expect_false(validate(model_options = list(cpu_expert_layers = 41))$valid)
})
