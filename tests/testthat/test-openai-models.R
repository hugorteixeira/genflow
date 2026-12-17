test_that("OpenAI records qualify snapshots and old CSVs without rewriting availability", {
  directory <- withr::local_tempdir()
  ids <- c("gpt-6.2-sol", "gpt-6.2-astra", "gpt-4.1-mini-2025-04-14",
           "gpt-4o-mini", "gpt-4o-mini-tts", "gpt-4o-transcribe", "gpt-live-transcribe",
           "gpt-image-2", "gpt-3.5-turbo", "gpt-6.2-sol-unknown", "gpt-6.2-sol-healthcare")
  path <- file.path(directory, "openai.csv")
  rows <- data.frame(service = "openai", model = c(ids, ids[1]),
                     type = "Chat", pricing = "", description = "pinned")
  rows$type[4:6] <- "Vision"
  write.csv(rows, path, row.names = FALSE)
  before <- readLines(path)
  catalog <- gen_models("openai", directory, include_tags = TRUE)
  expect_identical(catalog$model, ids)
  expect_identical(catalog$canonical_id[3], "gpt-4.1-mini")
  expect_setequal(catalog$tags[[1]], c("text.generate", "vision", "reasoning"))
  expect_true(all(catalog$type[1:4] == "Chat"))
  expect_identical(catalog$type[5:6], c("TTS", "STT"))
  expect_length(catalog$tags[[10]], 0L)
  choices <- function(op, inputs = character()) gen_model_choices("openai", op, inputs, directory)
  images <- choices("text.generate", "add_img")
  expect_identical(images$capability_tags, catalog$tags)
  expect_identical(images$compatible, c(rep(TRUE, 4), rep(FALSE, 5), NA, NA))
  expect_identical(which(choices("audio.transcribe", "audio")$compatible), 6L)
  expect_identical(which(choices("audio.speak")$compatible), 5L)
  expect_identical(which(choices("image.generate", "add_img")$compatible), 8L)
  expect_identical(which(choices("text.generate")$compatible), c(1:4, 9L, 11L))
  expect_identical(readLines(path), before)
  suppressMessages(capture.output(filtered <- gen_show_models(provider = "openai", type = "vision",
                                                              directory = directory, verbose = FALSE)))
  expect_setequal(filtered$model, ids[1:4])
  expect_equal(nrow(gen_model_choices("openai", "text.generate", "add_img", tempfile())), 0L)
})

test_that("OpenAI refresh exports the same reviewed records used for runtime validation", {
  withr::local_envvar(OPENAI_API_KEY = "fixture")
  directory <- withr::local_tempdir()
  ids <- c("gpt-6.2-sol", "gpt-4o-mini-tts", "gpt-4o-transcribe", "gpt-new", "gpt-6.2-sol")
  testthat::local_mocked_bindings(GET = function(url, ...) {
    expect_identical(url, "https://api.openai.com/v1/models")
    payload <- list(data = data.frame(id = ids))
    structure(list(url = url, status_code = 200L, headers = list(`Content-Type` = "application/json"),
      content = charToRaw(jsonlite::toJSON(payload))), class = "response")
  }, .package = "httr")
  gen_update_models("openai", directory = directory, verbose = FALSE, fail_on_error = TRUE)
  rows <- read.csv(file.path(directory, "openai.csv"))
  expect_identical(rows$model, unique(ids))
  expect_identical(rows$type, c("Chat", "TTS", "STT", "Chat"))
  expect_setequal(jsonlite::fromJSON(rows$tags[1]), gen_capabilities("openai", ids[1])$model_record$tags)
  expect_equal(jsonlite::fromJSON(rows$routes[1], simplifyVector = FALSE)[[1]]$inputs, list("add_img"))
  expect_identical(gen_capabilities("openai", "gpt-new")$model_support, "unverified")
  for (id in names(.openai_models)) {
    r <- .openai_record(id)
    expect_identical(r$model, id)
    expect_identical(.openai_record(r$canonical_id)$tags, r$tags)
    expect_identical(gen_model_match("openai", id, "text.generate", "add_img")$compatible,
                     "vision" %in% r$tags, info = id)
  }
})

test_that("OpenAI image tags and sampling rules hold for direct calls, agents and batches", {
  withr::local_envvar(OPENAI_API_KEY = "fixture")
  img <- file.path(withr::local_tempdir(), "pixel.png")
  writeBin(.image_fixture(), img)
  seen <- list()
  testthat::local_mocked_bindings(POST = function(url, ..., body) {
    seen[[length(seen) + 1L]] <<- list(url = url, data = jsonlite::fromJSON(body, simplifyVector = FALSE))
    result <- if (endsWith(url, "/responses")) list(output_text = "ok") else
      list(choices = list(list(message = list(content = "ok"))))
    structure(list(status_code = 200L, headers = list(`content-type` = "application/json"),
      content = charToRaw(jsonlite::toJSON(result, auto_unbox = TRUE))), class = "response")
  }, .package = "httr")
  setup <- set_setup("sol", service = "openai", model = "gpt-6.2-sol", type = "Chat",
                     temp = 0.2, save = FALSE, assign = FALSE)
  agent <- set_agent("sol", setup, list(context = "Read"), save = FALSE, assign = FALSE)
  expect_identical(gen_txt("Read", model = "gpt-6.2-sol", add_img = img, persist = FALSE)$status_api, "SUCCESS")
  expect_identical(gen_txt(agent, add_img = img, persist = FALSE)$status_api, "SUCCESS")
  batch <- gen_batch_agent(agent, qty = 1, workers = 1, add_img_each = list(img),
                           persist = FALSE, verbose = FALSE, always_fix_errors = FALSE)
  expect_identical(batch[[1]]$status_api, "SUCCESS")
  expect_length(seen, 3)
  for (request in seen) {
    expect_match(request$url, "/chat/completions$")
    expect_identical(request$data$model, "gpt-6.2-sol")
    expect_identical(request$data$messages[[1]]$content[[2]]$type, "image_url")
    expect_false("temperature" %in% names(request$data))
  }
  for (id in c("gpt-6.2-astra", "gpt-6.2-sol")) {
    expect_false(gen_capabilities("openai", id)$sampling_temperature)
    expect_false(gen_validate_call("gen_txt", list(context = "x", model = id, reasoning = "none"))$valid)
  }
  expect_false(gen_validate_call("gen_txt", list(context = "x", model = "gpt-4o-mini-tts"))$valid)
  expect_false(gen_validate_call("gen_txt", list(context = "x", model = "gpt-4", add_img = img))$valid)
  expect_true(gen_validate_call("gen_txt", list(context = "x", model = "gpt-new", add_img = img))$valid)
  expect_identical(gen_txt("Read", model = "gpt-5.5-pro", add_img = img, persist = FALSE)$response_value, "ok")
  expect_match(seen[[4]]$url, "/responses$")
  expect_identical(seen[[4]]$data$input[[1]]$content[[2]]$type, "input_image")
  expect_false(any(c("reasoning", "temperature") %in% names(seen[[4]]$data)))
  gen_txt("Read", model = "gpt-6.2-sol", reasoning = "low", add_img = img, persist = FALSE)
  expect_match(seen[[5]]$url, "/responses$")
  expect_false("temperature" %in% names(seen[[5]]$data))
  expect_identical(seen[[5]]$data$reasoning$effort, "low")
})
