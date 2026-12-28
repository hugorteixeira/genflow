test_that("FLUX 3 exposes the same defaults and constraints to direct and pinned callers", {
  id <- "flux-3-image-klein-q8_0"
  caps <- gen_capabilities("local-native", id)
  expect_true(caps$modalities[["image"]])
  expect_setequal(caps$model_record$tags, c("image.generate", "image.edit"))
  dir <- withr::local_tempdir()
  choices <- gen_model_choices("local-native", "image.generate", directory = dir)
  expect_identical(choices$model[choices$compatible], id)
  check <- function(...) gen_validate_call("gen_img", list(service = "local-native", prompt = "Rain", ...))
  defaults <- check()
  expect_true(defaults$valid)
  expect_identical(defaults$args$model, id)
  cfg <- gen_block_configuration("gen_img", "local-native", id, resolve = TRUE, directory = dir)
  expect_true(cfg$valid)
  expect_true(cfg$arguments$properties$temp[["x-ui"]]$disabled)
  expect_equal(cfg$arguments$properties$model_options$properties$seed$default, -1L)
  pinned <- check(parameter_schema = cfg$parameter_schema)
  expect_true(pinned$valid)
  for (args in list(defaults$args, pinned$args))
    expect_equal(c(args$y, args$h, args$steps, args$temp, args$model_options$seed), c(1024, 1024, 16, 1, -1))
  expect_true(check(y = 1280L, h = 720L, add_img = rep("input.png", 10L))$valid)
  expect_false(check(add_img = rep("input.png", 11L))$valid)
  expect_false(check(h = 721L)$valid)
  expect_false(check(h = 8192L, y = 8192L)$valid)
  expect_false(check(temp = 5)$valid)
  expect_false(check(steps = 0L)$valid)
  expect_false(check(model = "not-installed.gguf")$valid)
  expect_false(check(model_options = list(seed = -2L))$valid)
  expect_false(check(model_options = list(backend = "other"))$valid)
})

test_that("local image calls, agents and batches pass ordered references and controlled arguments to sd-cli", {
  skip_on_os("windows")
  skip_if(!all(nzchar(Sys.which(c("ffmpeg", "ffprobe", "Rscript")))))
  dir <- withr::local_tempdir()
  bin <- file.path(dir, "sd-cli")
  log <- file.path(dir, "calls.jsonl")
  writeLines(c("#!/usr/bin/env Rscript",
    "args <- commandArgs(TRUE)",
    "cat(jsonlite::toJSON(args), '\\n', file = Sys.getenv('TEST_SD_LOG'), append = TRUE)",
    "after <- function(key) args[match(key, args) + 1L]",
    "refs <- args[which(args == '--ref-image') + 1L]",
    "stopifnot(all(file.exists(refs)))",
    "if (Sys.getenv('TEST_SD_MODE') == 'fail') quit(status = 7L)",
    "src <- paste0('color=blue:s=', after('-W'), 'x', after('-H'))",
    "processx::run('ffmpeg', c('-v','error','-f','lavfi','-i',src,'-frames:v','1','-threads','1',after('-o')))"), bin)
  Sys.chmod(bin, "0755")
  withr::local_envvar(c(GENFLOW_AUDIOCPP_MODELS_DIR = withr::local_tempdir(),
    GENFLOW_SDCPP_MODELS_DIR = dir, GENFLOW_SDCPP_IMAGE_MODELS_DIR = dir, GENFLOW_SDCPP_BIN = bin,
    GENFLOW_SDCPP_BACKEND = "vulkan0", GENFLOW_SDCPP_MAX_VRAM = "10", TEST_SD_LOG = log, TEST_SD_MODE = ""))
  expect_equal(nrow(genflow:::.gen_native_image_catalog(installed_only = TRUE)), 0L)
  generate <- function(prompt, ...) gen_img(prompt, service = "local-native", y = 64L, h = 32L, persist = FALSE, ...)
  expect_identical(generate("Rain")$error$code, "image_native_setup")
  for (name in c("unet/flux-3-image-klein-Q8_0.gguf", "text_encoders/Qwen3-VL-4B-Instruct-Q4_K_M.gguf",
                 "VAE/Flux/flux2-vae.safetensors")) {
    path <- file.path(dir, name)
    dir.create(dirname(path), recursive = TRUE)
    writeLines("fixture", path)
  }
  genflow:::.update_models_local_native(dir, FALSE, genflow:::.genflow_crispasr_empty_inventory)
  expect_identical(gen_models("local-native", dir)$type, "Image")
  expect_identical(generate("<lora:test:1> Rain")$error$code, "image_native_setup")
  expect_false(file.exists(log))
  prompt <- "A garden, rain & mist"
  result <- generate(prompt, model_options = list(seed = 1000000000L))
  expect_identical(result$status_api, "SUCCESS", info = result$status_msg)
  args <- function() jsonlite::fromJSON(tail(readLines(log), 1))
  after <- function(key) args()[match(key, args()) + 1L]
  expect_identical(after("-p"), prompt)
  expect_identical(after("--seed"), "1000000000")
  expect_identical(after("--steps"), "16")
  expect_identical(after("--cfg-scale"), "1")
  expect_identical(after("--sampling-method"), "euler")
  expect_identical(after("--backend"), "vulkan0")
  expect_false("--ref-image" %in% args())
  agent <- set_agent("scene", setup = list(service = "local-native", model = result$model,
    type = "Image", y = 64L, h = 32L), content = list(context = prompt), save = FALSE, assign = FALSE)
  ref <- function(fmt) paste0("data:image/", fmt, ";base64,", openssl::base64_encode(.image_fixture(fmt)))
  direct <- gen_img(agent, add_img = c(ref("jpeg"), ref("webp")), persist = FALSE)
  expect_identical(direct$status_api, "SUCCESS", info = direct$status_msg)
  paths <- args()[which(args() == "--ref-image") + 1L]
  expect_identical(basename(paths), c("ref-01.jpeg", "ref-02.webp.png"))
  expect_false(any(file.exists(paths)))
  batch <- gen_batch_agent(agent, qty = 1L, workers = 1L, add_img_each = list(result$response_value),
    persist = FALSE, verbose = FALSE, always_fix_errors = FALSE)
  expect_identical(batch[[1L]]$status_api, "SUCCESS", info = batch[[1L]]$status_msg)
  expect_equal(sum(args() == "--ref-image"), 1L)
  unlink(c(result$response_value, direct$response_value, batch[[1L]]$response_value))
  withr::local_envvar(c(TEST_SD_MODE = "fail"))
  expect_identical(generate("Rain")$error$code, "image_native_failed")
})
