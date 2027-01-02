test_that("native video models expose their own inputs and sampling controls", {
  dir <- withr::local_tempdir()
  withr::local_envvar(c(GENFLOW_SDCPP_MODELS_DIR = dir))
  id <- "wan2.2-ti2v-5b-q8_0"
  choices <- gen_model_choices("local-native", "video.generate", "image", directory = dir)
  fast <- "fastwan2.2-ti2v-5b-q6_k"
  hv <- "hunyuanvideo1.5-i2v-480p-cfg-q4_k_m"
  h3 <- "minimax-h3-ref2va-pruned-q4_k_m"
  flash <- "hyperflow-h3-flash-ref2va-q4_k_m"
  flex <- "pika-h3-flex-ref2va-q4_k_m"
  expect_setequal(choices$model[choices$compatible], c(id, fast, hv, h3, flash, flex,
    "pi-h3-1.5-fl2va-q4_k_m", "pi-h3-1.5-dwd-fl2va-q4_k_m"))
  expect_true(all(choices$type == "Video"))
  expect_true(gen_capabilities("local-native")$modalities[["video"]])
  expect_identical(gen_capabilities("local-native", id)$model_record$tags, "video.generate")
  check <- function(...) gen_validate_call("gen_video", c(list(prompt = "Rain", service = "local-native"), list(...)))
  expect_identical(check()$args$model, id)
  expect_true(check(model = fast)$valid)
  expect_true(check(model = fast, image = "garden.png", steps = 3L)$valid)
  expect_false(check(model = fast, steps = 20L)$valid)
  expect_false(check(model = fast, negative_prompt = "blur")$valid)
  expect_false(check(model = h3)$valid)
  expect_false(check(model = h3, add_img = "side.png")$valid)
  expect_true(check(model = h3, image = "garden.png")$valid)
  expect_true(check(model = h3, image = "garden.png", add_img = c("left.png", "right.png"))$valid)
  expect_true(check(model = h3, image = "garden.png", add_img = as.list(rep("side.png", 8)))$valid)
  expect_false(check(model = h3, image = "garden.png", add_img = as.list(rep("side.png", 9)))$valid)
  expect_false(check(model = h3, image = "garden.png", audio = "speech.wav")$valid)
  expect_false(check(model = h3, image = "garden.png", negative_prompt = "blur")$valid)
  for (model in c(h3, flash, flex)) {
    limits <- gen_model_routes("local-native", model)[[1L]]$limits
    minimum <- if (model == h3) 4L else 5L
    expect_identical(limits$durations, as.list(minimum:15))
    expect_identical(limits$canvases[["768p"]][["16:9"]], list(width = 1344L, height = 768L))
    expect_identical(limits$resolutions, if (model == flex) list("768p", "480p") else list("768p"))
    cfg <- gen_block_configuration("gen_video", "local-native", model)
    expect_true(cfg$valid)
    props <- cfg$arguments$properties
    expect_identical(props$resolution$enum, c(list(NULL), limits$resolutions))
    expect_equal(props$duration_seconds$minimum, minimum)
    expect_equal(props$duration_seconds$default, 5L)
    expect_identical(props$resolution$default, "768p")
    expect_identical(props$resolution[["x-ui"]]$enum_labels[["768p"]], "768p · 1344 × 768")
    expect_equal(props$duration_seconds$maximum, 15)
    expect_false(check(model = model, image = "scene.png", resolution = "720p", duration_seconds = 10L)$valid)
    expect_identical(check(model = model, image = "scene.png", resolution = "720p")$errors[[1L]]$code, "video_h3_720p")
    expect_true(check(model = model, image = "scene.png", resolution = "768p", duration_seconds = 15L)$valid)
    for (bad in c(1, minimum - 1, 10.5, 16))
      expect_false(check(model = model, image = "scene.png", duration_seconds = bad)$valid)
    expect_false(check(model = model, image = "scene.png", resolution = "1080p")$valid)
  }
  portrait <- gen_block_configuration("gen_video", "local-native", flex, parameters = list(aspect_ratio = "9:16"))
  expect_identical(portrait$arguments$properties$resolution[["x-ui"]]$enum_labels[["480p"]], "480p · 480 × 832")
  old <- gen_block_configuration("gen_video", "local-native", flash,
    parameters = list(resolution = "480p", duration_seconds = 3L))
  expect_true(old$valid)
  expect_match(old$arguments$properties$resolution[["x-ui"]]$enum_labels[["480p"]], "prévia antiga")
  expect_false(check(model = id, aspect_ratio = "9:21")$valid)
  for (model in c(id, fast, hv)) {
    expect_false(check(model = model, image = "scene.png", resolution = "768p")$valid)
    expect_false(check(model = model, image = "scene.png", duration_seconds = 6L)$valid)
  }
  expect_false(gen_validate_call("gen_video", list(prompt = "Rain", service = "modal",
    image = "scene.png", resolution = "768p"))$valid)
  for (model in c(flash, flex)) {
    expect_false(check(model = model)$valid)
    expect_true(check(model = model, image = "scene.png", add_img = rep("side.png", 8L), steps = 6L)$valid)
    expect_false(check(model = model, image = "scene.png", add_img = rep("side.png", 9L))$valid)
    expect_false(check(model = model, image = "scene.png", steps = 5L)$valid)
    expect_false(check(model = model, image = "scene.png", audio = "voice.wav")$valid)
    expect_false(check(model = model, image = "scene.png", negative_prompt = "blur")$valid)
    expect_identical(gen_model_routes("local-native", model)[[1]]$limits$max_images, 9L)
  }
  for (steps in c(3L, 4L, 8L)) {
    expect_true(check(model = flash, image = "scene.png", steps = steps)$valid)
    expect_false(check(model = flex, image = "scene.png", steps = steps)$valid)
  }
  flash_steps <- gen_block_configuration("gen_video", "local-native", flash)$arguments$properties$steps
  expect_identical(flash_steps$enum, list(NULL, 3L, 4L, 6L, 8L))
  expect_identical(flash_steps$default, 6L)
  expect_false(isTRUE(flash_steps[["x-ui"]]$disabled))
  flex_steps <- gen_block_configuration("gen_video", "local-native", flex)$arguments$properties$steps
  expect_identical(flex_steps$enum, list(NULL, 6L))
  expect_identical(flex_steps$default, 6L)
  expect_false(isTRUE(flex_steps[["x-ui"]]$unsupported))
  expect_true(flex_steps[["x-ui"]]$disabled)
  expect_false(check(model = hv)$valid)
  expect_true(check(model = hv, image = "garden.png", resolution = "480p")$valid)
  expect_false(check(model = hv, image = "garden.png", resolution = "360p")$valid)
  expect_false(check(model = hv, image = "garden.png", negative_prompt = "blur")$valid)
  fast_props <- gen_block_configuration("gen_video", "local-native", fast)$arguments$properties
  expect_true(fast_props$negative_prompt[["x-ui"]]$unsupported)
  expect_true(fast_props$steps[["x-ui"]]$unsupported)
  hv_props <- gen_block_configuration("gen_video", "local-native", hv)$arguments$properties
  expect_identical(hv_props$resolution$enum, list(NULL, "480p"))
  expect_true(hv_props$negative_prompt[["x-ui"]]$unsupported)
  expect_true(check(image = "garden.png", duration_seconds = 3L, aspect_ratio = "9:16", seed = 0L)$valid)
  expect_false(check(model = "stable-audio-3-medium")$valid)
  expect_false(check(model = "other.gguf")$valid)
  for (role in c("audio", "add_img", "reference_clip", "source_video", "reference_sound"))
    expect_false(do.call(check, setNames(list("file"), role))$valid)
  expect_false(check(duration_seconds = 6L)$valid)
  expect_false(check(resolution = "720p")$valid)
  expect_false(check(steps = 0)$valid)
  cfg <- gen_block_configuration("gen_video", "local-native")
  expect_true(cfg$valid)
  expect_equal(cfg$arguments$properties$duration_seconds$maximum, 5L)
  expect_true(cfg$arguments$properties$poll_interval[["x-ui"]]$unsupported)
  expect_true(gen_block_configuration("gen_video", "fal")$arguments$properties$seed[["x-ui"]]$unsupported)
  expect_false(gen_validate_call("gen_video", list(prompt = "A", image = "b", audio = "c", service = "fal", steps = 2))$valid)
  expect_error(gen_video_submit("Rain", service = "local-native"), "fila remota")
  expect_identical(gen_video("Rain", service = "local-native")$error$code, "video_native_setup")
})

test_that("H3 generates the actual canvas advertised for each aspect ratio", {
  profiles <- genflow:::.gen_native_video_profiles
  flex <- "pika-h3-flex-ref2va-q4_k_m"
  size <- function(ratio, tier) genflow:::.gen_native_video_size(ratio, tier, NULL, profiles[[flex]])
  expect_identical(size("16:9", "480p"), c(832L, 480L))
  expect_identical(size("9:16", "480p"), c(480L, 832L))
  expect_identical(size("21:9", "480p"), c(960L, 416L))
  expect_identical(size("9:21", "768p"), c(672L, 1536L))
  expect_identical(size("5:4", "480p"), c(608L, 480L))
  expect_identical(size("2:3", "768p"), c(768L, 1152L))
  expect_identical(size(NULL, "768p"), c(1344L, 768L))
  expect_error(size("16:9", "720p"), "resolution")
  for (model in grep("h3-", names(profiles), value = TRUE)) {
    limits <- gen_model_routes("local-native", model)[[1L]]$limits
    for (tier in limits$resolutions) for (ratio in limits$aspect_ratios) {
      wh <- genflow:::.gen_native_video_size(ratio, tier, NULL, profiles[[model]])
      expect_identical(wh, unname(unlist(limits$canvases[[tier]][[ratio]])))
      expect_true(all(wh %% 32 == 0L))
      expect_lte(prod(wh), 1344 * 768)
    }
  }
})

test_that("pending H3 previews keep their frozen canvas and defaults without allowing a 720p crop", {
  model <- "pika-h3-flex-ref2va-q4_k_m"
  routes <- gen_model_routes("local-native", model)
  routes[[1L]]$limits <- list(resolutions = list("360p","480p","720p","768p"), durations = as.list(2:15),
                             aspect_ratios = list("16:9"), max_images = 9L)
  withr::local_options(list(genflow.model_routes = list(service = "local-native", model = model, routes = routes)))
  profile <- genflow:::.gen_native_video_job_profile(model, genflow:::.gen_native_video_profiles[[model]])
  expect_equal(profile$default_duration, 2L)
  expect_identical(profile$resolutions[[1L]], "360p")
  expect_identical(genflow:::.gen_native_video_size("16:9","480p",NULL,profile), c(864L,480L))
  expect_false(gen_validate_call("gen_video", list(prompt = "Rain", service = "local-native",
    model = model, image = "scene.png", resolution = "720p"))$valid)
})

test_that("local video uses a single native process per task and preserves valid MP4s on save errors", {
  skip_on_os("windows")
  skip_if(!all(nzchar(Sys.which(c("ffmpeg", "ffprobe", "Rscript")))))
  dir <- withr::local_tempdir()
  bin <- file.path(dir, "sd-cli")
  log <- file.path(dir, "calls.jsonl")
  input <- file.path(dir, "first frame.png")
  processx::run("ffmpeg", c("-v", "error", "-f", "lavfi", "-i", "color=red:s=320x180",
    "-frames:v", "1", "-threads", "1", input))
  writeLines(c("#!/usr/bin/env Rscript",
    "args <- commandArgs(TRUE)",
    "cat(jsonlite::toJSON(args), '\\n', file = Sys.getenv('TEST_SD_LOG'), append = TRUE)",
    "after <- function(key) args[match(key, args) + 1L]",
    "if ('-i' %in% args) stopifnot(file.exists(after('-i')))",
    "mode <- Sys.getenv('TEST_SD_MODE')",
    "if (mode == 'fail') quit(status = 7L)",
    "if (mode == 'sleep') Sys.sleep(5)",
    "frames <- if (mode == 'short') '2' else after('--video-frames')",
    "width <- as.integer(after('-W')) + if (mode == 'wrong_width') 32L else 0L",
    "src <- paste0('color=blue:s=', width, 'x', after('-H'), ':r=', after('--fps'))",
    "audio <- if (mode == 'audio') c('-f','lavfi','-i','anoisesrc=color=pink:duration=6:seed=13','-c:a','pcm_s16le')",
    "processx::run('ffmpeg', c('-v','error','-f','lavfi','-i',src,audio,'-frames:v',frames,'-threads','1',after('-o')))"), bin)
  Sys.chmod(bin, "0755")
  withr::local_envvar(c(GENFLOW_AUDIOCPP_MODELS_DIR = withr::local_tempdir(),
    GENFLOW_SDCPP_MODELS_DIR = dir, GENFLOW_SDCPP_BIN = bin,
    GENFLOW_SDCPP_BACKEND = "vulkan0", GENFLOW_SDCPP_MAX_VRAM = "10", TEST_SD_LOG = log, TEST_SD_MODE = ""))
  profiles <- genflow:::.gen_native_video_profiles
  fixtures <- function(id) for (name in profiles[[id]]$weights) writeLines("fixture", file.path(dir, name))
  fixtures("wan2.2-ti2v-5b-q8_0")
  genflow:::.update_models_local_native(dir, FALSE, genflow:::.genflow_crispasr_empty_inventory)
  expect_identical(gen_models("local-native", dir)$type, "Video")
  prompt <- "A garden, rain & mist"
  args <- function() jsonlite::fromJSON(tail(readLines(log), 1))
  after <- function(key) args()[match(key, args()) + 1L]
  result <- gen_video(prompt, service = "local-native", image = input, negative_prompt = "no text",
    seed = 1000000000L, steps = 12L, persist = FALSE)
  expect_identical(result$status_api, "SUCCESS", info = result$status_msg)
  expect_null(result$video_receipt)
  expect_equal(result$video$frames, 49L)
  expect_equal(result$video$width, 640L)
  expect_false(result$video$has_audio)
  expect_identical(after("-p"), prompt)
  expect_identical(after("-n"), "no text")
  expect_identical(after("--seed"), "1000000000")
  expect_identical(after("--steps"), "12")
  expect_identical(after("--backend"), "vulkan0")
  expect_identical(after("--max-vram"), "10")
  agent <- structure(list(type = "Video", service = "local-native", model = result$model,
    prompt = prompt, duration_seconds = 3L, aspect_ratio = "9:16"), class = "genflow_agent")
  second <- gen_video(agent, directory = dir)
  expect_identical(second$status_api, "SUCCESS", info = second$status_msg)
  expect_false("-i" %in% args())
  expect_equal(second$video$height, 640)
  expect_equal(second$video$frames, 73)
  batch <- gen_batch_agent(agent, qty = 1, workers = 1, persist = FALSE, verbose = FALSE, always_fix_errors = FALSE)
  expect_identical(batch[[1L]]$status_api, "SUCCESS")
  broken <- gen_video(prompt, service = "local-native", directory = input)
  expect_identical(broken$inference_status, "SUCCESS")
  expect_identical(broken$status_api, "ERROR")
  expect_true(file.exists(broken$response_value))
  expect_length(readLines(log), 4)
  fast <- "fastwan2.2-ti2v-5b-q6_k"
  hv <- "hunyuanvideo1.5-i2v-480p-cfg-q4_k_m"
  h3 <- "minimax-h3-ref2va-pruned-q4_k_m"
  fixtures(fast)
  expect_identical(gen_video(prompt, model = hv, image = input, service = "local-native")$error$code, "video_native_setup")
  expect_length(readLines(log), 4)
  quick <- gen_video(prompt, service = "local-native", model = fast, image = input, persist = FALSE)
  expect_identical(quick$status_api, "SUCCESS", info = quick$status_msg)
  expect_equal(quick$video$frames, 33L)
  expect_equal(quick$video$fps, 16L)
  expect_identical(basename(after("--diffusion-model")), "FastWan2.2-TI2V-5B-Q6_K.gguf")
  expect_identical(basename(after("--t5xxl")), "umt5-xxl-encoder-Q8_0.gguf")
  expect_identical(after("--sampling-method"), "lcm")
  expect_identical(after("--steps"), "3")
  expect_identical(after("--sigmas"), "1,0.757,0.522,0")
  expect_identical(after("--cfg-scale"), "1")
  expect_false(any(c("-n", "--flow-shift", "--llm") %in% args()))
  fixtures(hv)
  fixtures(h3)
  flash <- "hyperflow-h3-flash-ref2va-q4_k_m"
  flex <- "pika-h3-flex-ref2va-q4_k_m"
  fixtures(flash)
  expect_identical(gen_video(prompt, model = flex, image = input, service = "local-native")$error$code, "video_native_setup")
  expect_false(flex %in% genflow:::.gen_native_video_catalog(installed_only = TRUE)$model)
  writeLines("fixture", file.path(dir, profiles[[flex]]$lora))
  pi <- "pi-h3-1.5-fl2va-q4_k_m"
  dwd <- "pi-h3-1.5-dwd-fl2va-q4_k_m"
  fixtures(pi)
  for (mode in c(FALSE, TRUE)) for (name in genflow:::.gen_pih3_adapter(c(2L,4L), mode))
    writeLines("fixture", file.path(dir, name))
  withr::local_envvar(c(GENFLOW_SDCPP_DWD_BIN = file.path(dir,"missing")))
  expect_true(pi %in% gen_native_media()$models$model)
  expect_false(dwd %in% gen_native_media()$models$model)
  withr::local_envvar(c(GENFLOW_SDCPP_DWD_BIN = bin))
  genflow:::.update_models_local_native(dir, FALSE, genflow:::.genflow_crispasr_empty_inventory)
  expect_setequal(gen_models("local-native", dir)$model, names(profiles))
  conditioned <- gen_video(prompt, service = "local-native", model = hv, image = input, persist = FALSE)
  expect_identical(conditioned$status_api, "SUCCESS", info = conditioned$status_msg)
  expect_equal(conditioned$video$frames, 49L)
  expect_equal(conditioned$video$height, 480L)
  expect_identical(basename(after("--diffusion-model")), "hunyuanvideo1.5_480p_i2v_cfg_distilled-Q4_K_M.gguf")
  expect_identical(basename(after("--llm")), "Qwen2.5-VL-7B-Instruct.Q4_K_M.gguf")
  expect_identical(basename(after("--t5xxl")), "byt5_small_glyphxl_fp16.safetensors")
  expect_identical(basename(after("--vae")), "hunyuanvideo15_vae_fp16.safetensors")
  expect_identical(after("--steps"), "50")
  expect_identical(after("--flow-shift"), "5")
  expect_identical(after("--cfg-scale"), "1")
  expect_false(any(c("-n", "--sigmas") %in% args()))
  expect_false("--temporal-tiling" %in% args())
  side <- file.path(dir, "reference 2.png")
  expect_true(file.copy(input, side))
  multi <- gen_video("Walk from <Picture 1>", service = "local-native", model = h3,
    image = input, add_img = c(side, input), persist = FALSE)
  expect_identical(multi$status_api, "SUCCESS", info = multi$status_msg)
  expect_equal(multi$video$frames, 121L)
  expect_equal(multi$video$fps, 24L)
  expect_identical(after("--video-frames"), "124")
  expect_identical(c(after("-W"), after("-H")), c("1344", "768"))
  expect_identical(args()[which(args() == "--ref-image") + 1L], normalizePath(c(input, side, input)))
  expect_identical(basename(after("--llm_vision")), "mmproj-F16.gguf")
  expect_identical(basename(after("--embeddings-connectors")), "mmh3-4b-ClipProj-v3.1.safetensors")
  expect_identical(basename(after("--audio-vae")), "minimax_h3_audio_vae_fp32.safetensors")
  expect_false(any(c("-i", "--temporal-tiling") %in% args()))
  expect_true(all(c("--vae-tiling", "--mmap") %in% args()))
  single <- gen_video(prompt, service = "local-native", model = h3, image = input,
    duration_seconds = 3L, resolution = "480p", persist = FALSE)
  expect_equal(c(single$video$width, single$video$height), c(864, 480))
  expect_identical(single$status_api, "SUCCESS", info = single$status_msg)
  expect_identical(after("--video-frames"), "73")
  expect_equal(single$video$frames, 73L)
  expect_equal(sum(args() == "--ref-image"), 1L)
  expect_identical(after("--steps"), "20")
  expect_false(any(c("--lora-model-dir", "--sigmas") %in% args()))
  for (steps in list(NULL, 3L, 4L, 8L)) {
    actual <- if (is.null(steps)) "6" else as.character(steps)
    v <- gen_video(prompt, service = "local-native", model = flash, image = input,
                   resolution = "360p", duration_seconds = 2L, steps = steps, persist = FALSE)
    expect_identical(v$status_api, "SUCCESS", info = v$status_msg)
    expect_identical(basename(after("--diffusion-model")), "minimax_h3_ref2va_hyperflow_flash_14b-Q4_K_M.gguf")
    expect_identical(after("--sampling-method"), "euler")
    expect_identical(after("--steps"), actual)
    if (actual == "3") {
      expect_identical(after("--sigmas"), "1.0,0.914642572,0.385223746,0.0")
      expect_length(strsplit(after("--sigmas"), ",", fixed = TRUE)[[1L]], 4L)
    } else {
      expect_identical(after("--sigmas"), paste0("hyperflow-h3-flash-", actual))
    }
    expect_false("--lora-model-dir" %in% args())
    expect_identical(after("-p"), prompt)
  }
  pika <- withr::with_envvar(c(TEST_SD_MODE = "audio"),
    gen_video(prompt, service = "local-native", model = flex, image = input,
              add_img = side, resolution = "480p", persist = FALSE))
  expect_identical(c(after("-W"), after("-H")), c("832", "480"))
  expect_equal(c(pika$video$width, pika$video$height), c(832, 480))
  expect_identical(pika$status_api, "SUCCESS", info = pika$status_msg)
  expect_true(pika$video$has_audio)
  audio <- processx::run("ffprobe", c("-v","error","-select_streams","a:0","-show_entries",
    "stream=codec_name,duration","-of","json",pika$response_value))
  stream <- jsonlite::fromJSON(audio$stdout, simplifyVector = FALSE)$streams[[1]]
  expect_identical(stream$codec_name, "aac")
  expect_lt(abs(as.numeric(stream$duration) - 121/24), 0.04)
  expect_identical(basename(after("--diffusion-model")), "minimax_h3_ref2va_pruned-Q4_K_M.gguf")
  expect_identical(after("--sampling-method"), "lcm")
  expect_identical(after("--steps"), "6")
  expect_identical(after("--sigmas"), "1.0,0.972973,0.923077,0.8,0.571429,0.333333,0.0")
  expect_identical(after("--lora-model-dir"), normalizePath(dir))
  expect_identical(after("--lora-apply-mode"), "forward")
  expect_identical(after("-p"), paste0("<lora:pika_h3_flex_ref2va_v1_bf16.safetensors:1.0>", prompt))
  expect_identical(args()[which(args() == "--ref-image") + 1L], normalizePath(c(input, side)))
  hd <- gen_video(prompt, service = "local-native", model = flash, image = input,
                  duration_seconds = 10L, resolution = "768p", steps = 4L, persist = FALSE)
  expect_identical(hd$status_api, "SUCCESS", info = hd$status_msg)
  expect_identical(c(after("-W"), after("-H"), after("--video-frames")), c("1344", "768", "243"))
  expect_identical(after("--sigmas"), "hyperflow-h3-flash-4")
  expect_identical(after("--vae-tile-size"), "192x192")
  expect_equal(c(hd$video$render_width, hd$video$render_height, hd$video$render_frames), c(1344, 768, 243))
  expect_equal(c(hd$video$width, hd$video$height, hd$video$frames), c(1344, 768, 241))
  expect_equal(hd$video$duration_seconds, 241/24, tolerance = 0.001)
  long <- gen_video(prompt, service = "local-native", model = flex, image = input,
                    duration_seconds = 15L, resolution = "768p", aspect_ratio = "16:9", persist = FALSE)
  expect_identical(long$status_api, "SUCCESS", info = long$status_msg)
  expect_identical(c(after("-W"), after("-H"), after("--video-frames")), c("1344", "768", "362"))
  expect_equal(c(long$video$width, long$video$height, long$video$frames), c(1344, 768, 361))
  expect_false(long$video$has_audio)
  portrait <- gen_video(prompt, service = "local-native", model = h3, image = input,
                        duration_seconds = 6L, resolution = "768p", aspect_ratio = "9:16", persist = FALSE)
  expect_identical(portrait$status_api, "SUCCESS", info = portrait$status_msg)
  expect_identical(c(after("-W"), after("-H"), after("--video-frames")), c("768", "1344", "158"))
  expect_equal(c(portrait$video$width, portrait$video$height, portrait$video$frames), c(768, 1344, 145))
  Sys.setenv(TEST_SD_MODE = "wrong_width")
  wrong <- gen_video(prompt, service = "local-native", model = h3, image = input,
                     resolution = "768p", persist = FALSE)
  expect_identical(wrong$error$code, "video_native_output")
  calls <- length(readLines(log))
  unexpected <- gen_video("<lora:extra:1> walk", service = "local-native", model = flex, image = input, persist = FALSE)
  expect_identical(unexpected$error$code, "video_native_setup")
  expect_length(readLines(log), calls)
  Sys.setenv(TEST_SD_MODE = "short")
  expect_identical(gen_video(prompt, service = "local-native")$error$code, "video_native_output")
  Sys.setenv(TEST_SD_MODE = "fail")
  expect_identical(gen_video(prompt, service = "local-native")$error$code, "video_native_failed")
  Sys.setenv(TEST_SD_MODE = "sleep")
  expect_identical(gen_video(prompt, service = "local-native", timeout_api = 0.5)$error$code, "video_native_timeout")
})
