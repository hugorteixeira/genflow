test_that("qwencloud is registered across providers, aliases, credentials and capabilities", {
  providers <- list_providers(include_builtin = TRUE, include_custom = FALSE)
  row <- providers[providers$id == "qwencloud", , drop = FALSE]
  expect_equal(nrow(row), 1L)
  expect_equal(row$label, "Qwen Cloud")
  expect_true(isTRUE(row$catalog_update))

  for (alias in c("qwencloud", "qwen-cloud", "qwen_cloud", "qwen", "dashscope")) {
    expect_equal(genflow:::.genflow_normalize_service_alias(alias), "qwencloud")
    expect_equal(genflow:::.stt_normalize_service(alias), "qwencloud")
  }

  cap <- gen_capabilities("qwencloud")
  expect_true(isTRUE(cap$modalities[["text"]]))
  expect_true(isTRUE(cap$modalities[["image"]]))
  expect_true(isTRUE(cap$modalities[["video"]]))
  expect_true(isTRUE(cap$modalities[["tts"]]))
  expect_true(isTRUE(cap$modalities[["stt"]]))
  expect_false(isTRUE(cap$modalities[["music"]]))
  expect_false(isTRUE(cap$modalities[["sfx"]]))
  expect_false(isTRUE(cap$modalities[["model3d"]]))
  expect_true(isTRUE(unname(cap$adapter_features["vision"])))
  expect_true(isTRUE(unname(cap$adapter_features["tools"])))
  expect_true(isTRUE(unname(cap$adapter_features["reasoning"])))
  expect_equal(cap$model_options$gen_txt, "json")

  cap_text_only <- gen_capabilities("qwencloud", "qwen-max")
  expect_false(isTRUE(unname(cap_text_only$adapter_features["vision"])))

  cap_vl <- gen_capabilities("qwencloud", "qwen3.8-max")
  expect_true(isTRUE(unname(cap_vl$adapter_features["vision"])))

  cap_img <- gen_capabilities("qwencloud", "qwen-image-2.0-pro")
  expect_true(isTRUE(cap_img$image_references$supported))
  expect_equal(cap_img$image_references$max_images, 6L)

  cap_t2i <- gen_capabilities("qwencloud", "qwen-image-plus")
  expect_false(isTRUE(cap_t2i$image_references$supported))

  creds <- gen_credentials(providers = "qwencloud", path = tempfile())$fields
  expect_true(all(c("QWENCLOUD_API_KEY", "DASHSCOPE_API_KEY", "QWENCLOUD_BASE_URL") %in% creds$env))
  base_row <- creds[creds$env == "QWENCLOUD_BASE_URL", , drop = FALSE]
  expect_false(isTRUE(base_row$sensitive))
  expect_equal(base_row$default_value, "https://ap-southeast-1.maas.qwencloudapi.com")
})

test_that("qwencloud base URL normalization strips compatible-mode and api suffixes", {
  withr::local_envvar(QWENCLOUD_BASE_URL = "https://maas.qwencloudapi.com/compatible-mode/v1/")
  expect_equal(genflow:::.qwencloud_base_url(), "https://maas.qwencloudapi.com")

  withr::local_envvar(QWENCLOUD_BASE_URL = "https://dashscope-intl.aliyuncs.com/api/v1")
  expect_equal(genflow:::.qwencloud_base_url(), "https://dashscope-intl.aliyuncs.com")

  withr::local_envvar(QWENCLOUD_BASE_URL = "http://evil.example.com")
  expect_error(genflow:::.qwencloud_base_url(), "Invalid Qwen Cloud base URL")
})

test_that("qwencloud block configuration and model choices expose HappyWan and all modalities", {
  vid_cfg <- gen_block_configuration("gen_video", "qwencloud", "happywan")
  expect_true(vid_cfg$valid)
  expect_equal(vid_cfg$arguments$properties$duration_seconds$minimum, 2L)
  expect_equal(vid_cfg$arguments$properties$duration_seconds$maximum, 45L)
  expect_true(all(c("480p", "720p", "1080p") %in% unlist(vid_cfg$arguments$properties$resolution$enum)))
  expect_true("21:9" %in% unlist(vid_cfg$arguments$properties$aspect_ratio$enum))
  expect_false(isTRUE(vid_cfg$arguments$properties$reference_clip[["x-ui"]]$disabled))
  expect_false(isTRUE(vid_cfg$arguments$properties$reference_sound[["x-ui"]]$disabled))
  expect_true(isTRUE(vid_cfg$arguments$properties$audio[["x-ui"]]$disabled))

  vid_choices <- gen_model_choices("qwencloud", "video.generate", c("reference_clip", "add_img"), directory = tempfile())
  hw <- vid_choices[vid_choices$model == "happywan", , drop = FALSE]
  expect_equal(nrow(hw), 1L)
  expect_true(isTRUE(hw$compatible))
  t2v <- vid_choices[vid_choices$model == "wan2.7-t2v", , drop = FALSE]
  expect_false(isTRUE(t2v$compatible))

  img_choices <- gen_model_choices("qwencloud", "image.generate", "add_img", directory = tempfile())
  expect_true(isTRUE(img_choices$compatible[img_choices$model == "qwen-image-2.0-pro"]))
  expect_true(isTRUE(img_choices$compatible[img_choices$model == "qwen-image-3.0-pro"]))
  expect_false(isTRUE(img_choices$compatible[img_choices$model == "qwen-image-plus"]))

  tts_cfg <- gen_block_configuration("gen_tts", "qwencloud", "qwen3-tts-flash")
  expect_true(tts_cfg$valid)
  expect_true(isTRUE(tts_cfg$arguments$properties$speed[["x-ui"]]$disabled))
  voices <- gen_tts_voices("qwencloud", "qwen3-tts-flash")
  expect_true(all(c("Cherry", "Serena", "Ethan") %in% voices))

  stt_choices <- gen_model_choices("qwencloud", "audio.transcribe", "audio", directory = tempfile())
  expect_true(isTRUE(stt_choices$compatible[stt_choices$model == "qwen3-asr-flash"]))
  expect_equal(genflow:::.stt_default_model("qwencloud"), "qwen3-asr-flash")
})

test_that("qwencloud OSS temporary file upload follows DashScope getPolicy contract", {
  tmp_file <- tempfile(fileext = ".png")
  on.exit(unlink(tmp_file), add = TRUE)
  writeBin(as.raw(c(137, 80, 78, 71, 13, 10, 26, 10)), tmp_file)

  captured_get <- NULL
  captured_post <- NULL
  fake_request <- function(method, path, body = NULL, query = NULL, ...) {
    captured_get <<- list(method = method, path = path, query = query)
    list(data = list(
      upload_host = "https://dashscope-file-mgr.oss-ap-southeast-1.aliyuncs.com",
      upload_dir = "tmp/2026-12-08/user1",
      oss_access_key_id = "LTAI_test",
      policy = "eyJwb2xpY3kiOiJ0ZXN0In0=",
      signature = "sig123",
      x_oss_object_acl = "private",
      x_oss_forbid_overwrite = "true"
    ))
  }
  fake_post <- function(url, form, timeout) {
    captured_post <<- list(url = url, form = form, names = names(form))
    list(status = 200L)
  }

  uri <- genflow:::.qwencloud_upload_file(tmp_file, "happywan", request = fake_request, upload_post = fake_post)
  expect_equal(captured_get$method, "GET")
  expect_equal(captured_get$path, "/api/v1/uploads")
  expect_equal(captured_get$query, list(action = "getPolicy", model = "happywan"))
  expect_equal(captured_post$url, "https://dashscope-file-mgr.oss-ap-southeast-1.aliyuncs.com")
  expect_equal(tail(captured_post$names, 1L), "file")
  expect_equal(captured_post$form$OSSAccessKeyId, "LTAI_test")
  expect_equal(captured_post$form$Signature, "sig123")
  expect_match(uri, "^oss://tmp/2026-12-08/user1/[0-9a-f]+_.*\\.png$")
})

test_that("qwencloud HappyWan video submit, poll, and collect enforce mutual exclusion and async headers", {
  skip_if(any(!nzchar(Sys.which(c("ffmpeg", "ffprobe")))), "ffmpeg/ffprobe unavailable")
  withr::local_envvar(QWENCLOUD_API_KEY = "sk-qwen-test")

  img1 <- tempfile(fileext = ".png")
  img2 <- tempfile(fileext = ".png")
  vid1 <- tempfile(fileext = ".mp4")
  aud1 <- tempfile(fileext = ".wav")
  out_vid <- tempfile(fileext = ".mp4")
  on.exit(unlink(c(img1, img2, vid1, aud1, out_vid)), add = TRUE)

  processx::run("ffmpeg", c("-v", "error", "-y", "-f", "lavfi", "-i", "color=c=red:s=64x64:d=0.1", "-frames:v", "1", img1))
  processx::run("ffmpeg", c("-v", "error", "-y", "-f", "lavfi", "-i", "color=c=blue:s=64x64:d=0.1", "-frames:v", "1", img2))
  processx::run("ffmpeg", c("-v", "error", "-y", "-f", "lavfi", "-i", "color=c=green:s=64x64:d=1", "-c:v", "libx264", "-pix_fmt", "yuv420p", vid1))
  processx::run("ffmpeg", c("-v", "error", "-y", "-f", "lavfi", "-i", "sine=frequency=440:duration=1", aud1))
  processx::run("ffmpeg", c("-v", "error", "-y", "-f", "lavfi", "-i", "color=c=yellow:s=64x64:d=1", "-f", "lavfi", "-i", "sine=frequency=440:duration=1", "-c:v", "libx264", "-pix_fmt", "yuv420p", "-c:a", "aac", "-shortest", out_vid))

  calls <- list()
  fake_request <- function(method, path, body = NULL, query = NULL, async = FALSE, oss_resolve = FALSE, ...) {
    calls[[length(calls) + 1L]] <<- list(method = method, path = path, body = body, async = async, oss_resolve = oss_resolve)
    if (identical(method, "POST")) {
      return(list(output = list(task_id = "hw-task-001", task_status = "PENDING")))
    }
    list(output = list(
      task_id = "hw-task-001",
      task_status = "SUCCEEDED",
      video_url = "https://dashscope-result-sg.oss-ap-southeast-1.aliyuncs.com/out/video.mp4"
    ))
  }
  uploaded <- character()
  fake_upload <- function(path, model, timeout) {
    uploaded <<- c(uploaded, basename(path))
    paste0("oss://tmp/", model, "/", basename(path))
  }

  # 1. Pure first-frame I2V -> uses first_frame type
  r_i2v <- genflow:::.qwencloud_video_submit(
    model = "happywan", prompt = "Slow dolly in",
    image = img1, duration_seconds = 12L, aspect_ratio = "16:9", resolution = "1080p",
    request = fake_request, upload = fake_upload
  )
  expect_equal(r_i2v$service, "qwencloud")
  expect_equal(r_i2v$id, "hw-task-001")
  req1 <- calls[[1L]]
  expect_true(isTRUE(req1$async))
  expect_true(isTRUE(req1$oss_resolve))
  expect_equal(req1$path, "/api/v1/services/aigc/video-generation/video-synthesis")
  expect_equal(req1$body$input$media[[1L]]$type, "first_frame")
  expect_equal(req1$body$parameters$resolution, "1080P")
  expect_equal(req1$body$parameters$ratio, "16:9")
  expect_equal(req1$body$parameters$duration, 12L)
  expect_equal(req1$body$parameters$reference_task_type, "auto")

  # 2. Multi-reference (image + add_img + reference_clip + reference_sound) ->
  #    promotes image to reference_image to avoid mixing first_frame with reference_*!
  r_ref <- genflow:::.qwencloud_video_submit(
    model = "happywan-prime", prompt = "Follow Video1 with Image1 and Image2 and Audio1",
    image = img1, add_img = img2, reference_clip = vid1, reference_sound = aud1,
    duration_seconds = 40L, resolution = "720p",
    request = fake_request, upload = fake_upload
  )
  req2 <- calls[[2L]]
  media_types <- vapply(req2$body$input$media, `[[`, character(1), "type")
  expect_equal(media_types, c("reference_image", "reference_image", "reference_video", "reference_audio"))
  expect_equal(req2$body$parameters$resolution, "720P")
  expect_equal(req2$body$parameters$ratio, "adaptive")
  expect_equal(req2$body$parameters$duration, 40L)

  # 3. Poll -> ready + video_url cached on receipt
  polled <- genflow:::.qwencloud_video_poll(r_ref, request = fake_request)
  expect_equal(polled$state, "ready")
  expect_equal(polled$receipt$video_url, "https://dashscope-result-sg.oss-ap-southeast-1.aliyuncs.com/out/video.mp4")

  # 4. Collect -> downloads via allowed delivery host
  collected_path <- genflow:::.qwencloud_video_file(
    polled$receipt,
    request = fake_request,
    download = function(url, timeout, extension, max_bytes) {
      copy <- tempfile(fileext = ".mp4")
      file.copy(out_vid, copy)
      copy
    }
  )
  on.exit(unlink(collected_path), add = TRUE)
  expect_true(file.exists(collected_path))
})

test_that("qwencloud image, TTS, STT and catalog discovery follow Genflow contracts", {
  skip_if(any(!nzchar(Sys.which(c("ffmpeg", "ffprobe")))), "ffmpeg/ffprobe unavailable")
  withr::local_envvar(QWENCLOUD_API_KEY = "sk-qwen-test")

  # Image generation & multi-reference editing
  png_path <- tempfile(fileext = ".png")
  on.exit(unlink(png_path), add = TRUE)
  processx::run("ffmpeg", c("-v", "error", "-y", "-f", "lavfi", "-i", "color=c=purple:s=64x64:d=0.1", "-frames:v", "1", png_path))
  png_bytes <- readBin(png_path, "raw", n = file.info(png_path)$size)

  img_req <- NULL
  out_dir <- tempfile("qwen-img-")
  dir.create(out_dir, recursive = TRUE)
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  saved_img <- genflow:::.gen_img_qwencloud(
    prompt = "Stylize Image 1",
    model = "qwen-image-2.0-pro",
    h = 1072, y = 1920,
    directory = out_dir,
    label_sanitized = "test_qwen",
    references = list(paste0("data:image/png;base64,", openssl::base64_encode(png_bytes))),
    request = function(method, path, body, ...) {
      img_req <<- list(method = method, path = path, body = body)
      list(output = list(choices = list(list(message = list(content = list(
        list(image = "https://dashscope-result-sg.oss-ap-southeast-1.aliyuncs.com/img/out.png")
      ))))))
    },
    download = function(url, timeout) png_bytes
  )
  expect_true(file.exists(saved_img))
  expect_equal(img_req$path, "/api/v1/services/aigc/multimodal-generation/generation")
  expect_equal(img_req$body$parameters$size, "1920*1072")
  expect_equal(length(img_req$body$input$messages[[1L]]$content), 2L)

  # TTS generation (WAV returned from provider, transcoded to mp3 when requested)
  wav_path <- tempfile(fileext = ".wav")
  on.exit(unlink(wav_path), add = TRUE)
  processx::run("ffmpeg", c("-v", "error", "-y", "-f", "lavfi", "-i", "sine=frequency=440:duration=0.3", wav_path))

  tts_req <- NULL
  tts_out <- genflow:::.tts_qwencloud(
    text = "Olá mundo",
    model = "qwen3-tts-instruct-flash",
    voice = "Serena",
    format = "mp3",
    instructions = "Speak cheerfully",
    request = function(method, path, body, ...) {
      tts_req <<- list(path = path, body = body)
      list(output = list(audio = list(url = "http://dashscope-result-sg.oss-ap-southeast-1.aliyuncs.com/a.wav")))
    },
    download = function(url, timeout, extension, max_bytes) {
      copy <- tempfile(fileext = ".wav")
      file.copy(wav_path, copy)
      copy
    }
  )
  on.exit(unlink(tts_out), add = TRUE)
  expect_true(file.exists(tts_out))
  expect_equal(attr(tts_out, "tts_format"), "mp3")
  expect_equal(tts_req$body$input$voice, "Serena")
  expect_equal(tts_req$body$input$instructions, "Speak cheerfully")

  # STT transcription via OpenAI-compatible input_audio
  stt_req <- NULL
  stt_res <- genflow:::.stt_qwencloud(
    audio_path = wav_path,
    model = "qwen3-asr-flash",
    language = "pt",
    prompt = "Genflow Studio",
    request = function(method, path, body, ...) {
      stt_req <<- list(path = path, body = body)
      list(choices = list(list(message = list(content = "Olá Genflow Studio"))))
    }
  )
  expect_equal(stt_res$text, "Olá Genflow Studio")
  expect_equal(stt_req$path, "/compatible-mode/v1/chat/completions")
  expect_equal(stt_req$body$asr_options$language, "pt")
  expect_equal(stt_req$body$messages[[1L]]$role, "system")
  expect_equal(stt_req$body$messages[[2L]]$content[[1L]]$type, "input_audio")

  # Catalog update merges live discovered models with curated flagship models
  cat_dir <- tempfile("qwen-cat-")
  dir.create(cat_dir, recursive = TRUE)
  on.exit(unlink(cat_dir, recursive = TRUE), add = TRUE)
  df <- genflow:::.update_models_qwencloud(
    directory = cat_dir,
    verbose = FALSE,
    request = function(method, path, ...) {
      expect_equal(path, "/compatible-mode/v1/models")
      list(data = list(
        list(id = "qwen4-max", owned_by = "qwen"),
        list(id = "qwen-custom-next", owned_by = "qwen"),
        list(id = "z-image-turbo", owned_by = "qwen"),
        list(id = "qwen-audio-3.0-asr-flash", owned_by = "qwen"),
        list(id = "qwen3-tts-flash-realtime", owned_by = "qwen")
      ))
    }
  )
  expect_true(file.exists(file.path(cat_dir, "qwencloud.csv")))
  expect_true(all(c("happywan", "happywan-prime", "qwen-image-2.0-pro", "qwen3-tts-flash", "qwen3-asr-flash", "qwen4-max", "qwen-custom-next", "z-image-turbo", "qwen-audio-3.0-asr-flash") %in% df$model))
  expect_equal(sum(df$model == "qwen4-max"), 1L)
  expect_equal(df$type[df$model == "z-image-turbo"], "Image")
  expect_equal(df$type[df$model == "qwen-audio-3.0-asr-flash"], "STT")
  expect_equal(df$type[df$model == "qwen3-tts-flash-realtime"], "Unknown")
  rt_choices <- gen_model_choices("qwencloud", "audio.speak", directory = cat_dir)
  expect_false(isTRUE(rt_choices$compatible[rt_choices$model == "qwen3-tts-flash-realtime"]))
})

test_that("qwencloud text generation builds reasoning_effort and enable_thinking properly", {
  withr::local_envvar(QWENCLOUD_API_KEY = "sk-qwen-test")
  captured <- NULL
  testthat::local_mocked_bindings(
    POST = function(url, ..., body = NULL, encode = NULL, config = NULL) {
      captured <<- list(url = url, body = jsonlite::fromJSON(body, simplifyVector = FALSE))
      structure(list(
        url = url,
        status_code = 200L,
        headers = list(`content-type` = "application/json"),
        content = charToRaw('{"choices":[{"message":{"role":"assistant","content":"Resposta Qwen"}}],"usage":{"prompt_tokens":10,"completion_tokens":5,"total_tokens":15}}')
      ), class = "response")
    },
    .package = "httr"
  )

  res <- gen_txt("Explique o HappyWan", service = "qwencloud", model = "qwen3.8-max", reasoning = "high", persist = FALSE)
  expect_equal(res$status_api, "SUCCESS")
  expect_equal(res$response_value, "Resposta Qwen")
  expect_equal(captured$url, "https://ap-southeast-1.maas.qwencloudapi.com/compatible-mode/v1/chat/completions")
  expect_true(isTRUE(captured$body$enable_thinking))
  expect_equal(captured$body$reasoning_effort, "high")

  res_off <- gen_txt("Sem pensar", service = "qwencloud", model = "qwen3.8-max", reasoning = "none", persist = FALSE)
  expect_equal(res_off$status_api, "SUCCESS")
  expect_false(isTRUE(captured$body$enable_thinking))
  expect_null(captured$body$reasoning_effort)
})

test_that("Qwen Cloud auto-routes sk-sp- Token Plan keys and uses inline media URIs", {
  old_key <- Sys.getenv("QWENCLOUD_API_KEY", unset = NA_character_)
  old_url <- Sys.getenv("QWENCLOUD_BASE_URL", unset = NA_character_)
  on.exit({
    if (is.na(old_key)) Sys.unsetenv("QWENCLOUD_API_KEY") else Sys.setenv(QWENCLOUD_API_KEY = old_key)
    if (is.na(old_url)) Sys.unsetenv("QWENCLOUD_BASE_URL") else Sys.setenv(QWENCLOUD_BASE_URL = old_url)
  }, add = TRUE)

  Sys.setenv(QWENCLOUD_API_KEY = "sk-sp-test-token-plan-key")
  Sys.unsetenv("QWENCLOUD_BASE_URL")
  expect_true(genflow:::.qwencloud_is_token_plan_key())
  expect_equal(genflow:::.qwencloud_base_url(), "https://token-plan.maas.qwencloudapi.com")
  expect_true(genflow:::.qwencloud_use_inline_media())

  # Explicit QWENCLOUD_BASE_URL still wins over auto-routing
  Sys.setenv(QWENCLOUD_BASE_URL = "https://token-plan.ap-southeast-1.maas.aliyuncs.com/compatible-mode/v1")
  expect_equal(genflow:::.qwencloud_base_url(), "https://token-plan.ap-southeast-1.maas.aliyuncs.com")

  # Standard sk- keys still default to the PAYG Singapore gateway
  Sys.setenv(QWENCLOUD_API_KEY = "sk-standard-payg-key")
  Sys.unsetenv("QWENCLOUD_BASE_URL")
  expect_false(genflow:::.qwencloud_is_token_plan_key())
  expect_equal(genflow:::.qwencloud_base_url(), "https://ap-southeast-1.maas.qwencloudapi.com")
  expect_false(genflow:::.qwencloud_use_inline_media())

  # Inline media staging encodes local image + audio as data URIs without OSS header
  Sys.setenv(QWENCLOUD_API_KEY = "sk-sp-test-token-plan-key")
  img_tmp <- tempfile(fileext = ".png")
  aud_tmp <- tempfile(fileext = ".wav")
  on.exit(unlink(c(img_tmp, aud_tmp)), add = TRUE)
  writeBin(as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a)), img_tmp)
  writeBin(c(charToRaw("RIFF"), as.raw(rep(0, 4)), charToRaw("WAVE")), aud_tmp)

  captured <- NULL
  mock_request <- function(method, path, body = NULL, query = NULL, timeout = 60,
                           async = FALSE, oss_resolve = FALSE, stage = "inference", expected = 200L) {
    captured <<- list(path = path, body = body, oss_resolve = oss_resolve)
    list(output = list(task_id = "tp-task-1"))
  }

  local_mocked_bindings(
    .gen_video_probe = function(path, kind, timeout) list(duration_seconds = 5, width = 1280, height = 720),
    .package = "genflow"
  )

  receipt <- genflow:::.qwencloud_video_submit(
    prompt = "Floquinho fala com a voz de Audio1",
    model = "happywan",
    image = img_tmp,
    reference_sound = aud_tmp,
    resolution = "720p",
    aspect_ratio = "16:9",
    duration_seconds = 5,
    request = mock_request
  )
  expect_equal(receipt$id, "tp-task-1")
  expect_false(isTRUE(captured$oss_resolve))
  expect_equal(length(captured$body$input$media), 2L)
  expect_equal(captured$body$input$media[[1L]]$type, "reference_image")
  expect_true(startsWith(captured$body$input$media[[1L]]$url, "data:image/png;base64,"))
  expect_equal(captured$body$input$media[[2L]]$type, "reference_audio")
  expect_true(startsWith(captured$body$input$media[[2L]]$url, "data:audio/wav;base64,"))
})
