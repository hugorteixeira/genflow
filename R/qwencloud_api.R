# Qwen Cloud / Alibaba Cloud Model Studio (DashScope) transport adapters.
# Base origin defaults to Qwen Cloud Singapore and can be overridden via
# QWENCLOUD_BASE_URL (or DASHSCOPE_BASE_URL) to target regional, workspace, or
# token-plan gateways without changing model identifiers.

.QWENCLOUD_DEFAULT_BASE_URL <- "https://ap-southeast-1.maas.qwencloudapi.com"
.QWENCLOUD_TOKEN_PLAN_BASE_URL <- "https://token-plan.maas.qwencloudapi.com"
.QWENCLOUD_TEXT_DEFAULT_MODEL <- "qwen3.5-plus"
.QWENCLOUD_IMAGE_DEFAULT_MODEL <- "qwen-image-2.0-pro"
.QWENCLOUD_VIDEO_DEFAULT_MODEL <- "happywan"
.QWENCLOUD_TTS_DEFAULT_MODEL <- "qwen3-tts-flash"
.QWENCLOUD_STT_DEFAULT_MODEL <- "qwen3-asr-flash"

.QWENCLOUD_TTS_VOICES <- c(
  "Cherry", "Serena", "Ethan", "Chelsie", "Vivian", "Ryan", "Aiden",
  "Bella", "Jennifer", "Katerina", "Dylan", "Eric", "Marcus", "Peter",
  "Sohee", "Ono Anna", "Sonrisa", "Andre", "Dolce", "Lenn", "Emilien",
  "Momo", "Moon", "Maia", "Kai", "Mia", "Mochi", "Neil", "Elias",
  "Arthur", "Stella"
)

.qwencloud_api_key <- function() {
  .genflow_first_env(c("QWENCLOUD_API_KEY", "DASHSCOPE_API_KEY"))
}

.qwencloud_require_key <- function() {
  key <- .qwencloud_api_key()
  if (!nzchar(key)) {
    .gen_stop("missing_credential", params = list(credential = "QWENCLOUD_API_KEY"), stage = "preflight")
  }
  key
}

.qwencloud_is_token_plan_key <- function(key = .qwencloud_api_key()) {
  .gen_scalar(key) && startsWith(trimws(as.character(key)[[1L]]), "sk-sp-")
}

.qwencloud_base_url <- function() {
  default_url <- if (.qwencloud_is_token_plan_key()) {
    .QWENCLOUD_TOKEN_PLAN_BASE_URL
  } else {
    .QWENCLOUD_DEFAULT_BASE_URL
  }
  raw <- .genflow_first_env(c("QWENCLOUD_BASE_URL", "DASHSCOPE_BASE_URL"), default_url)
  url <- sub("/+$", "", trimws(raw))
  url <- sub("/(compatible-mode/v1|compatible-mode|api/v1|v1)$", "", url, ignore.case = TRUE)
  url <- sub("/+$", "", url)
  parsed <- tryCatch(httr::parse_url(url), error = function(e) NULL)
  local_http <- is.list(parsed) && identical(parsed$scheme, "http") &&
    isTRUE(parsed$hostname %in% c("127.0.0.1", "localhost"))
  valid <- is.list(parsed) && nzchar(parsed$hostname %||% "") &&
    (identical(parsed$scheme, "https") || local_http) &&
    !length(parsed$username) && !length(parsed$password)
  if (!valid) stop("Invalid Qwen Cloud base URL.", call. = FALSE)
  url
}

.qwencloud_allowed_url <- function(url, allow_http = FALSE) {
  if (!.gen_scalar(url) || !nzchar(url)) return(FALSE)
  parsed <- tryCatch(httr::parse_url(url), error = function(e) NULL)
  if (!is.list(parsed) || !nzchar(parsed$hostname %||% "") ||
      length(parsed$username) || length(parsed$password)) {
    return(FALSE)
  }
  host <- tolower(parsed$hostname)
  base_parsed <- tryCatch(httr::parse_url(.qwencloud_base_url()), error = function(e) NULL)
  base_host <- if (is.list(base_parsed)) tolower(base_parsed$hostname %||% "") else ""
  local_ok <- host %in% c("127.0.0.1", "localhost") && identical(host, base_host)
  if (local_ok && parsed$scheme %in% c("http", "https")) return(TRUE)
  allowed_hosts <- unique(c(
    "aliyuncs.com", "qwencloudapi.com", "qwencloud.com",
    "qianwenaiapi.com", "qianwenai.com", "alicdn.com",
    if (nzchar(base_host)) base_host
  ))
  host_ok <- any(vapply(allowed_hosts, function(h) {
    identical(host, h) || endsWith(host, paste0(".", h))
  }, logical(1)))
  scheme_ok <- identical(parsed$scheme, "https") || (isTRUE(allow_http) && identical(parsed$scheme, "http"))
  isTRUE(host_ok && scheme_ok)
}

.qwencloud_request <- function(method,
                               path,
                               body = NULL,
                               query = NULL,
                               timeout = 60,
                               async = FALSE,
                               oss_resolve = FALSE,
                               stage = "inference",
                               expected = c(200L, 201L, 202L)) {
  key <- .qwencloud_require_key()
  url <- paste0(.qwencloud_base_url(), path)
  header_args <- list(Authorization = paste("Bearer", key))
  if (identical(toupper(method), "POST")) header_args[["Content-Type"]] <- "application/json"
  if (isTRUE(async)) header_args[["X-DashScope-Async"]] <- "enable"
  if (isTRUE(oss_resolve)) header_args[["X-DashScope-OssResourceResolve"]] <- "enable"
  headers <- do.call(httr::add_headers, header_args)
  args <- list(
    url = url,
    headers,
    httr::timeout(timeout),
    httr::config(followlocation = FALSE, maxfilesize = 200 * 1024^2)
  )
  if (length(query)) args$query <- query
  if (identical(toupper(method), "POST")) {
    args$body <- jsonlite::toJSON(body, auto_unbox = TRUE, null = "null")
    args$encode <- "raw"
  }
  response <- do.call(if (identical(toupper(method), "GET")) httr::GET else httr::POST, args)
  .gen_provider_check(response, expected = expected, stage = stage)
  parsed <- .gen_provider_body(response, max_bytes = 200 * 1024^2)
  if (!is.list(parsed) || !length(parsed)) {
    .gen_stop("provider_response_invalid", stage = stage, outcome = if (stage == "poll") "unknown" else "failed")
  }
  code <- parsed$code
  if (.gen_scalar(code) && nzchar(code) && !identical(code, "200")) {
    .gen_stop(.gen_provider_http_error(400L, parsed, stage = stage))
  }
  parsed
}

.qwencloud_download_file <- function(url, timeout = 300, extension = "mp4", max_bytes = 512 * 1024^2) {
  if (!.qwencloud_allowed_url(url, allow_http = TRUE)) {
    stop("Download URL is outside Qwen Cloud delivery hosts.", call. = FALSE)
  }
  path <- tempfile("genflow-qwencloud-", fileext = paste0(".", extension))
  success <- FALSE
  on.exit(if (!success && file.exists(path)) unlink(path), add = TRUE)
  response <- httr::GET(
    url,
    httr::write_disk(path, overwrite = TRUE),
    httr::timeout(timeout),
    httr::config(followlocation = FALSE, maxfilesize = max_bytes)
  )
  .gen_provider_check(response, expected = 200L, stage = "download")
  success <- TRUE
  path
}

.qwencloud_download_bytes <- function(url, timeout = 300) {
  path <- .qwencloud_download_file(url, timeout = timeout, extension = "bin", max_bytes = .gen_image_limit)
  on.exit(if (file.exists(path)) unlink(path), add = TRUE)
  .gen_image_read_file(path)
}

.qwencloud_file_data_uri <- function(path, kind = "image") {
  if (!.gen_scalar(path) || !file.exists(path) || isTRUE(file.info(path)$isdir)) {
    stop("Local media file not found for Qwen Cloud encoding.", call. = FALSE)
  }
  size <- file.info(path)$size
  if (is.na(size) || size <= 0) {
    stop("Local media file is empty: ", path, call. = FALSE)
  }
  ext <- tolower(tools::file_ext(path))
  mime <- if (identical(kind, "audio")) {
    fmt <- .gen_audio_magic_format(path) %||% .gen_audio_normalize_format(ext) %||% "wav"
    .gen_audio_format_content_type(fmt)
  } else if (identical(kind, "video")) {
    switch(ext, mp4 = "video/mp4", mov = "video/quicktime", webm = "video/webm", mkv = "video/x-matroska", "video/mp4")
  } else {
    switch(ext, png = "image/png", jpg = "image/jpeg", jpeg = "image/jpeg", webp = "image/webp", gif = "image/gif", "image/png")
  }
  raw_bytes <- readBin(path, "raw", n = size)
  paste0("data:", mime, ";base64,", openssl::base64_encode(raw_bytes))
}

.qwencloud_use_inline_media <- function() {
  .qwencloud_is_token_plan_key() || grepl("token-plan", .qwencloud_base_url(), ignore.case = TRUE)
}

# Upload a local media file to DashScope temporary OSS storage (valid 48h, bound
# to the selected model). Subsequent API calls pass X-DashScope-OssResourceResolve: enable.
.qwencloud_upload_file <- function(path,
                                   model,
                                   timeout = 120,
                                   request = .qwencloud_request,
                                   upload_post = NULL) {
  if (!.gen_scalar(path) || !file.exists(path) || isTRUE(file.info(path)$isdir)) {
    stop("Local media file not found for Qwen Cloud upload.", call. = FALSE)
  }
  policy_resp <- request(
    "GET",
    "/api/v1/uploads",
    query = list(action = "getPolicy", model = model),
    timeout = min(timeout, 60),
    stage = "submit",
    expected = 200L
  )
  data <- policy_resp$data
  if (!is.list(data) ||
      !.gen_scalar(data$upload_host) || !.gen_scalar(data$upload_dir) ||
      !.gen_scalar(data$oss_access_key_id) || !.gen_scalar(data$policy) ||
      !.gen_scalar(data$signature)) {
    .gen_stop("provider_response_invalid", stage = "submit", outcome = "not_started")
  }
  if (!.qwencloud_allowed_url(data$upload_host, allow_http = FALSE)) {
    stop("Qwen Cloud upload host is outside allowed delivery domains.", call. = FALSE)
  }
  safe_name <- gsub("[^A-Za-z0-9._-]", "_", basename(path))
  if (!nzchar(safe_name)) safe_name <- "asset.bin"
  salt <- substr(as.character(openssl::sha256(charToRaw(paste(safe_name, Sys.getpid(), format(Sys.time(), "%Y%m%d%H%M%OS6"))))), 1L, 12L)
  key <- paste0(sub("/+$", "", data$upload_dir), "/", salt, "_", safe_name)
  form <- list(
    OSSAccessKeyId = as.character(data$oss_access_key_id)[[1L]],
    Signature = as.character(data$signature)[[1L]],
    policy = as.character(data$policy)[[1L]]
  )
  if (.gen_scalar(data$x_oss_object_acl) && nzchar(data$x_oss_object_acl)) {
    form[["x-oss-object-acl"]] <- as.character(data$x_oss_object_acl)[[1L]]
  }
  if (!is.null(data$x_oss_forbid_overwrite)) {
    form[["x-oss-forbid-overwrite"]] <- tolower(as.character(data$x_oss_forbid_overwrite)[[1L]])
  }
  form$key <- key
  form$success_action_status <- "200"
  form$file <- httr::upload_file(path)

  resp <- if (is.function(upload_post)) {
    upload_post(data$upload_host, form, timeout)
  } else {
    httr::POST(
      data$upload_host,
      body = form,
      encode = "multipart",
      httr::timeout(timeout),
      httr::config(followlocation = FALSE)
    )
  }
  .gen_provider_check(resp, expected = c(200L, 201L, 204L), stage = "submit")
  paste0("oss://", key)
}

# --- Text & Multimodal Chat (OpenAI-compatible) ------------------------------

.qwencloud_resolve_model <- function(model, timeout_secs = 10) {
  model_chr <- trimws(as.character(model %||% "")[1])
  if (nzchar(model_chr) && !identical(model_chr, "gpt-5-mini")) {
    return(model_chr)
  }
  configured <- .genflow_first_env(c("QWENCLOUD_MODEL", "DASHSCOPE_MODEL"))
  if (nzchar(configured)) return(configured)
  .QWENCLOUD_TEXT_DEFAULT_MODEL
}

.gen_txt_qwencloud <- function(prompt,
                               model,
                               temp_v,
                               reasoning,
                               add_img,
                               tools = FALSE,
                               my_tools = NULL,
                               plugins = NULL,
                               timeout_secs = 80,
                               model_options = list(),
                               attachments = list()) {
  api_key <- .qwencloud_require_key()
  model <- .qwencloud_resolve_model(model, timeout_secs = timeout_secs)
  if (!is.null(plugins)) {
    warning("`plugins` is currently ignored for service = 'qwencloud'.")
  }

  api_url <- paste0(.qwencloud_base_url(), "/compatible-mode/v1/chat/completions")
  initial_message <- list(role = "user", content = .gen_text_user_content(prompt, add_img))
  if (length(attachments)) {
    initial_message$content <- c(
      list(list(type = "text", text = prompt)),
      .gen_text_image_parts(add_img),
      attachments
    )
  }

  body <- list(
    model = model,
    messages = list(initial_message),
    temperature = temp_v
  )
  if (!is.null(reasoning)) {
    effort <- tolower(trimws(as.character(reasoning)[[1L]]))
    if (effort %in% c("none", "off")) {
      body$enable_thinking <- FALSE
    } else if (nzchar(effort)) {
      body$enable_thinking <- TRUE
      body$reasoning_effort <- effort
    }
  }
  if (isTRUE(tools)) {
    tools_payload <- .text_normalize_tools_payload(my_tools)
    if (!is.null(tools_payload)) {
      body$tools <- tools_payload
      body$tool_choice <- "auto"
    }
  }

  body <- .gen_model_payload(body, model_options)

  headers <- httr::add_headers(
    "Content-Type" = "application/json",
    "Authorization" = paste("Bearer", api_key)
  )

  response <- tryCatch(
    httr::POST(
      url = api_url,
      headers,
      body = jsonlite::toJSON(body, auto_unbox = TRUE, null = "null"),
      encode = "raw",
      config = httr::timeout(timeout_secs)
    ),
    error = function(e) {
      err_msg <- conditionMessage(e)
      if (grepl("Timeout was reached|Operation timed out", err_msg, ignore.case = TRUE)) {
        warning(paste("HTTR timeout in .gen_txt_qwencloud after", timeout_secs, "seconds:", err_msg))
        return(paste0("TIMEOUT_ERRORR_HTTR: API call exceeded ", timeout_secs, " seconds."))
      }
      warning(paste("HTTR error in .gen_txt_qwencloud:", err_msg))
      paste0("HTTR_ERRORR: ", err_msg)
    }
  )

  if (is.character(response) && (startsWith(response, "TIMEOUT_ERRORR_HTTR:") || startsWith(response, "HTTR_ERRORR:"))) {
    return(response)
  }
  if (httr::http_status(response)$category != "Success") {
    return(.genflow_provider_failure(.gen_provider_http_error(httr::status_code(response), .gen_provider_body(response))))
  }
  result <- .gen_provider_json(response)
  .genflow_chat_result(result)
}

# --- Image Generation & Editing ----------------------------------------------

.qwencloud_image_size <- function(width, height, model = .QWENCLOUD_IMAGE_DEFAULT_MODEL) {
  w <- suppressWarnings(as.numeric(width)[[1L]])
  h <- suppressWarnings(as.numeric(height)[[1L]])
  if (!is.finite(w) || !is.finite(h) || w <= 0 || h <= 0) {
    stop("Qwen Cloud image dimensions must be positive numbers.", call. = FALSE)
  }
  model_l <- tolower(trimws(as.character(model %||% "")[[1L]]))
  if (model_l %in% c("qwen-image", "qwen-image-plus", "qwen-image-max")) {
    presets <- data.frame(
      size = c("1664*928", "1472*1140", "1328*1328", "1140*1472", "928*1664"),
      ratio = c(1664 / 928, 1472 / 1140, 1, 1140 / 1472, 928 / 1664),
      stringsAsFactors = FALSE
    )
    return(presets$size[[which.min(abs(log(presets$ratio) - log(w / h)))]])
  }
  # Qwen-Image 2.0/2.1/3.0 & Wan 2.7 Image accept flexible W*H in [512, 2048].
  scale <- 1
  if (max(w, h) > 2048) scale <- 2048 / max(w, h)
  if (min(w * scale, h * scale) < 512) scale <- 512 / min(w, h)
  w_out <- as.integer(min(2048, max(512, round((w * scale) / 16) * 16)))
  h_out <- as.integer(min(2048, max(512, round((h * scale) / 16) * 16)))
  paste0(w_out, "*", h_out)
}

.qwencloud_extract_image_sources <- function(reply) {
  sources <- list()
  choices <- reply$output$choices
  if (is.list(choices) && length(choices)) {
    content <- choices[[1L]]$message$content %||% list()
    for (part in content) {
      if (is.list(part) && .gen_scalar(part$image) && nzchar(part$image)) {
        sources[[length(sources) + 1L]] <- .gen_image_source(part$image)
      }
    }
  }
  if (!length(sources) && is.list(reply$output$results) && length(reply$output$results)) {
    for (item in reply$output$results) {
      if (is.list(item) && .gen_scalar(item$url) && nzchar(item$url)) {
        sources[[length(sources) + 1L]] <- .gen_image_source(item$url)
      }
    }
  }
  if (!length(sources) && is.list(reply$data) && length(reply$data)) {
    sources <- lapply(reply$data, .gen_image_source)
  }
  sources
}

.gen_img_qwencloud <- function(prompt,
                               model = .QWENCLOUD_IMAGE_DEFAULT_MODEL,
                               temp = NULL,
                               steps = NULL,
                               h = 1072,
                               y = 1920,
                               directory = NULL,
                               label_sanitized = NULL,
                               references = list(),
                               budget = .gen_image_budget(600),
                               request = .qwencloud_request,
                               download = .qwencloud_download_bytes) {
  .qwencloud_require_key()
  size_str <- .qwencloud_image_size(width = y, height = h, model = model)
  content <- c(
    lapply(references, function(uri) list(image = uri)),
    list(list(text = prompt))
  )
  body <- list(
    model = model,
    input = list(
      messages = list(list(role = "user", content = content))
    ),
    parameters = list(
      size = size_str,
      n = 1L,
      watermark = FALSE
    )
  )
  reply <- request(
    "POST",
    "/api/v1/services/aigc/multimodal-generation/generation",
    body = body,
    timeout = budget(),
    stage = "inference",
    expected = c(200L, 201L)
  )
  sources <- .qwencloud_extract_image_sources(reply)
  if (!length(sources)) {
    .gen_stop("provider_response_invalid", stage = "output_validation", outcome = "succeeded")
  }
  .gen_image_publish(
    .gen_image_receipt(sources, "qwencloud", model, h, y, list(size = size_str)),
    directory,
    label_sanitized,
    budget,
    download = download
  )
}

# --- Video Generation (Async submit / poll / collect) ------------------------

.qwencloud_video_size <- function(resolution = NULL, aspect_ratio = NULL) {
  res <- tolower(trimws(as.character(resolution %||% "720p")[[1L]]))
  ratio <- trimws(as.character(aspect_ratio %||% "16:9")[[1L]])
  table <- list(
    `480p` = c(`16:9` = "832*480", `9:16` = "480*832", `1:1` = "624*624", `4:3` = "704*544", `3:4` = "544*704"),
    `720p` = c(`16:9` = "1280*720", `9:16` = "720*1280", `1:1` = "960*960", `4:3` = "1088*832", `3:4` = "832*1088"),
    `1080p` = c(`16:9` = "1920*1080", `9:16` = "1080*1920", `1:1` = "1440*1440", `4:3` = "1632*1248", `3:4` = "1248*1632")
  )
  tier <- table[[res]] %||% table[["720p"]]
  unname(tier[ratio] %||% tier[["16:9"]])
}

.qwencloud_video_submit <- function(model,
                                    prompt,
                                    image = NULL,
                                    source_video = NULL,
                                    budget = .gen_image_budget(120),
                                    reference_clip = NULL,
                                    reference_sound = NULL,
                                    add_img = NULL,
                                    duration_seconds = NULL,
                                    aspect_ratio = NULL,
                                    resolution = NULL,
                                    request = .qwencloud_request,
                                    upload = .qwencloud_upload_file) {
  .qwencloud_require_key()
  extra_imgs <- if (is.null(add_img)) character() else as.character(unlist(add_img, use.names = FALSE))
  files <- Filter(Negate(is.null), list(
    image = image,
    add_img = if (length(extra_imgs)) extra_imgs else NULL,
    source_video = source_video,
    reference_clip = reference_clip,
    reference_sound = reference_sound
  ))
  routes <- Filter(function(r) identical(r$operation, "video.generate") && !is.null(r$transport), gen_model_routes("qwencloud", model))
  eligible <- Filter(function(r) .gen_match_routes(list(r), "video.generate", rep(names(files), lengths(files)), TRUE)$compatible, routes)
  if (!length(eligible)) stop("Unsupported video inputs for Qwen Cloud model: ", model, call. = FALSE)
  limits <- eligible[[1L]]$limits %||% list()

  images_total <- length(unlist(files$image)) + length(extra_imgs)
  videos_total <- length(unlist(files$source_video)) + length(unlist(files$reference_clip))
  if (!is.null(limits$max_images) && images_total > limits$max_images) {
    stop(sprintf("This model accepts at most %d reference images.", limits$max_images), call. = FALSE)
  }
  if (!is.null(limits$max_videos) && videos_total > limits$max_videos) {
    stop(sprintf("This model accepts at most %d reference videos.", limits$max_videos), call. = FALSE)
  }

  used_oss <- FALSE
  stage_media <- function(path, kind) {
    if (.gen_scalar(path) && grepl("^(https?://|oss://|data:)", path, ignore.case = TRUE)) {
      if (startsWith(path, "oss://")) used_oss <<- TRUE
      return(path)
    }
    meta <- .gen_video_probe(path, kind, budget())
    if (kind == "video") {
      if (!is.null(limits$max_video_seconds) && meta$duration_seconds > limits$max_video_seconds + 0.05) {
        stop(sprintf("Video input (%.1fs) exceeds the maximum allowed by this model (%ss).", meta$duration_seconds, limits$max_video_seconds), call. = FALSE)
      }
    }
    if (identical(upload, .qwencloud_upload_file) && .qwencloud_use_inline_media()) {
      return(.qwencloud_file_data_uri(path, kind))
    }
    uri <- upload(path, model, budget())
    if (startsWith(uri, "oss://")) used_oss <<- TRUE
    uri
  }

  model_l <- tolower(model)
  is_happywan <- grepl("^happywan", model_l)
  is_media_array <- is_happywan || grepl("^(wan2\\.7-(r2v|i2v)|wan2\\.6-r2v|wan3\\.0)", model_l)
  is_wan26_i2v <- grepl("^wan2\\.6-i2v", model_l)
  is_wan26_t2v <- identical(model_l, "wan2.6-t2v")

  input <- list(prompt = prompt)
  parameters <- list(watermark = FALSE)

  if (is_media_array) {
    media <- list()
    has_refs <- length(extra_imgs) > 0L || !is.null(source_video) || !is.null(reference_clip) || !is.null(reference_sound)
    # HappyWan forbids mixing first_frame with reference_* entries in the same media list.
    if (!is.null(image)) {
      img_type <- if (has_refs) "reference_image" else "first_frame"
      media[[length(media) + 1L]] <- list(type = img_type, url = stage_media(image, "image"))
    }
    for (img_path in extra_imgs) {
      media[[length(media) + 1L]] <- list(type = "reference_image", url = stage_media(img_path, "image"))
    }
    for (vid_path in c(if (!is.null(source_video)) source_video, if (!is.null(reference_clip)) reference_clip)) {
      media[[length(media) + 1L]] <- list(type = "reference_video", url = stage_media(vid_path, "video"))
    }
    if (!is.null(reference_sound)) {
      media[[length(media) + 1L]] <- list(type = "reference_audio", url = stage_media(reference_sound, "audio"))
    }
    if (length(media)) input$media <- media

    if (is_happywan) {
      parameters$reference_task_type <- "auto"
      parameters$resolution <- toupper(resolution %||% "1080p")
      parameters$ratio <- aspect_ratio %||% "adaptive"
    } else {
      parameters$resolution <- toupper(resolution %||% "720p")
      if (!is.null(aspect_ratio)) parameters$ratio <- aspect_ratio
    }
    if (!is.null(duration_seconds)) parameters$duration <- as.integer(duration_seconds)
  } else if (is_wan26_i2v) {
    if (!is.null(image)) input$img_url <- stage_media(image, "image")
    if (!is.null(reference_sound)) input$audio_url <- stage_media(reference_sound, "audio")
    parameters$resolution <- toupper(resolution %||% "720p")
    if (!is.null(duration_seconds)) parameters$duration <- as.integer(duration_seconds)
  } else {
    if (is_wan26_t2v) {
      parameters$size <- .qwencloud_video_size(resolution, aspect_ratio)
    } else {
      parameters$resolution <- toupper(resolution %||% "720p")
      if (!is.null(aspect_ratio)) parameters$ratio <- aspect_ratio
    }
    if (!is.null(duration_seconds)) parameters$duration <- as.integer(duration_seconds)
  }

  reply <- request(
    "POST",
    "/api/v1/services/aigc/video-generation/video-synthesis",
    body = list(model = model, input = input, parameters = parameters),
    timeout = budget(),
    async = TRUE,
    oss_resolve = used_oss,
    stage = "submit",
    expected = c(200L, 201L, 202L)
  )
  task_id <- reply$output$task_id
  if (!.gen_scalar(task_id) || !nzchar(task_id)) {
    .gen_stop("provider_response_invalid", stage = "submit", outcome = "unknown")
  }
  .gen_video_check_receipt(list(
    schema_version = 1L,
    service = "qwencloud",
    model = model,
    id = task_id
  ))
}

.qwencloud_video_poll <- function(receipt, timeout = 60, request = .qwencloud_request) {
  r <- .gen_video_check_receipt(receipt)
  reply <- request(
    "GET",
    paste0("/api/v1/tasks/", r$id),
    timeout = timeout,
    stage = "poll",
    expected = 200L
  )
  status <- toupper(trimws(as.character(reply$output$task_status %||% "")[[1L]]))
  state <- switch(
    status,
    PENDING = "pending",
    RUNNING = "pending",
    SUSPENDED = "pending",
    SUCCEEDED = "ready",
    FAILED = "failed",
    CANCELED = "failed",
    CANCELLED = "failed",
    UNKNOWN = "failed",
    stop("Unexpected Qwen Cloud video task status: ", status, call. = FALSE)
  )
  video_url <- reply$output$video_url %||% reply$output$file_url
  if (identical(state, "ready") && .gen_scalar(video_url) && nzchar(video_url)) {
    r$video_url <- video_url
  }
  list(state = state, receipt = r)
}

.qwencloud_video_file <- function(receipt,
                                  budget = .gen_image_budget(300),
                                  request = .qwencloud_request,
                                  download = .qwencloud_download_file) {
  r <- .gen_video_check_receipt(receipt)
  url <- r$video_url
  if (!.gen_scalar(url) || !nzchar(url)) {
    reply <- request(
      "GET",
      paste0("/api/v1/tasks/", r$id),
      timeout = budget(),
      stage = "poll",
      expected = 200L
    )
    status <- toupper(trimws(as.character(reply$output$task_status %||% "")[[1L]]))
    if (!identical(status, "SUCCEEDED")) stop("Video is not ready.", call. = FALSE)
    url <- reply$output$video_url %||% reply$output$file_url
  }
  if (!.gen_scalar(url) || !nzchar(url)) {
    .gen_stop("provider_response_invalid", stage = "download", outcome = "succeeded")
  }
  download(url, timeout = budget(), extension = "mp4", max_bytes = 512 * 1024^2)
}

# --- Text-to-Speech (TTS) ----------------------------------------------------

.tts_qwencloud <- function(text,
                           model = .QWENCLOUD_TTS_DEFAULT_MODEL,
                           voice = NULL,
                           format = "mp3",
                           speed = 1,
                           instructions = NULL,
                           timeout_secs = 240,
                           request = .qwencloud_request,
                           download = .qwencloud_download_file) {
  .qwencloud_require_key()
  .gen_sound_tools()
  budget <- .gen_image_budget(timeout_secs)
  voice_val <- if (.gen_scalar(voice) && nzchar(trimws(voice))) trimws(voice) else .QWENCLOUD_TTS_VOICES[[1L]]
  input <- list(
    text = text,
    voice = voice_val,
    language_type = "Auto"
  )
  if (!is.null(instructions) && .gen_scalar(instructions) && nzchar(trimws(instructions))) {
    input$instructions <- trimws(instructions)
  }
  reply <- request(
    "POST",
    "/api/v1/services/aigc/multimodal-generation/generation",
    body = list(model = model, input = input),
    timeout = budget(),
    stage = "inference",
    expected = c(200L, 201L)
  )
  audio_obj <- if (is.list(reply$output$audio)) reply$output$audio else list()
  audio_b64 <- audio_obj$data %||% ""
  audio_url <- audio_obj$url %||% reply$output$audio_url %||% ""

  tmp <- NULL
  if (.gen_scalar(audio_b64) && nzchar(audio_b64)) {
    raw_bytes <- tryCatch(openssl::base64_decode(audio_b64), error = function(e) raw())
    if (!length(raw_bytes)) .gen_stop("sound_invalid", stage = "output_validation", outcome = "succeeded")
    tmp <- tempfile("genflow-qwencloud-tts-", fileext = ".wav")
    writeBin(raw_bytes, tmp)
  } else if (.gen_scalar(audio_url) && nzchar(audio_url)) {
    tmp <- download(audio_url, timeout = budget(), extension = "wav", max_bytes = 100 * 1024^2)
  } else {
    .gen_stop("sound_invalid", stage = "output_validation", outcome = "succeeded")
  }

  keep_tmp <- FALSE
  on.exit(if (!keep_tmp && !is.null(tmp) && file.exists(tmp)) try(unlink(tmp), silent = TRUE), add = TRUE)

  actual_format <- .gen_audio_magic_format(tmp)
  if (is.null(actual_format)) {
    .gen_stop("sound_invalid", stage = "output_validation", outcome = "succeeded")
  }
  if (identical(format, actual_format)) {
    tagged <- .tts_tag_audio_path(tmp, fallback_format = actual_format)
    keep_tmp <- TRUE
    return(tagged)
  }

  out <- tempfile("genflow-qwencloud-tts-", fileext = paste0(".", format))
  encoding <- if (identical(format, "pcm")) {
    c("-f", "s16le")
  } else if (identical(format, "opus")) {
    c("-c:a", "libopus")
  } else {
    character()
  }
  res <- processx::run("ffmpeg", c("-v", "error", "-nostdin", "-y", "-i", tmp, encoding, out),
                       timeout = budget(), error_on_status = FALSE)
  if (res$status != 0L || !file.exists(out) || isTRUE(file.info(out)$size <= 0)) {
    if (file.exists(out)) unlink(out)
    .gen_stop("sound_invalid", stage = "output_validation", outcome = "succeeded")
  }
  .tts_tag_audio_path(out, fallback_format = format)
}

# --- Speech-to-Text (ASR) ----------------------------------------------------

.stt_qwencloud <- function(audio_path,
                           model = NULL,
                           language = NULL,
                           prompt = NULL,
                           timeout_secs = 240,
                           request = .qwencloud_request,
                           upload = .qwencloud_upload_file) {
  .qwencloud_require_key()
  model_id <- model %||% .QWENCLOUD_STT_DEFAULT_MODEL
  used_oss <- FALSE
  if (.stt_is_url(audio_path)) {
    audio_uri <- audio_path
  } else {
    info <- file.info(audio_path)
    if (is.na(info$size) || isTRUE(info$isdir) || info$size <= 0) {
      stop("Audio file not found or empty: ", audio_path, call. = FALSE)
    }
    if (info$size <= 10 * 1024^2) {
      fmt <- .gen_audio_magic_format(audio_path) %||% .gen_audio_normalize_format(tools::file_ext(audio_path)) %||% "wav"
      mime <- .gen_audio_format_content_type(fmt)
      raw_bytes <- readBin(audio_path, "raw", n = info$size)
      audio_uri <- paste0("data:", mime, ";base64,", openssl::base64_encode(raw_bytes))
    } else {
      audio_uri <- upload(audio_path, model_id, timeout = min(timeout_secs, 120))
      used_oss <- startsWith(audio_uri, "oss://")
    }
  }

  messages <- list()
  if (!is.null(prompt) && .gen_scalar(prompt) && nzchar(trimws(prompt))) {
    messages[[length(messages) + 1L]] <- list(role = "system", content = trimws(prompt))
  }
  messages[[length(messages) + 1L]] <- list(
    role = "user",
    content = list(list(type = "input_audio", input_audio = list(data = audio_uri)))
  )

  asr_options <- list(enable_itn = FALSE)
  if (!is.null(language) && .gen_scalar(language) && nzchar(trimws(language))) {
    asr_options$language <- trimws(language)
  }

  reply <- request(
    "POST",
    "/compatible-mode/v1/chat/completions",
    body = list(model = model_id, messages = messages, asr_options = asr_options),
    timeout = timeout_secs,
    oss_resolve = used_oss,
    stage = "inference",
    expected = 200L
  )
  parsed <- .genflow_chat_result(reply)
  if (!is.null(parsed$error)) .gen_stop(parsed$error)
  list(
    text = as.character(parsed$value)[[1L]],
    metadata = c(list(model = model_id), parsed$metadata %||% list())
  )
}

# --- Curated Routes & Catalog Discovery --------------------------------------

.qwencloud_catalog_entries <- function() {
  list(
    # Video models (flagship HappyWan + Wan series)
    list(model = "happywan", type = "Video", description = "HappyWan flagship multimodal video generation (up to 45s, 70 refs, native audio)"),
    list(model = "happywan-prime", type = "Video", description = "HappyWan Prime high-fidelity multimodal video generation (up to 45s, 70 refs, native audio)"),
    list(model = "wan3.0-video", type = "Video", description = "Wan 3.0 multimodal video generation"),
    list(model = "wan2.7-r2v", type = "Video", description = "Wan 2.7 reference-to-video generation"),
    list(model = "wan2.7-i2v", type = "Video", description = "Wan 2.7 image-to-video generation"),
    list(model = "wan2.7-t2v", type = "Video", description = "Wan 2.7 text-to-video generation"),
    list(model = "wan2.6-r2v", type = "Video", description = "Wan 2.6 reference-to-video generation"),
    list(model = "wan2.6-i2v", type = "Video", description = "Wan 2.6 image-to-video generation"),
    list(model = "wan2.6-i2v-flash", type = "Video", description = "Wan 2.6 fast image-to-video generation"),
    list(model = "wan2.6-t2v", type = "Video", description = "Wan 2.6 text-to-video generation"),
    # Image generation & editing models
    list(model = "qwen-image-3.0-pro", type = "Image", description = "Qwen-Image 3.0 Pro generation and multi-reference editing"),
    list(model = "qwen-image-3.0", type = "Image", description = "Qwen-Image 3.0 generation and multi-reference editing"),
    list(model = "qwen-image-2.1-pro", type = "Image", description = "Qwen-Image 2.1 Pro generation and multi-reference editing"),
    list(model = "qwen-image-2.1-turbo", type = "Image", description = "Qwen-Image 2.1 Turbo fast image generation"),
    list(model = "qwen-image-2.0-pro", type = "Image", description = "Qwen-Image 2.0 Pro generation and multi-reference editing"),
    list(model = "qwen-image-max", type = "Image", description = "Qwen-Image Max high-quality text-to-image"),
    list(model = "qwen-image-plus", type = "Image", description = "Qwen-Image Plus text-to-image"),
    list(model = "qwen-image-edit-max", type = "Image", description = "Qwen-Image Edit Max image editing"),
    list(model = "qwen-image-edit-plus", type = "Image", description = "Qwen-Image Edit Plus image editing"),
    list(model = "wan2.7-image-pro", type = "Image", description = "Wan 2.7 Image Pro generation and multi-reference editing"),
    list(model = "wan2.7-image", type = "Image", description = "Wan 2.7 Image generation and multi-reference editing"),
    # Audio TTS & ASR models
    list(model = "qwen3-tts-flash", type = "TTS", description = "Qwen3 TTS Flash multilingual speech synthesis"),
    list(model = "qwen3-tts-instruct-flash", type = "TTS", description = "Qwen3 TTS Instruct Flash speech synthesis with style instructions"),
    list(model = "qwen3-asr-flash", type = "STT", description = "Qwen3 ASR Flash multilingual speech recognition"),
    # Text & multimodal chat models
    list(model = "qwen4-max", type = "Chat", description = "Qwen 4 Max flagship multimodal reasoning LLM"),
    list(model = "qwen3.8-max", type = "Chat", description = "Qwen 3.8 Max flagship multimodal LLM"),
    list(model = "qwen3.8-flash", type = "Chat", description = "Qwen 3.8 Flash fast multimodal LLM"),
    list(model = "qwen3.7-plus", type = "Chat", description = "Qwen 3.7 Plus balanced multimodal LLM"),
    list(model = "qwen3.5-plus", type = "Chat", description = "Qwen 3.5 Plus multimodal LLM"),
    list(model = "qwen3.5-flash", type = "Chat", description = "Qwen 3.5 Flash fast multimodal LLM"),
    list(model = "qwen-max", type = "Chat", description = "Qwen Max flagship text LLM"),
    list(model = "qwen-plus", type = "Chat", description = "Qwen Plus balanced text LLM"),
    list(model = "qwen-turbo", type = "Chat", description = "Qwen Turbo fast text LLM"),
    list(model = "qwen3-coder-plus", type = "Chat", description = "Qwen 3 Coder Plus coding LLM"),
    list(model = "qwen3-vl-plus", type = "Chat", description = "Qwen 3 VL Plus vision-language multimodal LLM"),
    list(model = "qwen3-omni-flash", type = "Chat", description = "Qwen 3 Omni Flash multimodal text, image, audio, and video LLM")
  )
}

.qwencloud_classify_discovered <- function(id, description = "", metadata = list()) {
  reviewed <- .gen_reviewed_routes("qwencloud", id)
  if (length(reviewed)) {
    op <- reviewed[[1L]]$operation
    type <- switch(
      op,
      `video.generate` = "Video",
      `image.generate` = "Image",
      `audio.speak` = "TTS",
      `audio.transcribe` = "STT",
      `text.generate` = "Chat",
      "Unknown"
    )
    return(list(type = type, routes = reviewed))
  }
  low <- tolower(id)
  source <- paste0(.qwencloud_base_url(), "/compatible-mode/v1/models")
  if (grepl("embed|embedding", low)) {
    return(list(type = "Embedding", routes = list()))
  }
  features <- .gen_discovered_features(metadata, "qwencloud")
  if (low == "decision-model" || "decision" %in% features)
    return(list(type = "Decision", routes = list()))
  if ("nonchat" %in% features)
    return(list(type = .gen_catalog_type("Unknown", features), routes = list()))
  if (grepl("realtime|livetranslate|-s2s-|rerank|tongyi-tingwu|decision-model", low)) {
    return(list(type = "Unknown", routes = list()))
  }
  if (grepl("^happywan|wan[0-9.]*-(t2v|i2v|r2v|s2v|v2v|video)", low)) {
    return(list(type = "Video", routes = list(.gen_route("video.generate", c("image", "add_img", "source_video", "reference_clip", "reference_sound"), "video", character(), "qwencloud", source))))
  }
  if (grepl("^qwen-image|wan[0-9.]*-image|^z-image", low)) {
    edit_only <- grepl("edit", low)
    t2i_only <- grepl("^z-image", low)
    return(list(type = "Image", routes = list(.gen_route(
      "image.generate",
      if (t2i_only) character() else "add_img",
      "image",
      if (edit_only) "add_img" else character(),
      "qwencloud",
      source,
      limits = list(min_images = if (edit_only) 1L else 0L, max_images = if (t2i_only) 0L else 6L)
    ))))
  }
  if (grepl("tts", low)) {
    inst <- if (grepl("instruct", low)) "instructions" else character()
    return(list(type = "TTS", routes = list(.gen_route("audio.speak", inst, "audio", character(), "qwencloud", source, limits = list(voices = as.list(.QWENCLOUD_TTS_VOICES))))))
  }
  if (grepl("asr|whisper|paraformer|sensevoice", low)) {
    return(list(type = "STT", routes = list(.gen_route("audio.transcribe", "audio", "text", "audio", "qwencloud", source))))
  }
  # A family name alone does not establish multimodal input support.
  arch <- metadata$architecture
  if (!is.list(arch)) arch <- list()
  modes <- unlist(arch$input_modalities %||% metadata$input_modalities)
  inputs <- c(if ("vision" %in% features) "add_img",
              if ("video" %in% modes) "context_video", if ("audio" %in% modes) "context_audio")
  list(type = "Chat", routes = list(.gen_route("text.generate", inputs, "text", character(),
    "qwencloud", source, limits = list(features = as.list(features)))))
}

.update_models_qwencloud <- function(directory = NULL, verbose = TRUE, request = .qwencloud_request) {
  .qwencloud_require_key()
  if (verbose) message("Connecting to the Qwen Cloud models API...")
  parsed <- request("GET", "/compatible-mode/v1/models", timeout = 60, stage = "management", expected = 200L)
  items <- parsed$data %||% list()
  if (is.data.frame(items) && nrow(items)) {
    items <- lapply(seq_len(nrow(items)), function(i) as.list(items[i, , drop = FALSE]))
  }
  if (!is.list(items)) items <- list()

  rows <- list()
  seen <- character()
  for (entry in items) {
    if (!is.list(entry)) next
    id <- trimws(as.character(entry$id %||% entry$model %||% "")[[1L]])
    if (!nzchar(id) || id %in% seen) next
    seen <- c(seen, id)
    desc <- as.character(entry$description %||% entry$owned_by %||% "")[[1L]]
    cls <- .qwencloud_classify_discovered(id, desc, entry)
    rows[[length(rows) + 1L]] <- .gen_catalog_row("qwencloud", id, cls$type, desc, cls$routes,
      features = .gen_discovered_features(entry, "qwencloud"))
  }

  # Merge curated flagship media & multimodal entries omitted by /compatible-mode/v1/models.
  for (item in .qwencloud_catalog_entries()) {
    if (item$model %in% seen) next
    seen <- c(seen, item$model)
    cls <- .qwencloud_classify_discovered(item$model, item$description)
    rows[[length(rows) + 1L]] <- .gen_catalog_row("qwencloud", item$model, item$type, item$description, cls$routes)
  }

  out <- .gen_catalog_write(rows, "qwencloud", directory)
  if (verbose) message("File 'qwencloud.csv' updated successfully with ", nrow(out), " models.")
  invisible(out)
}
