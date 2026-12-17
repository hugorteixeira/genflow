# Synchronous file APIs only. Keep request paths and cache signatures identical.
.stt_media_path <- function(service, model) {
  switch(service,
    gemini = paste0("/v1beta/models/",
      utils::URLencode(model %||% .stt_default_model(service), reserved = TRUE),
      ":generateContent"),
    openrouter = "/api/v1/audio/transcriptions"
  )
}

.stt_gemini_mime <- c(
  mp3 = "audio/mp3", mpga = "audio/mpeg", wav = "audio/wav",
  ogg = "audio/ogg", oga = "audio/ogg", flac = "audio/flac",
  m4a = "audio/m4a", aac = "audio/aac", opus = "audio/opus",
  webm = "audio/webm", aiff = "audio/aiff"
)

.stt_inline_data <- function(path, service) {
  size <- file.size(path)
  if (!is.finite(size) || size <= 0) .gen_stop("stt_media_prepare", stage = "preflight")
  if (size > .stt_max_local_file_bytes(service)) {
    .gen_stop("stt_inline_limit", stage = "preflight")
  }
  openssl::base64_encode(readBin(path, "raw", n = size))
}

.stt_invalid_transcript <- function() {
  .gen_stop("provider_response_invalid", stage = "output_validation", outcome = "succeeded")
}

.stt_gemini_offset <- function(value) {
  if (.gen_scalar(value) && grepl("^[0-9]+(\\.[0-9]+)?s$", value)) {
    as.numeric(sub("s$", "", value))
  }
}

.stt_gemini_segment <- function(part) {
  if (!is.list(part) || isTRUE(part$thought)) return(NULL)
  tx <- part$audioTranscription
  text <- part$text
  if (!.gen_scalar(text) || !nzchar(trimws(text))) text <- tx$text
  if (!.gen_scalar(text) || !nzchar(trimws(text))) return(NULL)

  segment <- list(text = trimws(text), speaker = tx$speakerLabel,
    language = tx$languageCode, words = tx$words)
  if (length(tx$words)) {
    segment$start <- .stt_gemini_offset(tx$words[[1L]]$startOffset)
    segment$end <- .stt_gemini_offset(tx$words[[length(tx$words)]]$endOffset)
  }
  Filter(Negate(is.null), segment)
}

.stt_gemini <- function(path, model, language, diarize, timestamps, timeout_secs, duration) {
  if (isTRUE(diarize) && isTRUE(duration > 900)) {
    .gen_stop("stt_diarization_limit", stage = "preflight")
  }
  config <- list(mode = "VERBATIM", diarization = diarize, wordTimestamp = timestamps)
  if (.gen_scalar(language) && nzchar(language)) config$languageCodes <- list(language)
  audio <- list(mimeType = .stt_gemini_mime[[tolower(tools::file_ext(path))]],
    data = .stt_inline_data(path, "gemini"))
  body <- list(
    contents = list(list(role = "user", parts = list(list(inlineData = audio)))),
    generationConfig = list(audioTranscriptionConfig = config)
  )
  reply <- .gen_media_request("gemini", "POST", .stt_media_path("gemini", model), body, timeout_secs)
  if (!is.null(reply$error) || !length(reply$candidates)) .stt_invalid_transcript()
  candidate <- reply$candidates[[1L]]
  if (!is.null(candidate$finishReason) && !identical(candidate$finishReason, "STOP")) {
    .stt_invalid_transcript()
  }
  segments <- Filter(Negate(is.null), lapply(candidate$content$parts, .stt_gemini_segment))
  if (!length(segments)) .stt_invalid_transcript()
  list(text = paste(vapply(segments, function(s) s$text, ""), collapse = " "),
    metadata = list(segments = segments))
}

.stt_openrouter <- function(path, model, language, timestamps, timeout_secs) {
  ext <- tolower(tools::file_ext(path))
  format <- switch(ext, oga = "ogg", mpga = "mp3", ext)
  body <- list(model = model,
    input_audio = list(format = format, data = .stt_inline_data(path, "openrouter")))
  if (.gen_scalar(language) && nzchar(language)) body$language <- language
  if (isTRUE(timestamps)) {
    body$response_format <- "verbose_json"
    body$timestamp_granularities <- list("segment")
  }
  reply <- .gen_media_request("openrouter", "POST", .stt_media_path("openrouter", model), body, timeout_secs)
  if (!is.null(reply$error) || !.gen_scalar(reply$text) || !nzchar(trimws(reply$text))) {
    .stt_invalid_transcript()
  }
  list(text = trimws(reply$text),
    metadata = reply[intersect(c("segments", "words", "language", "duration", "usage"), names(reply))])
}
