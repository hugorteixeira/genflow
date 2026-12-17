# /v1/models describes availability. Only reviewed IDs and explicit snapshots
# inherit capabilities. A new suffix may designate a completely different API.
# Sources: https://developers.openai.com/api/docs/models/all (2026-12-17)
# and the corresponding individual model pages. Tags describe Genflow uses.
.openai_models <- local({
  records <- list()
  add <- function(id, type, tags, snapshots = character(), endpoint = NULL,
                  sampling = "off", effort = NULL, pending = character(),
                  source = paste0("https://developers.openai.com/api/docs/models/", id)) {
    for (key in c(id, paste0(id, "-", snapshots, recycle0 = TRUE))) {
      if (!is.null(records[[key]])) stop("Duplicate OpenAI model: ", key)
      records[[key]] <<- list(
        service = "openai", model = key, canonical_id = id, type = type,
        tags = tags, pending = pending, endpoint = endpoint, sampling = sampling,
        effort = effort, source = source
      )
    }
  }
  chat <- function(id, dates = character(), vision = TRUE, reasoning = FALSE,
                   endpoint = "chat", sampling = if (reasoning) "off" else "on",
                   effort = NULL, source = NULL) {
    add(id, "Chat", c("text.generate", if (isTRUE(vision)) "vision", if (reasoning) "reasoning"),
        dates, endpoint, sampling, effort, if (is.na(vision)) "vision" else character(),
        if (is.null(source)) paste0("https://developers.openai.com/api/docs/models/", id) else source)
  }

  # Sampling is independent of image input. The GPT-6.2 migration guide
  # excludes temperature even when reasoning effort was not supplied.
  fixed <- c("low", "medium", "high", "xhigh", "max")
  for (id in c("gpt-6.3-astra", "gpt-6.2-sol", "gpt-6.2-astra", "gpt-6.1-sol", "gpt-6-astra"))
    chat(id, reasoning = TRUE, effort = fixed)
  for (id in c("gpt-6.1-terra", "gpt-6-luna", "gpt-6-sol",
               "gpt-5.6-sol", "gpt-5.6-luna", "gpt-5.6-terra"))
    chat(id, reasoning = TRUE, effort = c("none", fixed))
  # Special configurations have their own endpoint. No inference of image
  # support from a similarly named base model.
  for (id in c("gpt-6.3-astra", "gpt-6.2-astra", "gpt-6.2-sol", "gpt-6.1-sol",
               "gpt-6.1-terra", "gpt-6-astra", "gpt-6-luna"))
    chat(paste0(id, "-healthcare"), vision = NA, reasoning = TRUE, endpoint = "responses",
         source = "https://developers.openai.com/api/docs/pricing#healthcare-model-configurations")

  chat("gpt-5.5", "2026-04-23", reasoning = TRUE)
  chat("gpt-5.4", "2026-03-05", reasoning = TRUE)
  chat("gpt-5.4-mini", "2026-03-17", reasoning = TRUE)
  chat("gpt-5.4-nano", "2026-03-17", reasoning = TRUE)
  chat("gpt-5.2", "2025-12-11", reasoning = TRUE, sampling = "none_only")
  chat("gpt-5.1", "2025-11-13", reasoning = TRUE, sampling = "none_only")
  for (id in c("gpt-5", "gpt-5-mini", "gpt-5-nano")) chat(id, "2025-08-07", reasoning = TRUE)
  chat("gpt-5-search-api", "2025-10-14", vision = NA, sampling = "off",
       source = "https://developers.openai.com/api/docs/guides/tools-web-search")
  chat("chat-latest", sampling = "off")
  chat("o1", "2024-12-17", reasoning = TRUE)
  chat("o3", "2025-04-16", reasoning = TRUE)
  chat("o4-mini", "2025-04-16", reasoning = TRUE)
  chat("o3-mini", "2025-01-31", vision = FALSE, reasoning = TRUE)
  chat("o1-mini", "2024-09-12", vision = FALSE, reasoning = TRUE)
  for (id in c("gpt-4.1", "gpt-4.1-mini", "gpt-4.1-nano")) chat(id, "2025-04-14")
  chat("gpt-4o", c("2024-05-13", "2024-08-06", "2024-11-20"))
  chat("gpt-4o-mini", "2024-07-18")
  chat("chatgpt-4o-latest")
  chat("gpt-4-turbo", "2024-04-09")
  chat("gpt-4", c("0613", "0314"), vision = FALSE)
  chat("gpt-3.5-turbo", c("0125", "1106"), vision = FALSE)

  # Responses-only models must never fall through to Chat Completions.
  pro <- function(id, date = character()) chat(id, date, reasoning = TRUE, endpoint = "responses")
  pro("gpt-5.5-pro", "2026-04-23")
  pro("gpt-5.4-pro", "2026-03-05")
  pro("gpt-5.2-pro", "2025-12-11")
  pro("gpt-5-pro", "2025-10-06")
  pro("o3-pro", "2025-06-10")
  pro("o1-pro", "2025-03-19")
  for (id in c("gpt-5.3-codex", "gpt-5.2-codex", "gpt-5-codex")) pro(id)

  # Image generation/editing, speech synthesis and file transcription use
  # distinct transports. None implies image understanding in text generation.
  image <- function(id, date = character()) add(id, "Image", c("image.generate", "image.edit"), date)
  for (id in c("gpt-image-2.6-sunburst", "gpt-image-2.6-flare")) image(id)
  for (id in c("gpt-image-2.5-sunburst", "gpt-image-2.5-flare")) image(id, "2026-09-08")
  image("gpt-image-2", "2026-04-21")
  image("gpt-image-1.5", "2025-12-16")
  image("gpt-image-1-mini")
  for (id in c("gpt-image-1", "chatgpt-image-latest", "dall-e-2", "dall-e-3"))
    add(id, "Image", "image.generate")

  for (id in c("whisper-1", "gpt-transcribe", "gpt-4o-transcribe"))
    add(id, "STT", "audio.transcribe")
  add("gpt-4o-transcribe-diarize", "STT", c("audio.transcribe", "diarization"))
  add("gpt-4o-mini-transcribe", "STT", "audio.transcribe", c("2025-03-20", "2025-12-15"))
  add("gpt-4o-mini-tts", "TTS", c("audio.speak", "instructions"), c("2025-03-20", "2025-12-15"))
  for (id in c("tts-1", "tts-1-hd")) add(id, "TTS", "audio.speak", "1106")
  add("gpt-audio", "Audio", "audio.chat", "2025-08-28")
  add("gpt-audio-mini", "Audio", "audio.chat", c("2025-10-06", "2025-12-15"))
  add("gpt-audio-1.5", "Audio", "audio.chat")
  add("gpt-realtime", "Realtime", "realtime", "2025-08-28")
  add("gpt-realtime-mini", "Realtime", "realtime", c("2025-10-06", "2025-12-15"))
  for (id in c("gpt-realtime-1.5", "gpt-realtime-2", "gpt-realtime-2.1", "gpt-realtime-2.1-mini",
               "gpt-live-1", "gpt-live-1.1", "gpt-realtime-translate"))
    add(id, "Realtime", "realtime")
  for (id in c("gpt-live-transcribe", "gpt-realtime-whisper"))
    add(id, "Realtime", c("realtime", "realtime.transcribe"))
  add("omni-moderation-latest", "Moderation", "moderation")
  add("omni-moderation-2024-09-26", "Moderation", "moderation")
  for (id in c("text-embedding-3-small", "text-embedding-3-large", "text-embedding-ada-002"))
    add(id, "Embedding", "embedding")
  records
})

.openai_record <- function(model) {
  if (!.gen_scalar(model) || !nzchar(model)) return(NULL)
  .openai_models[[model]]
}

.openai_routes <- function(record) {
  if (is.null(record)) return(list())
  tags <- record$tags
  route <- function(operation, inputs, output, required = character(), limits = list())
    .gen_route(operation, inputs, output, required, transport = "openai",
               source = record$source, revision = record$model, limits = limits)
  if ("text.generate" %in% tags)
    return(list(route("text.generate", if ("vision" %in% tags) "add_img" else character(), "text",
                      limits = list(endpoint = record$endpoint))))
  if ("image.generate" %in% tags) {
    edit <- "image.edit" %in% tags
    return(list(route("image.generate", if (edit) "add_img" else character(), "image",
                      limits = list(max_images = if (edit) 16L else 0L))))
  }
  if ("audio.transcribe" %in% tags) return(list(route("audio.transcribe", "audio", "text", "audio")))
  if ("audio.speak" %in% tags)
    return(list(route("audio.speak", if ("instructions" %in% tags) "instructions" else character(), "audio")))
  list()
}

# Retain coarse types for older catalog clients. Unknown IDs never acquire
# verified tags from a prefix, a previous CSV or an account-specific name.
.openai_type <- function(id) {
  record <- .openai_record(id)
  if (!is.null(record)) return(record$type)
  if (grepl("^gpt-image-", id)) return("Image")
  if (grepl("^gpt-(live|realtime)", id)) return("Realtime")
  if (grepl("(^gpt-audio|transcrib|whisper|(^|-)tts(-|$))", id)) return("Audio")
  if (grepl("^(gpt-|o[1-9])", id)) return("Chat")
  "Unknown"
}

.openai_catalog_row <- function(id) {
  record <- .openai_record(id)
  row <- .gen_catalog_row("openai", id, .openai_type(id), "", .openai_routes(record))
  row$canonical_id <- record$canonical_id %||% id
  row$tags <- as.character(jsonlite::toJSON(as.list(record$tags), auto_unbox = TRUE))
  row
}
