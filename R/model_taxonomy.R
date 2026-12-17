# Provider metadata describes the model, independently of the subset of
# requests that our transports can submit. Never dispatch from a tag.
.gen_tasks <- list(
  "text-generation" = "text.generate", "text2text-generation" = "text.generate",
  "text-to-text" = "text.generate", conversational = "text.generate", llm = "text.generate",
  chat = "text.generate", completion = "text.generate", language = "text.generate",
  "image-text-to-text" = c("text.generate", "vision"),
  "image-to-text" = c("text.generate", "vision"), "visual-question-answering" = "vision",
  "image-to-json" = c("vision", "structured_output"), vision = "vision",
  "document-question-answering" = "question.answer", "question-answering" = "question.answer",
  "audio-text-to-text" = c("text.generate", "audio.input"), "audio-to-text" = "audio.input",
  "video-text-to-text" = c("text.generate", "video.input"), "video-to-text" = "video.input",
  "text-to-image" = "image.generate", "image-generation" = "image.generate",
  "image-to-image" = c("image.generate", "image.edit"), "image-edit" = "image.edit",
  "image-upscaling" = "image.upscale", "image-segmentation" = "image.segment",
  "object-detection" = "image.detect", "video-to-image" = "image.output",
  "text-to-video" = "video.generate", "image-to-video" = "video.generate",
  "video-generation" = "video.generate", "audio-to-video" = "video.generate",
  "video-to-video" = c("video.generate", "video.edit"), "video-upscaling" = "video.upscale",
  "text-to-3d" = "model3d.generate", "image-to-3d" = "model3d.generate", "3d-to-3d" = "model3d.edit",
  "speech-to-text" = "audio.transcribe", "automatic-speech-recognition" = "audio.transcribe",
  transcription = "audio.transcribe", asr = "audio.transcribe", stt = "audio.transcribe",
  "text-to-speech" = "audio.speak", tts = "audio.speak", speech = "audio.speak",
  "audio-to-audio" = "audio.edit", "speech-to-speech" = "audio.edit",
  "text-to-audio" = "audio.output", "video-to-audio" = "audio.output",
  "text-to-music" = "audio.music", "music-generation" = "audio.music",
  "text-to-sound-effects" = "audio.sfx", "speaker-diarization" = "diarization",
  embedding = "embedding", embeddings = "embedding", "feature-extraction" = "embedding",
  "sentence-similarity" = "similarity", reranking = "rerank", rerank = "rerank",
  classification = "classification", "text-classification" = "classification",
  "zero-shot-classification" = "classification", "image-classification" = "classification",
  "audio-classification" = "classification", "video-classification" = "classification",
  decision = "decision", "decision-making" = "decision", moderation = "moderation",
  reasoning = "reasoning", translation = "translation", summarization = "summarization",
  training = "training", realtime = "realtime", worlds = "world.generate",
  "text-to-json" = "structured_output", json = "structured_output", workflow = "workflow"
)

.gen_task_tags <- function(tasks) {
  keys <- gsub("_", "-", tolower(trimws(as.character(unlist(tasks, use.names = FALSE)))), fixed = TRUE)
  unique(unlist(.gen_tasks[intersect(keys, names(.gen_tasks))], use.names = FALSE))
}

# Modalities are scalars on the text endpoint and typed records on newer
# OpenRouter endpoints. Nested parameter values are not modalities.
.gen_modalities <- function(x) {
  if (is.data.frame(x)) x <- x$type
  if (is.list(x) && !is.null(x$type)) x <- x$type
  if (is.list(x)) x <- lapply(x, function(z) if (is.list(z)) z$type else z)
  tolower(as.character(unlist(x, use.names = FALSE)))
}

.gen_io_tags <- function(input, output) {
  text <- "text" %in% output && !"decision" %in% output
  c(if (text) "text.generate",
    if (text && "image" %in% input) "vision",
    if (text && "audio" %in% input) "audio.input",
    if (text && "video" %in% input) "video.input",
    if (text && any(c("pdf", "file") %in% input)) "pdf",
    if ("image" %in% output) "image.generate",
    if ("image" %in% output && "image" %in% input) "image.edit",
    if ("video" %in% output) "video.generate",
    if ("audio" %in% output) "audio.output",
    .gen_task_tags(output))
}

.gen_openrouter_tags <- function(x, kind) {
  input <- .gen_modalities(x$architecture$input_modalities %||% x$input_modalities)
  output <- .gen_modalities(x$architecture$output_modalities %||% x$output_modalities)
  if (kind == "videos/models") {
    tasks <- unlist(x$supported_tasks, use.names = FALSE)
    if (!is.null(x$upscale_factor) || "upscale" %in% tasks) return("video.upscale")
    return(c("video.generate", if ("edit" %in% tasks) "video.edit",
             if ("extend" %in% tasks) "video.extend"))
  }
  if (kind == "images/models")
    return(c("image.generate", if ((x$supported_parameters$input_references$max %||% 0) > 0) "image.edit"))
  if (kind == "transcription") return(if ("transcription" %in% output) "audio.transcribe")
  if (kind == "speech") return(if ("speech" %in% output) "audio.speak")
  params <- unlist(x$supported_parameters, use.names = FALSE)
  tags <- .gen_io_tags(input, output)
  if (x$id %in% c("google/lyria-4", "google/lyria-3-pro-preview", "google/lyria-3-clip-preview"))
    tags <- "audio.music"
  c(tags, intersect(c("tools", "reasoning"), params),
    if ("structured_outputs" %in% params) "structured_output")
}

# models.list uses generateContent for text, images, speech, music and video.
# Only specific methods or modality fields are unambiguous on their own.
.gen_gemini_tags <- function(x) {
  methods <- unlist(x$supportedGenerationMethods, use.names = FALSE)
  input <- .gen_modalities(x$inputModalities %||% x$supportedInputModalities)
  output <- .gen_modalities(x$outputModalities %||% x$supportedOutputModalities)
  c(if ("createDecision" %in% methods) "decision",
    if ("generateAnswer" %in% methods) "question.answer",
    if ("embedContent" %in% methods) "embedding",
    if ("bidiGenerateContent" %in% methods) "realtime",
    if ("generateContent" %in% methods) .gen_io_tags(input, output),
    if (isTRUE(x$thinking)) "reasoning")
}

# Exact documented exceptions for ID-only listings and older CSVs. Kept
# separate from transport mappings. No fuzzy matching of model descriptions.
.gen_catalog_exceptions <- list(
  gemini = list(
    decision = c("gemini-decision-1", "gemini-decision-2"),
    question.answer = "aqa",
    image.generate = c("gemini-3-pro-image", "gemini-3-pro-image-preview",
      "gemini-3.1-flash-image-preview", "gemini-3.1-flash-lite-image",
      "gemini-nano-banana-3", "nano-banana-pro-preview"),
    audio.speak = c("gemini-2.5-flash-preview-tts", "gemini-2.5-pro-preview-tts", "gemini-3.1-flash-tts-preview"),
    audio.music = "lyria-4",
    video.generate = c("gemini-omni-flash-preview", "gemini-omni-1.1-flash", "genie-4"),
    realtime.transcribe = c("gemini-3.5-transcribe-live", "gemini-transcribe-live-1"),
    realtime = c("gemini-3.5-transcribe-live", "gemini-transcribe-live-1", "gemini-3.1-flash-live-preview",
      "gemini-3.8-live", "gemini-3.8-live-extended-thinking", "gemini-4-live", "gemini-live-1",
      "gemini-live-duplex-1", "gemini-2.5-flash-native-audio-latest", "gemini-2.5-flash-native-audio-preview-09-2025",
      "gemini-2.5-flash-native-audio-preview-12-2025", "gemini-3.5-live-translate-preview", "gemini-4-live-translate"),
    translation = c("gemini-3.5-live-translate-preview", "gemini-4-live-translate"),
    research = c("deep-research-max-preview-04-2026", "deep-research-preview-04-2026"),
    agent = c("antigravity-preview-05-2026", "antigravity-preview-09-2026", "antigravity-preview-latest"),
    computer_use = "gemini-2.5-computer-use-preview-10-2025",
    robotics = c("gemini-robotics-er-2-preview", "gemini-robotics-er-2-streaming-preview"),
    text.generate = c("gemini-flash-latest", "gemini-flash-lite-latest", "gemini-pro-latest",
      "gemma-4-26b-a4b-it", "gemma-4-31b-it", "gemini-3.1-pro-preview-customtools",
      "gemini-3.1-flash-lite", "gemini-3.1-flash-lite-preview", "gemini-3.5-flash-lite", "gemini-3.7-flash",
      "gemini-4-argon", "gemini-4-carbon", "gemini-4-hydrogen", "gemini-4-neon")
  ),
  qwencloud = list(decision = "decision-model", classification = "decision-model",
                   scoring = "decision-model", realtime = "qwen-audio-3.0-realtime-plus"),
  openrouter = list(audio.music = "google/lyria-4")
)

.gen_catalog_type <- function(type, tags) {
  if (!length(tags) || !type %in% c("Unknown", "Audio")) return(type)
  types <- c(decision="Decision", realtime="Realtime", audio.transcribe="STT", audio.speak="TTS",
             audio.music="Music", audio.sfx="SFX", audio.output="Audio", audio.edit="Audio",
             image.generate="Image", image.edit="Image", image.output="Image", video.generate="Video",
             video.edit="Video", video.output="Video", model3d.generate="Model3D", embedding="Embedding",
             text.generate="Chat", classification="Classification", rerank="Rerank")
  key <- intersect(names(types), tags)
  if (length(key)) unname(types[key[1]]) else type
}

# A Replicate URI does not say whether it is an image, a sound or a video.
# Inspect MIME and file extensions in the published output example locally.
# Never download the file or copy the example into the catalog.
.gen_output_kind <- function(output, example) {
  props <- names(output$properties)
  if (length(props)) {
    if ("transcription" %in% props || all(c("text", "segments") %in% props)) return("transcript")
    if (any(c("video", "videos", "video_url") %in% props)) return("video")
    if (any(c("audio", "audio_url") %in% props)) return("audio")
    if (any(c("mesh", "glb", "model_glb") %in% props)) return("3d")
    if (any(c("image", "images", "img", "image_url") %in% props)) return("image")
  }
  array <- identical(output$type, "array")
  field <- if (array) output$items else output
  if (!is.list(field)) return("unknown")
  mime <- field$contentMediaType %||% field[["x-contentMediaType"]]
  if (.gen_scalar(mime)) {
    kind <- sub("/.*", "", tolower(mime))
    if (kind %in% c("image", "video", "audio")) return(kind)
  }
  if (identical(field$format, "uri") || (identical(field$type, "string") && is.null(field$format))) {
    refs <- unlist(example, use.names = FALSE)
    if (!is.character(refs) || !length(refs) || anyNA(refs)) return("unknown")
    if (!all(grepl("^https?://[^[:space:]]+$", refs))) return("unknown")
    ext <- tolower(tools::file_ext(sub("[?#].*$", "", refs)))
    if (all(ext %in% c("jpg","jpeg","png","webp","avif","svg","bmp","tiff"))) return("image")
    if (all(ext %in% c("mp4","webm","mov","mkv","avi","gif"))) return("video")
    if (all(ext %in% c("mp3","wav","m4a","ogg","flac","aac","opus"))) return("audio")
    if (all(ext %in% c("glb","gltf","obj","stl"))) return("3d")
  }
  "unknown"
}

.gen_media_tags <- function(kind, fields) {
  image <- any(fields %in% c("image", "images", "image_url", "image_urls", "input_image", "input_images",
                              "input_image_url", "source_image", "init_image", "mask"))
  video <- any(fields %in% c("video", "input_video", "video_url", "source_video"))
  prompt <- any(fields %in% c("prompt", "text_prompt", "positive_prompt"))
  switch(kind,
    image = c(if (prompt) "image.generate", if (image) "image.edit",
              if (!prompt && !image) "image.output",
              if (any(c("upscale_factor", "upscale_resolution") %in% fields)) "image.upscale"),
    video = c(if (prompt) "video.generate", if (video) "video.edit",
              if (!prompt && !video) "video.output"),
    audio = if (any(c("text", "input_text") %in% fields) &&
                 any(c("voice", "voice_id", "speaker", "speaker_id", "reference_audio", "speaker_wav") %in% fields))
              "audio.speak" else "audio.output",
    transcript = "audio.transcribe", "3d" = "model3d.generate", character())
}

.gen_schema_tags <- function(input, output, example, category) {
  task <- .gen_task_tags(category)
  fields <- names(input$properties)
  props <- names(output$properties)
  kind <- .gen_output_kind(output, example)
  media <- .gen_media_tags(kind, fields)
  if ("training" %in% task) return(task)
  if ("image.detect" %in% task || "detections" %in% props || all(c("iou", "conf", "imgsz") %in% fields))
    return("image.detect")
  if (any(c("embedding", "embeddings") %in% props) || identical(output$items$type, "NamedEmbedding"))
    return("embedding")
  if (all(c("bass", "drums", "vocals") %in% props)) return("audio.separate")
  if ("masked_video" %in% props) return("video.edit")
  if ("image.segment" %in% task) return("image.segment")
  if (any(c("classification", "classes", "class_probabilities") %in% props)) return("classification")
  if (all(c("choice","probabilities") %in% props)) return("decision")
  stream <- identical(output$type, "array") && identical(output$items$type, "string") &&
    is.null(output$items$format) && identical(output[["x-cog-array-type"]], "iterator")
  text <- identical(output$type, "string") && is.null(output$format)
  if (!length(task) && kind == "unknown" && (text || stream) &&
      any(c("prompt","messages","message","system_prompt","instruction") %in% fields) &&
      any(c("max_new_tokens","max_tokens","system_prompt","temperature","top_p") %in% fields)) {
    return(c("text.generate", if (any(c("image", "images", "image_url") %in% fields)) "vision",
             if (any(c("audio", "audio_url") %in% fields)) "audio.input",
             if (any(c("video", "videos", "video_url") %in% fields)) "video.input",
             if (any(c("reasoning_effort", "enable_thinking") %in% fields)) "reasoning"))
  }
  unique(c(task, media))
}

# Older catalogs retained category, output and required fields, but not the
# full schema. These observations can recover a tag, never an adapter.
.gen_legacy_tags <- function(service, type, routes) {
  if (service == "openrouter") {
    return(unlist(lapply(routes, function(r) {
      op <- r$operation
      if (identical(op, "video.upscale")) return(op)
      if (type == "Video" && identical(op, "video.unknown")) return("video.generate")
      if (type == "Image" && identical(op, "image.generate"))
        return(c(op, if ("add_img" %in% unlist(r$inputs)) "image.edit"))
      if (type == "TTS" && identical(op, "audio.speak")) return(op)
    }), use.names = FALSE))
  }
  if (!service %in% c("fal", "replicate")) return(character())
  result <- if (service == "fal") switch(type, Image="image.generate", Video="video.generate",
    TTS="audio.speak", STT="audio.transcribe", Music="audio.music", SFX="audio.sfx")
  for (route in routes) {
    if (!is.null(route$transport)) next
    result <- c(result, .gen_task_tags(route$operation),
                .gen_media_tags(route$output, unlist(route$limits$required_fields)))
  }
  result
}

.gen_operation_ids <- function(routes) {
  qualified <- Filter(function(r) !is.null(r$transport), routes)
  unique(vapply(qualified, `[[`, "", "operation", USE.NAMES = FALSE))
}

.gen_tag_order <- c(
  "decision", "classification", "scoring", "text.generate", "vision", "audio.input", "video.input", "pdf",
  "image.generate", "image.edit", "image.upscale", "video.generate", "video.edit", "video.extend", "video.upscale",
  "audio.transcribe", "audio.speak", "audio.music", "audio.sfx", "model3d.generate", "model3d.edit",
  "realtime", "realtime.transcribe", "reasoning", "tools", "structured_output"
)
