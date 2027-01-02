# A service and its exact request ID identify a catalog item. An alias is
# metadata, never a replacement for the ID sent to the provider.
.gen_routed_services <- c("vgenv", "modal", "openrouter", "gemini", "qwencloud", "fal", "replicate")
.gen_server_stt <- c("assemblyai", "cloudflare", "voicegain", "local-openai")

# Operations and input roles are distinct. In particular, accepting a reference
# on an image/video endpoint is not evidence of image understanding.
.gen_route_tags <- function(route) {
  if (is.null(route$transport)) return(character())
  roles <- unlist(route$inputs, use.names = FALSE)
  op <- route$operation
  more <- switch(op,
    text.generate = c(if ("add_img" %in% roles) "vision",
                      if ("context_audio" %in% roles) "audio.input",
                      if ("context_video" %in% roles) "video.input",
                      if ("pdf" %in% roles) "pdf",
                      intersect(c("reasoning", "tools"), unlist(route$limits$features))),
    image.generate = if ("add_img" %in% roles) "image.edit",
    audio.speak = intersect(c("instructions", "reference_audio"), roles),
    audio.music = if ("lyrics" %in% roles) "lyrics",
    video.generate = if ("source_video" %in% roles) "video.edit",
    model3d.generate = if (isTRUE(route$limits$rigging)) "rigging")
  if (!op %in% c("text.generate", "image.generate", "audio.transcribe", "audio.speak",
                 "audio.sfx", "audio.music", "video.generate", "model3d.generate"))
    return(character())
  c(op, more)
}

.gen_record_context <- function(service, directory) {
  list(service = service, directory = directory,
       index = .gen_model_index(service, directory),
       details = service %in% c("fal", "replicate") &&
         dir.exists(file.path(.genflow_resolve_models_dir(directory), "schemas")),
       custom = if (!service %in% names(.GENFLOW_PROVIDER_LABELS)) .genflow_get_custom_provider(service))
}

# Older chat catalogs contain a coarse type, often assigned from a name.
# Never promote a name match or adapter-wide vision flag to a verified tag.
.gen_simple_routes <- function(ctx, model, type, info, native_path = NULL) {
  service <- ctx$service
  source <- "catalog.type"
  make <- function(op, output, inputs = character(), required = character()) {
    list(.gen_route(op, inputs, output, required, service, source))
  }
  if (service %in% .gen_server_stt) {
    if (identical(model, .stt_default_model(service))) return(list(.gen_stt_route(service, "adapter.default")))
    return(list())
  }
  if (service == "local-native") {
    if (.gen_is_mimi(model)) return(make("audio.speak", "audio"))
    if (type == "STT") return(list(.gen_stt_route(service, "native.inventory")))
    if (type == "TTS") {
      source <- "native.inventory"
      if (.gen_is_drama3(if (nzchar(native_path %||% "")) native_path else model))
        return(make("audio.speak", "audio"))
      return(make("audio.speak", "audio", "reference_audio"))
    }
    return(list())
  }
  if (service == "elevenlabs") {
    source <- "adapter.models"
    for (kind in names(.gen_sound_models()))
      if (model %in% .gen_sound_models()[[kind]]) return(make(paste0("audio.", kind), "audio"))
    return(list())
  }
  if (service == "acestep" && type == "Music") return(make("audio.music", "audio", "lyrics"))
  if (service == "hf") {
    source <- "hf.pipeline"
    # A Hub model can be live on a different provider. Only native
    # hf-inference handles non-chat requests in the current adapter.
    if (nzchar(info$task) && !info$task %in% c("text-generation", "image-text-to-text", "conversational")) {
      if (!isTRUE(info$native)) return(list())
      if (info$task == "automatic-speech-recognition") return(list(.gen_stt_route(service, source)))
      if (info$task == "text-to-image") return(make("image.generate", "image"))
      return(list())
    }
    if (type == "STT" ||
        model %in% c("openai/whisper-large-v3", "openai/whisper-large-v3-turbo"))
      return(list(.gen_stt_route(service, source)))
    if (type == "Image") return(make("image.generate", "image"))
  }
  if (service == "groq" && (type == "STT" || model %in% c("whisper-large-v3", "whisper-large-v3-turbo") ||
      (type == "Audio" && grepl("(^|/)whisper-", model, ignore.case = TRUE))))
    return(list(.gen_stt_route(service, "catalog.speech")))
  if (!service %in% c("hf", "anthropic", "ollama", "llamacpp", "unsloth", names(.GENFLOW_COMPAT_SPECS)) &&
      is.null(ctx$custom)) return(list())
  features <- info$features
  if ("nonchat" %in% features) return(list())
  # Legacy provider lists sometimes mark an entire family as Chat or Vision.
  if (!length(features) && grepl("(^|[-_/])(whisper|transcrib[a-z]*|asr|tts|audio|realtime|moderation|embed(ding)?s?|rerank|text-to-speech)([-_/]|$)",
      basename(model), ignore.case = TRUE)) return(list())
  if (length(features)) source <- "provider.metadata"
  if (service == "hf" && (info$task == "image-text-to-text" || identical(info$type, "Vision")))
    features <- union(features, "vision")
  # https://platform.claude.com/docs/en/about-claude/models/overview
  # Older model lists predate the capabilities field. Limit this fallback to
  # exact reviewed IDs. Explicit server metadata takes precedence.
  if (service == "anthropic" && !any(c("vision", "text.only") %in% features) &&
      model %in% c("claude-sonnet-5", "claude-fable-5", "claude-opus-4-8",
                   "claude-opus-4-7", "claude-sonnet-4-6", "claude-opus-4-6",
                   "claude-opus-4-5-20251101", "claude-haiku-4-5-20251001",
                   "claude-sonnet-4-5-20250929", "claude-opus-4-1-20250805")) {
    source <- "https://platform.claude.com/docs/en/about-claude/models/overview"
    features <- union(features, c("vision", "tools"))
  }
  if (!type %in% c("Chat", "Vision", "Text", "Code", "Completion") &&
      !any(c("vision", "text.generate") %in% features)) return(list())
  if (!is.null(ctx$custom)) {
    if (!isTRUE(ctx$custom$supports_vision)) features <- union(setdiff(features, "vision"), "text.only")
    if (!isTRUE(ctx$custom$supports_tools)) features <- setdiff(features, "tools")
    if (!isTRUE(ctx$custom$supports_reasoning)) features <- setdiff(features, "reasoning")
  }
  if (!"text.generate" %in% features && "embedding" %in% features) return(list())
  list(.gen_route("text.generate", if ("vision" %in% features) "add_img", "text",
                  transport = service, source = source,
                  limits = list(features = as.list(intersect(features, c("reasoning", "tools"))),
                                vision_pending = !any(c("vision", "text.only") %in% features))))
}

# Helper weights can assist speech processing but cannot transcribe a file.
# https://github.com/CrispStrobe/CrispASR/blob/main/docs/cli.md
.gen_native_auxiliary <- function(path) {
  if (!nzchar(path)) return(NULL)
  if (basename(path) %in% c("ggml-silero-v6.2.0.bin", "ggml-silero-v6.3.0.bin"))
    return("audio.vad")
  switch(.gen_native_architecture(path), fireredpunc = "text.punctuation",
         pyannote_seg = "audio.segmentation")
}

.gen_model_record <- function(ctx, model, type = NULL, native_path = NULL) {
  service <- ctx$service
  info <- ctx$index[[model]]
  type <- type %||% info$type
  if (!.gen_scalar(type) || !nzchar(type)) type <- "Unknown"
  if (service == "openai") {
    record <- .openai_record(model)
    if (!is.null(record)) {
      record$routes <- .openai_routes(record)
      record$operations <- .gen_operation_ids(record$routes)
      keys <- c(record$tags, record$pending)
      record$tag_sources <- stats::setNames(rep(record$source, length(keys)), keys)
      return(record)
    }
    type <- .openai_type(model)
  }
  if (service == "local-native" && identical(model, .gen_flux3_id)) {
    type <- "Image"
  } else if (service == "local-native" && model %in% names(.gen_native_video_profiles)) {
    type <- "Video"
  } else if (service == "local-native" && is.null(.gen_native_sound[[model]])) {
    native_path <- native_path %||% tryCatch(.genflow_crispasr_managed_model(model), error = function(e) "")
    if (nzchar(native_path)) type <- .gen_native_model_type(native_path)
  }
  routes <- .gen_effective_routes(service, model, info$routes, ctx$directory, ctx$details)
  if (!length(routes) && !service %in% c(.gen_routed_services, "openai")) {
    info$task <- info$task %||% ""
    routes <- .gen_simple_routes(ctx, model, type, info, native_path)
  }
  frozen <- getOption("genflow.model_routes")
  if (identical(frozen$service, service) && identical(frozen$model, model)) routes <- frozen$routes

  sources <- character()
  pending <- character()
  for (route in routes) {
    keys <- .gen_route_tags(route)
    if (length(keys)) sources[keys] <- route$source %||% "catalog.route"
    if (isTRUE(route$limits$vision_pending)) pending <- "vision"
  }
  if (service == "openai" && type == "Chat") pending <- c("text.generate", "vision")
  if (!length(routes) && type == "Embedding") sources["embedding"] <- "catalog.type"
  if (!length(routes) && !is.null(native_path)) {
    auxiliary <- .gen_native_auxiliary(native_path)
    if (length(auxiliary)) {
      sources[auxiliary] <- "native.inventory"
      type <- "Auxiliary"
    }
  }
  # Evidence from metadata is useful even for operations without a
  # transport. Never use it to synthesize a route or a required input.
  declared <- setdiff(info$features, c("nonchat", "text.only"))
  if (!is.null(ctx$custom)) {
    if (!isTRUE(ctx$custom$supports_vision)) declared <- setdiff(declared, "vision")
    if (!isTRUE(ctx$custom$supports_tools)) declared <- setdiff(declared, "tools")
    if (!isTRUE(ctx$custom$supports_reasoning)) declared <- setdiff(declared, "reasoning")
  }
  if (service == "hf") declared <- union(declared, .gen_task_tags(info$task))
  if (service == "qwencloud" && model == "qwen3.7-max") declared <- setdiff(declared, "vision")
  if (length(declared)) sources[declared] <- paste0(service, ".metadata")
  schema <- unique(unlist(lapply(routes, `[[`, "catalog_tags"), use.names = FALSE))
  if (length(schema)) sources[schema] <- paste0(service, ".openapi")
  if (!length(declared) && !length(schema) && !length(sources)) {
    old <- .gen_legacy_tags(service, type, routes)
    if (length(old)) sources[old] <- paste0(service, ".catalog")
  }
  exceptions <- .gen_catalog_exceptions[[service]]
  if (length(exceptions)) {
    extra <- names(exceptions)[vapply(exceptions, function(ids) model %in% ids, logical(1))]
    extra <- setdiff(extra, names(sources))
    if (length(extra)) sources[extra] <- paste0(service, ".reviewed")
  }
  # More specific facts subsume a generic media output.
  for (medium in c("image", "video", "audio")) {
    generic <- paste0(medium, ".output")
    if (generic %in% names(sources) && any(paste0(medium, c(".generate", ".edit", ".music", ".sfx", ".speak")) %in% names(sources)))
      sources <- sources[names(sources) != generic]
  }
  tags <- names(sources) %||% character()
  if (length(tags) > 1L) {
    # Stable order regardless of the provider's pagination or endpoint order.
    tags <- tags[order(match(tags, .gen_tag_order, nomatch = 1000L), tags, method = "radix")]
    sources <- sources[tags]
  }
  pending <- setdiff(pending, tags)
  if (length(pending)) sources[pending] <- if (service == "openai") "unreviewed.id" else "catalog.type"
  if (type == "Vision") type <- "Chat"
  type <- .gen_catalog_type(type, tags)
  list(service = service, model = model, canonical_id = info$canonical_id %||% model,
       type = type, tags = tags, pending = pending, routes = routes,
       operations = .gen_operation_ids(routes),
       source = unique(unname(sources)), tag_sources = sources)
}

.gen_model_records <- function(rows, directory) {
  records <- vector("list", nrow(rows))
  for (service in unique(rows$service)) {
    idx <- which(rows$service == service)
    ctx <- .gen_record_context(service, directory)
    records[idx] <- lapply(idx, function(i) .gen_model_record(ctx, rows$model[[i]], rows$type[[i]]))
  }
  records
}

.gen_model_tags <- function(rows, records, choices = FALSE) {
  rows$type <- vapply(records, `[[`, "", "type")
  rows$canonical_id <- vapply(records, `[[`, "", "canonical_id")
  # Studio reserves the column name "tags" for encoded JSON from storage.
  rows[[if (choices) "capability_tags" else "tags"]] <- I(lapply(records, `[[`, "tags"))
  rows$operations <- I(lapply(records, `[[`, "operations"))
  rows$pending_tags <- I(lapply(records, `[[`, "pending"))
  rows
}

.gen_choice_decision <- function(record, operation, inputs, empty_inputs = character()) {
  inputs <- c(inputs, empty_inputs)
  if ((record$service == "openai" && !length(record$tags)) ||
      (operation == "text.generate" && "vision" %in% record$pending &&
       "add_img" %in% inputs && !length(setdiff(inputs, "add_img"))))
    return(.gen_input_decision(NA, "model_input_unverified"))
  h3 <- operation == "video.generate" && !is.null(.gen_video_reference_limit(record$service, record$model))
  if (h3 && "add_img" %in% inputs && !"image" %in% inputs)
    inputs[match("add_img", inputs)] <- "image"
  result <- .gen_match_routes(record$routes, operation, inputs, FALSE)
  if (isTRUE(result$compatible)) {
    if (length(empty_inputs)) return(.gen_input_decision(TRUE, "model_input_empty",
      unique(empty_inputs), operation, missing = union(empty_inputs, unlist(result$missing))))
    if (h3 && "image" %in% result$missing)
      return(.gen_input_decision(TRUE, "video_scene_image_required", missing = "image"))
  }
  result
}
