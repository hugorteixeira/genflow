# Keep only recognized, non-secret fields from model discovery. This also
# accepts one-row data frames from jsonlite's simplified JSON representation.
.gen_discovered_features <- function(model, service) {
  words <- function(x) {
    value <- unlist(x, use.names = FALSE)
    if (is.character(value)) tolower(value[!is.na(value)]) else character()
  }
  architecture <- model$architecture
  if (!is.list(architecture)) architecture <- list()
  input <- .gen_modalities(architecture$input_modalities %||% model$input_modalities %||% model$inputModalities)
  output <- .gen_modalities(architecture$output_modalities %||% model$output_modalities %||% model$outputModalities)
  params <- words(model$supported_parameters)
  caps <- model$capabilities
  flags <- if (is.null(names(caps))) words(caps) else character()
  supported <- function(name) {
    if (!is.list(caps)) return(NULL)
    value <- caps[[name]]
    if (is.list(value)) value <- value$supported
    if (identical(value, TRUE) || identical(value, FALSE)) value
  }
  image <- supported("image_input")
  kind <- words(model$type)
  tasks <- .gen_task_tags(c(words(model$task), words(model$pipeline_tag), words(model$pipelineTag),
                            words(model$category), kind, flags))
  # A model type names the primary output. By contrast, an input flag
  # such as image can just mean that the model accepts a reference.
  tasks <- c(tasks, if ("image" %in% kind) "image.generate",
            if ("video" %in% kind) "video.generate", if ("audio" %in% kind) "audio.output",
            if (any(c("text", "code") %in% kind)) "text.generate",
            if (isTRUE(supported("decision"))) "decision",
            if (isTRUE(supported("image_generation"))) "image.generate",
            if (isTRUE(supported("video_generation"))) "video.generate")
  tags <- unique(c(tasks, .gen_io_tags(input, output)))
  if (any(c("decision", "classification", "rerank", "audio.transcribe") %in% tasks) &&
      !"text.generate" %in% tasks)
    tags <- setdiff(tags, c("text.generate", "vision", "audio.input", "video.input", "pdf"))
  chat <- "text.generate" %in% tags
  other <- !chat && (length(output) || length(setdiff(tasks, c("reasoning", "vision"))))
  vision <- !other && ("image" %in% input || "vision" %in% flags || isTRUE(image))
  text_only <- length(input) > 0L || identical(image, FALSE) ||
    (service == "ollama" && "completion" %in% flags)
  unique(c(tags, if (other) "nonchat",
    if (vision) "vision" else if (text_only && !other) "text.only",
    if (isTRUE(supported("thinking")) || any(c("reasoning", "thinking") %in% c(params, flags))) "reasoning",
    if (isTRUE(supported("tools")) || "tools" %in% c(params, flags)) "tools",
    if ("structured_outputs" %in% params) "structured_output"))
}

# /api/tags lists installations. /api/show describes one exact tag without
# loading weights or performing inference. Older servers may omit this field.
.fetch_ollama_features <- function(base_url, model) {
  response <- httr::POST(paste0(base_url, "/api/show"), body = list(model = model),
                         encode = "json", httr::timeout(2), httr::config(followlocation = FALSE))
  if (httr::status_code(response) != 200L) return(character())
  value <- jsonlite::fromJSON(rawToChar(httr::content(response, "raw")), simplifyVector = FALSE)
  .gen_discovered_features(value, "ollama")
}
