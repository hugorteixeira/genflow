# Keep only known labels in diagnostics. User-supplied keys, filenames and
# provider errors must never be interpolated into a message.
.gen_input_labels <- function(operation) {
  c(add_img = if (operation == "video.generate") "referência visual" else "imagem",
    image = "quadro", last_image = "quadro final", audio = if (operation == "video.generate") "fala" else "áudio",
    source_video = "vídeo para editar", reference_clip = "clipe", reference_sound = "som",
    reference_audio = "referência de voz", context_video = "vídeo para análise",
    context_audio = "áudio para análise", pdf = "PDF", lyrics = "letra", instructions = "instruções")
}

.gen_input_decision <- function(compatible, key, roles = NULL, operation = NULL,
                                missing = character(), params = list()) {
  if (length(roles)) {
    known <- .gen_input_labels(operation)
    labels <- unname(known[names(known) %in% roles])
    if (any(!roles %in% names(known))) labels <- c(labels, "entrada")
    params$inputs <- paste(labels, collapse = " e ")
  }
  list(compatible = compatible, reason = as.character(gen_error_message(key, params)),
       missing = as.list(missing), message_key = key, params = params)
}

# Check each route as a whole. A frame and a reference consume two images
# even when the transport uses different wire fields for them.
.gen_match_routes <- function(routes, operation, inputs, complete) {
  matching <- Filter(function(x) identical(x$operation, operation) && !is.null(x$transport), routes)
  if (!length(matching)) return(.gen_input_decision(FALSE, "model_operation_unavailable"))
  images <- sum(inputs %in% c("image", "last_image", "add_img"))
  videos <- sum(inputs %in% c("source_video", "reference_clip"))
  pending <- overflow <- NULL
  alternatives <- character()
  for (route in matching) {
    if (length(setdiff(inputs, unlist(route$inputs)))) next
    lim <- route$limits
    if (("last_image" %in% unlist(route$inputs) || identical(route$transport,"vgenv")) &&
        anyDuplicated(inputs[inputs %in% c("image", "last_image")])) {
      overflow <- .gen_input_decision(FALSE, "model_duplicate_keyframe")
      next
    }
    if (sum(inputs == "add_img") > (lim$max_references %||% Inf)) {
      overflow <- .gen_input_decision(FALSE, "model_image_count",
        params=list(count=sum(inputs=="add_img"), limit=lim$max_references))
      next
    }
    if (sum(inputs == "reference_sound") > (lim$max_sounds %||% 1L)) {
      overflow <- .gen_input_decision(FALSE, "model_reference_sound_count", params=list(limit=lim$max_sounds %||% 1L))
      next
    }
    if (images > (lim$max_images %||% Inf) || videos > (lim$max_videos %||% Inf)) {
      overflow <- if (images > (lim$max_images %||% Inf))
        .gen_input_decision(FALSE, "model_image_count", params = list(count = images, limit = lim$max_images))
      else .gen_input_decision(FALSE, "model_video_count", params = list(count = videos, limit = lim$max_videos))
      next
    }
    missing <- setdiff(unlist(route$required), inputs)
    if (images < (lim$min_images %||% 0L)) {
      if (lim$min_images > 1L) {
        pending <- .gen_input_decision(!complete, "model_image_minimum", missing = "add_img",
                                       params = list(count = images, limit = lim$min_images))
        next
      }
      missing <- union(missing, "add_img")
    }
    if (!length(missing)) return(list(compatible = TRUE, reason = NULL, missing = list()))
    if (length(missing) == 1L) alternatives <- union(alternatives, missing)
    if (is.null(pending) || length(missing) < length(pending$missing))
      pending <- .gen_input_decision(!complete, "model_input_missing", missing, operation, missing)
  }
  if (length(alternatives) > 1L) {
    labels <- .gen_input_labels(operation)
    options <- labels[names(labels) %in% alternatives]
    if (length(options) == length(alternatives))
      return(.gen_input_decision(!complete, "model_input_missing", missing = alternatives,
                                 params = list(inputs = paste(options, collapse = " ou "))))
  }
  if (!is.null(pending)) return(pending)
  if (!is.null(overflow)) return(overflow)
  unsupported <- setdiff(inputs, unlist(lapply(matching, `[[`, "inputs"), use.names = FALSE))
  if (length(unsupported)) return(.gen_input_decision(FALSE, "model_input_unsupported", unsupported, operation))
  .gen_input_decision(FALSE, "model_input_conflict", inputs, operation)
}

.gen_worker_audio_route <- function(operation) {
  if (operation == "audio.speak") .gen_route(operation, "instructions", "audio", transport = "worker")
  else .gen_route(operation, "audio", "text", "audio", "worker")
}

#' Check media inputs and prospective additions for a selected model
#'
#' Offline authoring decision for one piece. A ready result covers the supplied
#' media arguments only. Parameters, permissions, files and availability are
#' checked separately. A paired visual model uses the same profile as its host.
#' @inheritParams gen_model_choices
#' @param model Exact model identifier or a paired Worker address.
#' @param worker Use the portable worker transport for this operation.
#' @return A list with status (ready, missing, incompatible or unverified),
#'   compatible, needs_inputs, reason, missing and blocked. The names in blocked
#'   are arguments that cannot be added to the current piece, not removals.
#' @export
gen_model_inputs <- function(service, model, operation, inputs = character(),
                             empty_inputs = character(), directory = NULL, worker = FALSE) {
  .gen_management_flag(worker, "worker")
  .gen_management_assert(.gen_scalar(service) && .gen_scalar(model) && nzchar(model) &&
    .gen_scalar(operation) && is.character(inputs) && !anyNA(inputs) &&
    is.character(empty_inputs) && !anyNA(empty_inputs), "inputs")
  service <- .genflow_normalize_service_alias(service)
  worker <- worker || (service == "local-native" && startsWith(model, "pc:"))
  if (worker && service == "local-native" && operation %in% c("audio.speak", "audio.transcribe")) {
    # Paired devices advertise aliases, not server-side voice filenames.
    route <- .gen_worker_audio_route(operation)
    if (.gen_is_mimi(model) && operation == "audio.speak") route$inputs <- list()
    record <- list(service = service, model = model, routes = list(route))
  } else {
    profile <- .gen_media_profile(service, model, if (operation == "video.generate") "gen_video" else "gen_img")
    record <- .gen_model_record(.gen_record_context(service, directory), profile)
  }
  decide <- function(roles) .gen_choice_decision(record, operation, roles, empty_inputs)
  result <- decide(inputs)
  result$needs_inputs <- length(result$missing) > 0L
  result$status <- if (is.na(result$compatible)) "unverified" else if (!result$compatible) "incompatible"
    else if (result$needs_inputs) "missing" else "ready"
  result$blocked <- structure(list(), names = character())
  if (identical(result$message_key, "model_operation_unavailable")) return(result)
  for (role in names(.gen_input_labels(operation))) {
    candidate <- decide(c(inputs, role))
    if (identical(candidate$compatible, FALSE)) {
      # Never report a prospective extra image as already attached.
      result$blocked[[role]] <- if (identical(candidate$message_key, "model_image_count"))
        as.character(gen_error_message("image_reference_limit", list(limit = candidate$params$limit)))
      else if (identical(candidate$message_key, "model_video_count"))
        as.character(gen_error_message("model_video_limit", list(limit = candidate$params$limit)))
      else candidate$reason
    }
  }
  result
}
