# Installed transport capabilities complement common and registered schemas.
.gen_adapter_schema <- function(id) {
  key <- paste0("adapter:", id)
  if (!exists(key, .gen_contract_cache, inherits = FALSE)) {
    path <- system.file("adapter-schemas", paste0(id, ".json"), package = "genflow")
    schema <- tryCatch(jsonlite::read_json(path, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(schema) || !gen_check_schema(schema)$valid)
      .gen_validation_stop(list(.gen_issue("invalid_contract_catalog", "")))
    .gen_contract_cache[[key]] <- schema
  }
  .gen_contract_cache[[key]]
}

.gen_native_tts_schema <- function(model) {
  if (.gen_is_mimi(model)) return(.gen_mimi_schema(.gen_adapter_schema("voxcpm2-tts")))
  .gen_adapter_schema(if (.gen_is_drama3(model)) "fish_drama3" else "voxcpm2-tts")
}

# Adapter restrictions are shared by validation and form projection. Schemas
# supplied by users can narrow these limits, never enable an unsupported route.
.gen_argument_rules <- function(contract, args, bound = character()) {
  rules <- list(); props <- contract$arguments$properties
  put <- function(key, schema, code, disabled = FALSE, message = code, unsupported = FALSE) {
    if (key %in% names(props)) rules[[key]] <<- list(schema = schema, code = code, message = message, disabled = disabled, unsupported = unsupported)
  }
  fixed <- function(key, values, code, message = code, unsupported = TRUE) put(key, list(enum = values), code, TRUE, message, unsupported = unsupported)
  service <- args$service; block <- contract$id
  if (!.gen_scalar(service)) return(rules)
  if (block == "gen_3d" && !"model" %in% bound) {
    profile <- tryCatch(.gen_3d_profile(service,args$model),error=function(e) NULL)
    deadline <- props$timeout_api[["x-default-by"]]$values[[service]]
    if (!is.null(deadline)) put("timeout_api",list(default=deadline),"invalid_combination")
    if (!length(profile$resolutions)) fixed("resolution",list(NULL),"invalid_combination")
    else put("resolution",list(enum=c(list(NULL),profile$resolutions)),"invalid_combination")
    if (!isTRUE(profile$rigging)) fixed("rigging",list(FALSE),"invalid_combination")
  }
  if (block == "gen_tts") {
    if(service %in% c("gemini","openrouter","qwencloud")) fixed("speed",list(1),"invalid_combination")
    if (service == "local-native") {
      native <- .gen_native_tts_schema(args$model)$properties
      for (key in names(native))
        put(key, native[[key]], if (.gen_is_mimi(args$model) && key %in% c("instructions","model_options","seed","steps")) "tts_mimi_fixed" else "tts_native_parameter", disabled = isTRUE(native[[key]][["x-ui"]]$disabled),
          unsupported = isTRUE(native[[key]][["x-ui"]]$unsupported))
    } else {
      native <- c("reference_audio", names(Filter(function(p) "local-native" %in% unlist(p[["x-ui"]]$service), props)))
      for (key in native) {
        # These policy flags do not affect remote transports.
        policy <- key %in% c("reference_consent", "spoken_disclaimer", "marking_responsibility")
        fixed(key, if (policy) list(TRUE, FALSE) else list(props[[key]]$default), "tts_native_parameter")
      }
    }
  }
  if (block %in% c("gen_txt","gen_img")) {
    cap <- tryCatch(gen_capabilities(service,args$model),error=function(e) NULL)
    supported <- if(block=="gen_txt") isTRUE(unname(cap$adapter_features["vision"])) else isTRUE(cap$image_references$supported)
    if (!is.null(cap) && !supported) fixed("add_img",list(NULL),"image_not_supported")
  }
  # Retain legacy values in saved calls. These parameters do not control
  # the synchronous OpenAI image endpoint.
  if (block == "gen_img" && service == "openai")
    for (key in c("temp", "steps", "model_version", "poll_interval", "replicate_input"))
      put(key, list(), "invalid_combination", disabled = TRUE, unsupported = TRUE)
  if (.gen_is_flux3(block, service, args$model)) {
    for (key in c("model_version", "poll_interval", "replicate_input"))
      fixed(key, list(props[[key]]$default), "invalid_combination")
    native <- .gen_flux3_schema()$properties
    put("temp", native$temp, "image_native_guidance", disabled = TRUE)
    for (key in c("h", "y", "steps")) put(key, native[[key]], "invalid_combination")
  }
  if (block == "gen_video" && !"model" %in% bound && .gen_scalar(args$model)) {
    profile <- NULL
    if (service == "local-native") {
      fixed("poll_interval", list(props$poll_interval$default), "invalid_combination")
      put("seed",list(maximum=2147483647),"invalid_combination")
      profile <- .gen_native_video_profiles[[args$model]]
      if (!isTRUE(profile$negative)) fixed("negative_prompt", list(NULL), "invalid_combination")
      if (isTRUE(profile$fixed_steps)) fixed("steps", list(NULL, profile$steps), "invalid_combination")
      choices <- profile$step_choices
      if (length(choices)) {
        title <- if (length(choices) == 1L) sprintf("Passos de geração (%d fixos)", profile$steps)
                 else sprintf("Passos de geração (padrão %d)", profile$steps)
        put("steps", list(enum = c(list(NULL), as.list(choices)), default = profile$steps,
                          minimum = min(choices), maximum = max(choices), title = title),
            "invalid_combination", disabled = length(choices) == 1L)
      }
    } else {
      for (key in c("steps", if (service != "vgenv") "seed", "negative_prompt")) fixed(key, list(NULL), "invalid_combination")
    }
    if (service != "vgenv") {
      for (key in c("prompt_optimization","audio_mode","preserve_source_audio")) fixed(key,list(NULL),"invalid_combination")
      put("reference_sound", list(type=list("string","null")), "invalid_combination")
    }
    routes <- Filter(function(r) identical(r$operation,"video.generate") && !is.null(r$transport), gen_model_routes(service,args$model))
    if (length(routes)) {
      supported_inputs <- unique(unlist(lapply(routes,`[[`,"inputs"),use.names=FALSE))
      for (key in c("image","last_image","add_img","audio","source_video","reference_clip","reference_sound"))
        if (!key %in% supported_inputs) fixed(key,list(NULL),"unsupported_model_inputs")
      collect <- function(keys) unique(unlist(lapply(routes,function(r) unlist(r$limits[keys],use.names=FALSE)),use.names=FALSE))
      res <- unique(tolower(.gen_video_tokens(collect(c("resolutions","supported_resolutions")))))
      if (.gen_scalar(args$resolution) && is.null(args$aspect_ratio) &&
          any(vapply(routes,function(r) !is.null(.gen_video_exact(r$limits,args$resolution)),logical(1))))
        res <- union(res,args$resolution)
      # Old H3 drafts can explicitly request an engine preview. A frozen
      # catalog from 0.0.61 must never re-enable the removed 720p crop.
      preview <- .gen_scalar(args$resolution) && args$resolution %in% profile$previews
      if (!is.null(profile$canvases)) res <- intersect(res, profile$resolutions)
      if (preview) res <- union(res, args$resolution)
      if (!is.null(profile$canvases) && identical(args$resolution, "720p"))
        put("resolution", list(enum = c(list(NULL),as.list(res))), "video_h3_720p")
      else if (length(res)) put("resolution",list(enum=c(list(NULL),as.list(res))),"invalid_combination")
      else fixed("resolution",list(NULL),"invalid_combination")
      ratios <- .gen_video_tokens(collect(c("aspect_ratios","supported_aspect_ratios")),TRUE)
      if (preview) ratios <- intersect(ratios, c("16:9","9:16","1:1","4:3","3:4"))
      if (length(ratios)) put("aspect_ratio",list(enum=c(list(NULL),as.list(ratios))),"invalid_combination")
      else fixed("aspect_ratio",list(NULL),"invalid_combination")
      durs <- suppressWarnings(as.integer(collect(c("durations","supported_durations"))))
      durs <- durs[!is.na(durs) & durs >= 2L & durs <= props$duration_seconds$maximum]
      if (!is.null(profile$canvases) && .gen_scalar(args$resolution) &&
          args$resolution %in% c("360p","480p") && is.numeric(args$duration_seconds) &&
          length(args$duration_seconds) == 1L && args$duration_seconds %in% 2:4)
        durs <- c(durs, args$duration_seconds)
      if (service == "vgenv") {
        resolution <- if (.gen_scalar(args$resolution) && args$resolution %in% res) args$resolution else "768p"
        durs <- intersect(durs,.vgenv_duration(resolution))
        if (resolution == "1080p") fixed("reference_clip",list(NULL),"unsupported_model_inputs")
      }
      if (length(durs)) {
        limits <- list(minimum=min(durs),maximum=max(durs))
        if (length(unique(durs)) < max(durs)-min(durs)+1L)
          limits$enum <- c(list(NULL),as.list(sort(unique(durs))))
        put("duration_seconds",limits,"invalid_combination")
      }
      else fixed("duration_seconds",list(NULL),"invalid_combination")
    }
  }
  if (block == "gen_txt") {
    if (service == "openai" && !"model" %in% bound && .gen_scalar(args$model)) {
      record <- .openai_record(args$model)
      if (length(record$effort))
        put("reasoning", list(enum = c(list(NULL), as.list(record$effort))), "openai_effort_invalid")
      if (!.genflow_openai_sampling(args$model, args$reasoning))
        put("temp", list(), "openai_temperature_unsupported", disabled = TRUE, unsupported = TRUE)
    }
    if (service != "openai") fixed("max_output_tokens", list(NULL), "invalid_combination", "only_openai_tokens")
    if (!service %in% c("ollama", "llamacpp", "unsloth")) fixed("base_url", list(NULL), "invalid_combination", "only_local_base_url")
  }
  if (block %in% c("gen_music", "gen_sfx")) {
    if (service == "elevenlabs") {
      put("format", list(enum = as.list(if (block == "gen_sfx") c("mp3", "wav", "opus") else c("mp3", "opus"))), "sound_format_unsupported")
      if (block == "gen_music") {
        if (!is.null(args$lyrics)) put("duration_seconds", list(maximum = 120), "sound_duration_unsupported")
        else if (!"lyrics" %in% bound || isTRUE(args$instrumental)) fixed("seed", list(NULL), "sound_seed_unsupported", unsupported = FALSE)
      }
    }
    if(service %in% c("gemini","openrouter")) {
      fixed("format",list("mp3"),"sound_format_unsupported")
      fixed("seed",list(NULL),"sound_seed_unsupported")
      fixed("base_url",list(NULL),"sound_base_url_invalid")
      if(grepl("lyria-3-clip", args$model %||% "",fixed=TRUE)) fixed("duration_seconds",list(30),"sound_duration_unsupported")
    }
    if (service == "acestep") put("duration_seconds", list(minimum = 10), "sound_duration_unsupported")
    if (service == "local-native") {
      fixed("base_url", list(NULL), "sound_base_url_invalid")
      fixed("loop", list(FALSE), "invalid_combination")
      fixed("prompt_influence", list(0.3), "invalid_combination")
      if (identical(args$model, "stable-audio-3-medium")) {
        fixed("instrumental", list(TRUE), "invalid_combination")
        fixed("lyrics", list(NULL), "invalid_combination")
        if (block == "gen_music") put("duration_seconds", list(maximum = 380), "sound_duration_unsupported")
      }
    }
  }
  rules
}

.gen_validate_argument_rules <- function(contract, args, usable, add, bound, bindings_known = TRUE) {
  rules <- .gen_argument_rules(contract, args, bound)
  for (key in names(rules)) {
    rule <- rules[[key]]
    # Video input combinations are checked together by the route matcher.
    if (rule$code == "unsupported_model_inputs") next
    if (bindings_known && key %in% bound && isTRUE(rule$disabled) || usable(key) && length(.gen_schema_errors(args[[key]], rule$schema)))
      add(key, gen_error_message(rule$message), rule$code)
  }
}

# This is a control projection, not a second validator. Preserve common labels
# and ownership; intersect choices/ranges instead of broadening the base schema.
.gen_form_property <- function(base, extra) {
  if (is.null(extra)) return(base)
  out <- .genflow_merge_fields(base, extra)
  for (key in c("x-owner", "x-runtime-only", "x-ui")) if (key %in% names(base)) out[key] <- base[key]
  # Presentation metadata may hide an unsupported control, but a profile
  # cannot turn an adapter restriction back into an available feature.
  if (!is.null(base[["x-ui"]]$unsupported) || !is.null(extra[["x-ui"]]$unsupported))
    out[["x-ui"]]$unsupported <- isTRUE(base[["x-ui"]]$unsupported) || isTRUE(extra[["x-ui"]]$unsupported)
  if (!is.null(base$type) && !is.null(extra$type)) {
    types <- intersect(unlist(base$type), unlist(extra$type))
    if ("integer" %in% unlist(base$type) && "number" %in% unlist(extra$type) ||
        "number" %in% unlist(base$type) && "integer" %in% unlist(extra$type)) types <- union(types, "integer")
    out$type <- as.list(types)
  }
  for (key in c("minimum", "exclusiveMinimum", "minLength", "minItems"))
    if (!is.null(base[[key]]) && !is.null(extra[[key]])) out[[key]] <- max(base[[key]], extra[[key]])
  for (key in c("maximum", "exclusiveMaximum", "maxLength", "maxItems"))
    if (!is.null(base[[key]]) && !is.null(extra[[key]])) out[[key]] <- min(base[[key]], extra[[key]])
  choices <- extra$enum %||% base$enum
  if (!is.null(choices)) out$enum <- Filter(function(x) !length(.gen_schema_errors(x, base)) && !length(.gen_schema_errors(x, extra)), choices)
  if (length(base$properties) || length(extra$properties)) {
    keys <- union(names(base$properties), names(extra$properties))
    out$properties <- stats::setNames(lapply(keys, function(key) .gen_form_property(base$properties[[key]] %||% list(), extra$properties[[key]])), keys)
    out$required <- as.list(union(unlist(base$required), unlist(extra$required)))
  }
  out
}

#' Resolve the editable configuration of a block
#'
#' Offline projection of the immutable block, optional service/model snapshot,
#' and installed adapter restrictions. This never generates content or writes
#' configuration. Execution and imports still use [gen_validate_call()].
#' @param block Exact generator/block identifier.
#' @param service Provider ID.
#' @param model Exact model ID or NULL to use the block default.
#' @param version Pinned block contract version.
#' @param parameters Explicit editable arguments, including an optional frozen
#'   `parameter_schema`. Values are never discarded or repaired.
#' @param resolve Look up the current service/model profile only when no frozen
#'   profile is supplied. FALSE uses only the supplied parameter configuration.
#' @param directory Optional parameter registry directory, as in [gen_models()].
#' @return `arguments` for controls (including `x-ui.unsupported`, `disabled` and `reason`), the
#'   selected `parameter_schema`, `valid`, and canonical `errors`. Image and video
#'   configurations share `arguments[["x-ui"]]$media_size` for pixel presets,
#'   exact sizes, provider choices or provider-controlled output. For images,
#'   `image_size` is a compatibility alias. The projection
#'   is not a standalone validation schema: cross-field rules and multiple
#'   patterns remain enforced by the canonical validator. Complex values are
#'   editable as JSON. Absence of a profile property inherits the base contract.
#' @export
gen_block_configuration <- function(block, service, model = NULL, version = NULL,
                                    parameters = list(), resolve = FALSE, directory = NULL) {
  contract <- .gen_call_contract(block, version)
  .gen_management_flag(resolve, "resolve")
  .gen_management_assert(.gen_object(parameters), "parameters")
  if (block %in% c("gen_img","gen_video") && !is.null(directory)) {
    previous <- options(genflow.models_dir=.gen_management_path(directory,"directory"))
    on.exit(options(previous),add=TRUE)
  }
  props <- contract$arguments$properties
  args <- parameters; args$service <- service
  if (!is.null(model)) args$model <- .gen_media_profile(service, model, block)
  args <- .gen_argument_defaults(.gen_apply_defaults(args, contract$arguments), contract)
  if (resolve && "parameter_schema" %in% names(props) && is.null(parameters$parameter_schema)) {
    args$parameter_schema <- gen_resolve_parameter_schema(args$service, args$model, block, directory = directory)
    parameters["parameter_schema"] <- list(args$parameter_schema)
  }
  explicit <- parameters
  for (key in intersect(c("service", "model"), names(props))) explicit[key] <- args[key]
  checked <- .gen_prepare_call(block, explicit, version,
    bound = setdiff(names(contract$inputs), names(explicit)), bindings_known = FALSE)
  owned <- names(Filter(function(p) identical(p[["x-owner"]], "runtime"), props))
  for (key in intersect(names(parameters), owned)) checked$errors <- c(checked$errors,
    list(.gen_issue("backend_owned_argument", .gen_pointer("/args", key), params = list(argument = key))))
  checked$errors <- .gen_diagnostic_context(checked$errors, block = block, version = contract$version)
  checked$valid <- !length(checked$errors)
  profile <- checked$args$parameter_schema
  usable_profile <- tryCatch(!is.null(profile) && !length(.gen_parameter_snapshot_errors(profile,
    checked$args$service, checked$args$model, block, TRUE)), error = function(e) FALSE)
  schema <- contract$arguments
  if (block == "gen_tts" && identical(checked$args$service, "local-native"))
    schema[["x-ui"]]$help <- .gen_native_tts_schema(checked$args$model)$description
  rules <- .gen_argument_rules(contract, checked$args, unlist(checked$pending))
  for (key in names(rules)) {
    schema$properties[[key]] <- .gen_form_property(schema$properties[[key]], rules[[key]]$schema)
    if (isTRUE(rules[[key]]$unsupported)) schema$properties[[key]][["x-ui"]]$unsupported <- TRUE
    if (rules[[key]]$disabled) {
      schema$properties[[key]][["x-ui"]]$disabled <- TRUE
      schema$properties[[key]][["x-ui"]]$reason <- gen_error_message(rules[[key]]$message)
    }
  }
  if (block == "gen_video" && identical(checked$args$service, "local-native") && .gen_scalar(checked$args$model)) {
    video <- .gen_native_video_profiles[[checked$args$model]]
    if (!is.null(video$canvases)) schema <- .gen_h3_controls(schema, video, checked$args)
  }
  if (block == "gen_video" && identical(checked$args$service,"vgenv") && .gen_scalar(checked$args$model))
    schema <- .vgenv_controls(schema, checked$args)
  # The adapter can describe its own fields without resolving or pinning a
  # profile. Never return a partial snapshot as a reusable parameter_schema.
  projection <- if (usable_profile) profile$schema else if (is.null(profile) && block == "gen_img") {
    if (identical(checked$args$service, "openai")) .gen_openai_image_profile(checked$args$model)
    else if (.gen_is_flux3(block, checked$args$service, checked$args$model)) .gen_flux3_schema()
  }
  if (!is.null(projection)) {
    for (key in intersect(names(props), names(projection$properties)))
      schema$properties[[key]] <- .gen_form_property(schema$properties[[key]], projection$properties[[key]])
    schema$required <- as.list(union(unlist(schema$required), unlist(projection$required)))
  }
  if ("model_options" %in% names(props)) {
    options <- schema$properties$model_options
    options[["x-ui"]]$hidden <- FALSE
    transport <- if (.gen_scalar(checked$args$service)) .gen_model_options_transport(block, checked$args$service, checked$args$model) else "none"
    if (transport == "none" || !is.null(profile) && !usable_profile ||
        !transport %in% c("voxcpm2", "fish_drama3") && is.null(projection$properties$model_options)) {
      if (transport == "none") options[["x-ui"]]$unsupported <- TRUE
      options[["x-ui"]]$disabled <- TRUE
      options[["x-ui"]]$reason <- gen_error_message(if (transport == "none") "model_options_unsupported" else "parameter_schema_required")
    } else if (transport %in% c("voxcpm2", "fish_drama3")) {
      supported <- names(rules$model_options$schema$properties)
      for (key in setdiff(names(options$properties), supported))
        options$properties[[key]][["x-ui"]] <- list(disabled = TRUE, unsupported = TRUE, reason = gen_error_message("model_options_unsupported"))
    }
    schema$properties$model_options <- options
  }
  if (block == "gen_tts" && identical(checked$args$service, "local-native") && .gen_is_mimi(checked$args$model)) {
    schema[["x-ui"]]$voice_profile <- .mimi$id
    for (key in c("model_options", "steps", "seed", "reference_identity", "instructions", "reference_audio")) {
      schema$properties[[key]][["x-ui"]]$disabled <- TRUE
      schema$properties[[key]][["x-ui"]]$reason <- schema[["x-ui"]]$help
    }
  }
  if (block == "gen_img") {
    schema <- .gen_image_controls(schema,checked$args,directory)
    schema[["x-ui"]]$media_size <- schema[["x-ui"]]$image_size
  }
  if (block == "gen_video") schema <- .gen_video_controls(schema,checked$args,directory)
  list(block = block, contract_version = contract$version, arguments = schema,
    parameter_schema = profile, valid = checked$valid, errors = checked$errors)
}
