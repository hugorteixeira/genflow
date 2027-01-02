# v4 uses separate model and tier fields. Keep their joint identity in agents,
# catalogs and receipts, never infer a remote route from a free-form model ID.
.vgenv_tiers <- c("swift","fast","standard","enhanced","quality")
.vgenv_ratios <- c("16:9","9:16","1:1","4:3","3:4","3:2","2:3","21:9")
.vgenv_duration <- function(resolution) switch(resolution, "480p"=4:15, "768p"=2:15, "1080p"=5:15)

.vgenv_profile <- function(id) {
  if (!.gen_scalar(id)) return(NULL)
  parts <- strsplit(id, "/", fixed=TRUE)[[1L]]
  if (length(parts) != 2L || !identical(paste(parts, collapse="/"), id) ||
      !parts[1] %in% c("base","cinematic","origin") || !parts[2] %in% .vgenv_tiers) return(NULL)
  # Public USD display rates in micros/second (api.vgenv.com/v1/billing/config).
  # Server quotes and charges can use a different currency and catalog version.
  rates <- if (parts[1] == "origin") rbind(
    "480p"=c(2250,2250,3750,6000,7500),
    "768p"=c(2925,4500,7500,12000,15000)
  ) else rbind(
    "480p"=c(1500,1500,2250,4500,6000),
    "768p"=c(1950,3000,4500,9000,12000),
    "1080p"=c(4500,6000,7500,10500,13500))
  list(model=parts[1], tier=parts[2], rates=rates[,match(parts[2], .vgenv_tiers)])
}

.vgenv_routes <- function(model) {
  p <- .vgenv_profile(model)
  if (is.null(p)) return(list())
  route <- function(inputs, required=character(), images=9L) {
    .gen_route("video.generate", inputs, "video", required, "vgenv", model,
      limits=list(max_images=images, max_references=9L, max_videos=1L, max_sounds=3L, durations=as.list(2:15),
        resolutions=as.list(names(p$rates)), aspect_ratios=as.list(.vgenv_ratios)))
  }
  frames <- c("image","last_image")
  routes <- list(route(frames, images=2L),
    route(c("add_img","reference_clip","reference_sound")))
  if (p$tier != "swift") {
    routes <- c(routes, list(route(c(frames, "audio"), c("image","audio"), 2L),
      route(c(frames, "audio"), c("last_image","audio"), 2L)))
    if (p$model == "base")
      routes <- c(routes, list(route(c("image","add_img"), c("image","add_img"), 10L)))
    if (model == "base/fast")
      routes <- c(routes, list(route(c("audio","add_img"), c("audio","add_img"))))
  }
  routes
}

.vgenv_validate_media <- function(args, roles, bindings_known, add) {
  issue <- function(field, code) add(field, gen_error_message(code), code)
  if (is.null(.vgenv_profile(args$model))) return(issue("model","unsupported_model_inputs"))
  if (.gen_scalar(args[["prompt"]]) && (is.null(args[["add"]]) || .gen_scalar(args[["add"]]))) {
    n <- nchar(trimws(.genflow_prepare_prompt(args[["prompt"]], args[["add"]])), type="chars")
    if (n > 30000L || (bindings_known && n < 5L)) issue("prompt","vgenv_prompt")
  }
  if (identical(args$audio_mode,"guide_only") && bindings_known && !"audio" %in% roles)
    issue("audio_mode","vgenv_guide")
  if (isTRUE(args$preserve_source_audio) && ((bindings_known && !"reference_clip" %in% roles) ||
      !is.null(args$audio_mode) && !identical(args$audio_mode,"full")))
    issue("preserve_source_audio","vgenv_preserve")
  if (identical(args$resolution,"1080p") && "reference_clip" %in% roles ||
      all(c("add_img","audio") %in% roles) && !identical(args$resolution %||% "768p","768p"))
    issue("resolution","invalid_combination")
}

#' Estimate ordinary vgenv video generation without network access
#'
#' Uses the public USD display rates for Base, Cinematic and Origin, without
#' add-ons or credits. This is not a reservation or the project's billing rate.
#' @param model A vgenv model and tier, such as "base/swift".
#' @param duration_seconds Requested duration of each clip.
#' @param resolution Output resolution.
#' @param qty Number of clips.
#' @return A list with estimated unit and total prices in USD micros.
#' @export
gen_video_estimate <- function(model="base/swift", duration_seconds=5L, resolution="768p", qty=1L) {
  p <- .vgenv_profile(model)
  if (is.null(p) || !.gen_scalar(resolution) || !resolution %in% names(p$rates) ||
      !is.numeric(duration_seconds) || length(duration_seconds)!=1L ||
      !duration_seconds %in% .vgenv_duration(resolution) || !is.numeric(qty) || length(qty)!=1L ||
      !is.finite(qty) || qty<1 || qty!=floor(qty) || qty>.Machine$integer.max)
    .gen_stop("invalid_combination", stage="preflight", outcome="not_started")
  unit <- p$rates[[resolution]]
  list(service="vgenv", model=model, resolution=resolution, duration_seconds=duration_seconds,
    qty=qty, currency="USD", unit_price_micros=unit, amount_micros=unit*duration_seconds*qty,
    source="estimate")
}

.vgenv_controls <- function(schema, args) {
  schema$properties$seed$description <- "Se ficar em branco, a vgenv escolhe a semente e a devolve no recibo."
  schema$properties$duration_seconds$description <- "Padr\u00e3o de 5 segundos."
  schema$properties$resolution$description <- "Padr\u00e3o de 768p."
  schema$properties$aspect_ratio$description <- "Padr\u00e3o de 16:9."
  schema$properties$prompt_optimization$description <- "Por padr\u00e3o, a vgenv otimiza o texto antes da gera\u00e7\u00e3o."
  schema$properties$audio_mode$description <- "Por padr\u00e3o, o v\u00eddeo inclui \u00e1udio completo. Somente a fala guia exige um adendo de fala."
  schema$properties$preserve_source_audio$description <- "Requer um clipe com \u00e1udio e o modo de \u00e1udio completo."
  schema$properties$add_img$maxItems <- 9L
  schema[["x-ui"]]$help <- "MiniMax H3 na vgenv. Use quadros ou refer\u00eancias. A API confirma a configura\u00e7\u00e3o e a tarifa do projeto antes de gerar."
  schema[["x-ui"]]$video_price <- tryCatch(gen_video_estimate(args$model,
    args$duration_seconds %||% 5L, args$resolution %||% "768p"), error=function(e) NULL)
  schema
}

.vgenv_rows <- function(ids) {
  lapply(ids, function(id) {
    p <- .vgenv_profile(id)
    title <- paste("MiniMax H3", tools::toTitleCase(p$model), "\u00b7", tools::toTitleCase(p$tier))
    .gen_catalog_row("vgenv",id,"Video",title,.vgenv_routes(id),
      pricing=paste0("USD ",format(p$rates[["768p"]]/1e6, scientific=FALSE),"/s (768p)"))
  })
}

.vgenv_catalog <- function() {
  ids <- unlist(lapply(c("base","cinematic"),function(x) paste(x,.vgenv_tiers,sep="/")))
  do.call(rbind, .vgenv_rows(ids))[c("service","model","type","pricing","description")]
}

# Only list recognized, published combinations. Never replace the last good
# catalog with an empty one if discovery returns an unexpected response.
.vgenv_model_ids <- function(result) {
  models <- result$data %||% result$models %||% result$configurations
  if (is.list(models) && !is.null(models$models)) models <- models$models
  ids <- unlist(lapply(models, function(entry) {
    if (.gen_scalar(entry)) return(entry)
    if (!is.list(entry)) return(NULL)
    id <- entry[["model"]] %||% entry$id %||% entry$model_id
    if (!.gen_scalar(id) || identical(entry$enabled,FALSE)) return(NULL)
    configs <- entry$configurations %||% entry$tiers %||% entry$tier
    if (!length(configs)) return(id)
    unlist(lapply(configs, function(x) {
      if (is.list(x) && (identical(x$enabled,FALSE) || isTRUE(x$turbo) ||
          identical(x$creation_intent,"person_replacement"))) return(NULL)
      tier <- if (is.list(x)) x$tier %||% x$id else x
      if (.gen_scalar(tier)) paste(id,tier,sep="/")
    }),use.names=FALSE)
  }),use.names=FALSE)
  unique(Filter(function(id) !is.null(.vgenv_profile(id)),ids))
}

.update_models_vgenv <- function(directory=NULL, verbose=TRUE) {
  result <- .vgenv_request("GET","/v4/models",timeout=60,stage="management")
  ids <- .vgenv_model_ids(result)
  if (!length(ids)) .gen_stop("provider_response_invalid",stage="management",outcome="failed")
  .gen_catalog_write(.vgenv_rows(ids),"vgenv",.genflow_resolve_models_dir(directory))
}
