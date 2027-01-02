# Validate all local inputs before uploading an asset to the project. Images
# travel inline. Audio and video tickets are reused by quote and creation.
.vgenv_media <- function(path, role, budget) {
  fail <- function() .gen_stop("vgenv_media",stage="preflight",outcome="not_started")
  kind <- if (role=="reference_clip") "video" else if (role %in% c("audio","reference_sound")) "audio" else "image"
  limit <- switch(kind, image=5, audio=50, video=200)*1024^2
  if (!.gen_scalar(path) || !isTRUE(file.size(path)<=limit) || dir.exists(path)) fail()
  meta <- tryCatch(.gen_video_probe(path,kind,budget()),error=function(e) fail())
  allowed <- switch(kind, image=c("image/jpeg","image/png","image/webp"),
    video="video/mp4", audio=c("audio/mpeg","audio/wav"))
  if (!meta$mime %in% allowed || meta$bytes>limit) fail()
  if (role=="audio" && (meta$duration_seconds>15 || !isTRUE(meta$channels %in% 1:2) ||
      !isTRUE(meta$sample_rate>=8000 && meta$sample_rate<=96000))) fail()
  meta$path <- path
  meta
}

.vgenv_body <- function(a,budget) {
  p <- .vgenv_profile(a$model)
  roles <- c("image","last_image","add_img","audio","reference_clip","reference_sound","source_video")
  inputs <- rep(roles, lengths(a[roles]))
  resolution <- a$resolution %||% "768p"
  duration <- a$duration_seconds %||% 5L
  ratio <- a$aspect_ratio %||% "16:9"
  # A frozen workflow can narrow the combinations but cannot extend the adapter.
  if (is.null(p) || !resolution %in% names(p$rates) || !duration %in% .vgenv_duration(resolution) ||
      !ratio %in% .vgenv_ratios ||
      !.gen_match_routes(.vgenv_routes(a$model),"video.generate",inputs,TRUE)$compatible)
    .gen_stop("vgenv_configuration",stage="preflight",outcome="not_started")
  prompt <- trimws(.genflow_prepare_prompt(a$prompt,a$add))
  if (!.gen_scalar(prompt) || nchar(prompt)<5L || nchar(prompt)>30000L)
    .gen_stop("vgenv_prompt",stage="preflight",outcome="not_started")
  body <- list(model=p$model, tier=p$tier, prompt=prompt, resolution=resolution,
    duration=duration, aspect_ratio=ratio)
  if (!is.null(a$seed)) body$seed <- a$seed
  if (!is.null(a$prompt_optimization)) body$prompt_optimization <- list(mode=a$prompt_optimization)
  if (!is.null(a$audio_mode)) body$audio_mode <- a$audio_mode
  if (resolution=="1080p" && p$tier %in% c("fast","standard")) body$deoil <- TRUE
  media <- list()
  for (role in unique(inputs))
    media[[role]] <- lapply(a[[role]],.vgenv_media,role=role,budget=budget)
  if (isTRUE(a$preserve_source_audio)) {
    if (!isTRUE(media$reference_clip[[1L]]$has_audio))
      .gen_stop("vgenv_preserve",stage="preflight",outcome="not_started")
    body$preserve_source_audio <- TRUE
  }
  image <- function(x) list(type="image_url",image_url=list(url=.gen_video_upload(x$path,x,"vgenv",budget())))
  for (role in intersect(c("image","last_image"), inputs)) {
    frame <- image(media[[role]][[1L]])
    frame$frame_type <- if (role=="image") "first_frame" else "last_frame"
    body$frame_images <- c(body$frame_images,list(frame))
  }
  if (length(media$add_img)) body$reference_images <- lapply(media$add_img,image)
  if (length(media$audio)) body$audio_guide <- .vgenv_asset(media$audio[[1L]],budget)
  if (length(media$reference_clip)) body$reference_video <- .vgenv_asset(media$reference_clip[[1L]],budget)
  if (length(media$reference_sound)) body$reference_audios <- lapply(media$reference_sound,.vgenv_asset,budget=budget)
  body
}

.vgenv_number <- function(x, max=2^53-1) {
  is.numeric(x) && length(x)==1L && is.finite(x) && x>=0 && x<=max && x==floor(x)
}

.vgenv_price <- function(price) {
  if (!is.list(price) || !.gen_scalar(price$currency) || !price$currency %in% c("USD","CNY") ||
      !.vgenv_number(price$amount_micros)) return(NULL)
  out <- list(currency=price$currency,amount_micros=price$amount_micros)
  if (.vgenv_number(price$unit_price_micros)) out$unit_price_micros <- price$unit_price_micros
  if (.gen_scalar(price$catalog_version) && grepl("^[a-zA-Z0-9_.:-]{1,120}$",price$catalog_version))
    out$catalog_version <- price$catalog_version
  out
}

.vgenv_quote <- function(body, budget) {
  q <- .vgenv_request("POST","/v4/videos/quote",body,budget())
  price <- .vgenv_price(q$price)
  for (field in c("model","tier","duration","resolution","aspect_ratio"))
    if (!is.null(q[[field]]) && !isTRUE(q[[field]]==body[[field]])) price <- NULL
  if (is.null(price) || !identical(q$object,"video.quote") || isTRUE(q$turbo))
    .gen_stop("vgenv_quote",stage="preflight",outcome="not_started")
  price
}

#' Request the vgenv project price without creating a video
#'
#' This sends the prompt and supplied media to vgenv. Referenced audio and
#' videos are uploaded as project assets. No balance is reserved. For a fully
#' offline estimate without any uploads, use [gen_video_estimate()].
#' @param prompt Movement description.
#' @param model A vgenv model and tier, such as "base/swift".
#' @param timeout Total time budget in seconds.
#' @param ... Named vgenv settings and local media accepted by [gen_video()].
#' @return The quoted currency and amount in millionths of that currency.
#'   The provider rechecks the price at creation.
#' @export
gen_video_quote <- function(prompt, model="base/swift", ..., timeout=120) {
  args <- c(list(prompt=prompt,service="vgenv",model=model),list(...))
  checked <- gen_validate_call("gen_video",args,1L)
  if (!checked$valid) .gen_validation_stop(checked$errors,"gen_video")
  .vgenv_key()
  budget <- .gen_image_budget(timeout)
  body <- .vgenv_body(checked$args,budget)
  .vgenv_quote(body,budget)
}

.vgenv_submit <- function(args, timeout, key=NULL) {
  .vgenv_key()
  if (is.null(key)) key <- paste(format(openssl::rand_bytes(16L)),collapse="")
  if (!.gen_scalar(key) || !grepl("^[!-~]{1,128}$",key,perl=TRUE) || grepl("[[:cntrl:]]",key))
    .gen_stop("invalid_combination",stage="preflight",outcome="not_started")
  budget <- .gen_image_budget(timeout)
  body <- .vgenv_body(args,budget)
  quote <- .vgenv_quote(body,budget)
  reply <- .vgenv_request("POST","/v4/videos",body,budget(),stage="submit",key=key)
  if (!.vgenv_id(reply$id)) .gen_stop("provider_response_invalid",stage="submit",outcome="unknown")
  # Do not lose an accepted ID if an optional status or price is absent.
  receipt <- list(schema_version=1L,service="vgenv",model=args$model,id=reply$id,quote=quote)
  .vgenv_receipt(receipt,reply)
}

.vgenv_states <- c("preparing","queued","running","succeeded","failed","cancelled")

.vgenv_receipt <- function(r, reply) {
  out <- list(schema_version=1L,service="vgenv",model=r$model,id=r$id,
    quote=.vgenv_price(r$quote), price=.vgenv_price(reply$price) %||% .vgenv_price(r$price))
  if (.gen_scalar(reply$status) && reply$status %in% .vgenv_states) out$status <- reply$status
  if (.vgenv_number(reply$progress,100)) out$progress <- reply$progress
  if (.vgenv_number(reply$queue_position)) out$queue_position <- reply$queue_position
  seed <- reply$seed %||% r$seed
  if (.vgenv_number(seed,281474976710654)) out$seed <- seed
  out
}

.vgenv_detail <- function(r,timeout) {
  reply <- .vgenv_request("GET",paste0("/v4/videos/",r$id),timeout=timeout,stage="poll")
  p <- .vgenv_profile(r$model)
  if (!identical(reply$id,r$id) || !.gen_scalar(reply$status) || !reply$status %in% .vgenv_states ||
      !identical(reply$model %||% p$model,p$model) || !identical(reply$tier %||% p$tier,p$tier))
    .gen_stop("provider_response_invalid",stage="poll",outcome="unknown")
  reply
}

.vgenv_poll <- function(r, timeout) {
  reply <- .vgenv_detail(r, timeout)
  state <- switch(reply$status, succeeded="ready", failed="failed", cancelled="failed", "pending")
  list(state=state,receipt=.vgenv_receipt(r,reply))
}

.vgenv_file <- function(r,budget) {
  # Signed output URLs expire. Only obtain one at collection time.
  reply <- .vgenv_detail(r,budget())
  if (!identical(reply$status,"succeeded") || !is.list(reply$output))
    .gen_stop("provider_response_invalid",stage="download",outcome="unknown")
  receipt <- .vgenv_receipt(r,reply)
  list(path=.vgenv_signed(reply$output$url,budget),receipt=receipt)
}

#' Request cancellation of a pending vgenv video
#'
#' The provider can cancel only preparing or queued jobs. A job can start
#' between polling and the request. Check the returned status before retrying.
#' @inheritParams gen_video_poll
#' @return The same state and updated receipt as [gen_video_poll()].
#' @export
gen_video_cancel <- function(receipt,timeout=60) {
  r <- .gen_video_check_receipt(receipt)
  if (r$service!="vgenv") .gen_stop("invalid_combination",stage="preflight",outcome="not_started")
  budget <- .gen_image_budget(timeout)
  status <- .vgenv_poll(r,budget())
  if (!status$receipt$status %in% c("preparing","queued")) return(status)
  tryCatch(.vgenv_request("DELETE",paste0("/v4/videos/",r$id),timeout=budget(),stage="poll"),
    genflow_error=function(e) if (!identical(e$diagnostic$code,"vgenv_conflict")) stop(e))
  .vgenv_poll(status$receipt,budget())
}
