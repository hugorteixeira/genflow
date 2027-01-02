# Qualified endpoints only. A Video catalog row alone is not a transport contract.
.gen_video_profile <- function(service, model) {
  if (service == 'fal' && model %in% c('fal-ai/kling-video/ai-avatar/v2/standard','fal-ai/kling-video/ai-avatar/v2/pro'))
    return(list(image='image_url',audio='audio_url',max_seconds=300))
  if (service == 'replicate' && model == 'wan-video/wan-2.2-s2v')
    return(list(image='image',audio='audio',max_seconds=60))
  NULL
}
.gen_video_check_receipt <- function(receipt) {
  if (!is.list(receipt) || !is.numeric(receipt$schema_version) || length(receipt$schema_version)!=1L || is.na(receipt$schema_version) || receipt$schema_version!=1L ||
      !.gen_scalar(receipt$id) || !grepl('^[A-Za-z0-9_-]{1,200}$',receipt$id) ||
      !.gen_scalar(receipt$service) || !.gen_scalar(receipt$model) ||
      (receipt$service == "modal" && (!identical(receipt$model, .gen_modal_model) ||
        !grepl("^fc-[A-Za-z0-9_-]{8,100}$", receipt$id))) ||
      (receipt$service == "vgenv" && is.null(.vgenv_profile(receipt$model))) ||
      !receipt$service %in% c("vgenv","modal","fal","replicate","gemini","openrouter","qwencloud") ||
      !grepl("^[A-Za-z0-9_.-]+(/[A-Za-z0-9_.-]+)*$",receipt$model) || any(strsplit(receipt$model,"/",fixed=TRUE)[[1]] %in% c(".",".."))) stop('Invalid video receipt.',call.=FALSE)
  # Older RDS receipts retain the OpenSSL class on the hexadecimal string.
  audio_hash <- receipt[["audio_sha256"]]
  if (is.character(audio_hash) && inherits(audio_hash, "sha256")) {
    receipt$audio_sha256 <- unclass(audio_hash)
  }
  receipt
}
.gen_video_url <- function(receipt, status=FALSE) {
  r <- .gen_video_check_receipt(receipt)
  if (r$service=='replicate') return(paste0('https://api.replicate.com/v1/predictions/',r$id))
  # Fal queue lifecycle addresses use the application id, not its subpath.
  if(!is.null(r$queue_url)) {
    expected <- paste0("/requests/",r$id)
    if(!.gen_scalar(r$queue_url) || !grepl("^https://queue[.]fal[.]run/([A-Za-z0-9_.-]+/)+requests/[A-Za-z0-9_-]+$",r$queue_url) ||
       !endsWith(r$queue_url,expected)) stop("Invalid fal queue receipt.")
    return(paste0(r$queue_url,if(status) "/status" else ""))
  }
  app <- paste(head(strsplit(r$model,'/',fixed=TRUE)[[1]],2),collapse='/')
  paste0('https://queue.fal.run/',app,'/requests/',r$id,if(status) '/status' else '')
}
.gen_video_http <- function(service, method, url, body=NULL, timeout=60, file=NULL, mime=NULL) {
  host <- if(service=='fal') 'queue.fal.run' else 'api.replicate.com'
  parsed <- httr::parse_url(url)
  if (!identical(parsed$scheme,'https') || !identical(parsed$hostname,host) || length(parsed$port) || length(parsed$username) || length(parsed$password)) stop('Invalid provider URL.')
  token <- if(service=='fal') .genflow_first_env(c('FAL_API_KEY','FAL_KEY')) else Sys.getenv('REPLICATE_API_TOKEN')
  if (!nzchar(token)) .gen_stop('missing_credential',params=list(credential=if(service=='fal') 'FAL_API_KEY' else 'REPLICATE_API_TOKEN'),stage='preflight')
  headers <- httr::add_headers(Authorization=paste(if(service=='fal') 'Key' else 'Bearer',token))
  args <- list(url=url,headers,httr::timeout(timeout),httr::config(followlocation=0))
  if(method=='POST') {
    args$body <- if(is.null(file)) body else list(content=httr::upload_file(file,type=mime))
    args$encode <- if(is.null(file)) 'json' else 'multipart'
  }
  response <- do.call(if(method=='POST') httr::POST else httr::GET,args)
  .gen_provider_check(response,expected=if(method=='POST') c(200L,201L,202L) else 200L,stage=if(method=='POST') 'submit' else 'poll')
  .gen_provider_body(response)
}
.gen_video_probe <- function(path, kind, timeout=30, formats="mp4", local_output=FALSE) {
  info <- file.info(path)
  limit <- if(kind=='image') 10*1024^2 else if(kind=='audio') 100*1024^2 else if(local_output) Inf else 512*1024^2
  if (!.gen_scalar(path) || nrow(info)!=1L || is.na(info$size) || info$isdir || info$size<=0 || info$size>limit) stop('Invalid or oversized media file.')
  probe <- .gen_video_process("ffprobe", c("-v","error","-show_streams","-show_format","-of","json",normalizePath(path)), timeout)
  data <- jsonlite::fromJSON(probe$stdout,simplifyVector=FALSE)
  streams <- Filter(function(x) identical(x$codec_type,if(kind=='audio') 'audio' else 'video'),data$streams)
  if(!length(streams)) stop('Media stream is missing.')
  duration <- suppressWarnings(as.numeric(data$format$duration))
  if(kind!='image' && (length(duration)!=1L || !is.finite(duration) || duration<=0)) stop('Invalid media duration.')
  if(kind=='image') mime <- .gen_image_inspect(.gen_image_read_file(path),timeout)$metadata$mime else if(kind=='audio') {
    fmt <- .gen_audio_magic_format(path)
    if(is.null(fmt)) stop('Unsupported audio format.')
    mime <- .gen_audio_format_content_type(fmt)
  } else {
    container <- data$format$format_name %||% ''
    tokens <- unique(c(formats, if ('mkv' %in% formats) 'matroska', if ('webm' %in% formats) 'matroska'))
    ok <- any(vapply(tokens, function(tok) grepl(tok, container, fixed=TRUE), logical(1)))
    if (!ok) stop(if (identical(formats, 'mp4')) 'Use an MP4 video.' else 'Unsupported video container.')
    ext <- tolower(tools::file_ext(path))
    mime <- switch(ext, mp4='video/mp4', mov='video/quicktime', mkv='video/x-matroska', webm='video/webm',
      if (grepl('webm', container, fixed=TRUE)) 'video/webm' else if (grepl('matroska', container, fixed=TRUE)) 'video/x-matroska' else 'video/mp4')
  }
  result <- list(duration_seconds=if(length(duration)) duration else NULL,width=streams[[1]]$width,height=streams[[1]]$height,mime=mime,container=data$format$format_name,bytes=unname(info$size),has_audio=any(vapply(data$streams,function(s) identical(s$codec_type,'audio'),logical(1))))
  if (kind=="audio") {
    result$channels <- streams[[1]]$channels
    result$sample_rate <- as.numeric(streams[[1]]$sample_rate)
  }
  result
}
.gen_video_upload <- function(path, meta, service, timeout, request=.gen_video_http) {
  if(service=='replicate') {
    uploaded <- request(service,'POST','https://api.replicate.com/v1/files',timeout=timeout,file=path,mime=meta$mime)
    url <- uploaded$urls$get
    if(!.gen_scalar(url) || !startsWith(url,'https://api.replicate.com/v1/files/')) stop('Invalid upload receipt.')
    return(url)
  }
  paste0('data:',meta$mime,';base64,',openssl::base64_encode(readBin(path,'raw',n=meta$bytes)))
}

#' Generate video from text and optional media
#' @param prompt Movement description, or a genflow_agent.
#' @param image Optional local scene or first-frame image, as supported by the model.
#' @param source_video Optional local MP4 for an editing route.
#' @param reference_clip Optional visual reference clip for video generation.
#' @param reference_sound Optional audio reference. vgenv accepts one to three MP3/WAV files.
#' @param audio Local speech audio, including custom TTS output.
#' @param service Use `local-native` for Wan, FastWan, HunyuanVideo or MiniMax H3 with stable-diffusion.cpp
#'   and Vulkan. Other services are fal, replicate, gemini, openrouter, qwencloud, vgenv and modal.
#' @param model Qualified endpoint returned by the video contract.
#' @param add Additional textual instructions.
#' @param directory Output directory.
#' @param label Output filename label.
#' @param timeout_api Total time budget in seconds.
#' @param poll_interval Poll interval in seconds.
#' @param persist Save the output in the requested directory.
#' @param last_image Optional final frame for pi-H3 1.5 FL2VA or vgenv. Can be supplied without an initial image.
#' @param add_img Optional character vector/list of additional visual reference images (characters, scenery, style).
#' @param duration_seconds Optional output duration in seconds when supported by the model.
#' @param aspect_ratio Optional output aspect ratio (e.g. `"16:9"`, `"9:16"`) when supported by the model.
#' @param resolution Optional output resolution tier (e.g., `"720p"`, `"4k"`).
#'   Models advertising an exact size or a width/height grid also accept
#'   `"WIDTHxHEIGHT"` without `aspect_ratio`. See [gen_block_configuration()].
#' @param steps Local sampling steps. Wan and MiniMax H3 default to 20 and HunyuanVideo to 50.
#'   FastWan requires 3 and Pika H3 Flex requires 6. HyperFlow H3 Flash accepts 3 (experimental), 4, 6 (default) or 8.
#' @param seed Local seed (default 42) or vgenv seed (random when omitted).
#' @param prompt_optimization vgenv prompt mode, "enhance" (default) or "raw".
#' @param audio_mode vgenv audio, "full" (default), "mute" or "guide_only".
#' @param preserve_source_audio Use the original reference clip soundtrack on vgenv.
#' @param negative_prompt Optional description of artifacts to avoid with Wan Q8_0 only.
#' @param ... Named agent overrides.
#' @details Local generation is synchronous. MiniMax H3 requests 4 to 15 seconds,
#'   Pika and HyperFlow 5 to 15 (default 5). Both pi-H3 1.5 variants use
#'   2 (default) or 4 steps, 480p (default) or 768p and 2 to 15 seconds (default 5).
#'   Other local models accept 2 to 5 (default 2).
#'   Wan and FastWan accept an optional first frame at 360p (default) or 480p.
#'   HunyuanVideo I2V requires an image and uses 480p. H3 Ref2VA uses one scene
#'   and up to eight extra images as ordered references. All three Ref2VA profiles
#'   default to 768p (1344 x 768 at 16:9). Pika also offers 480p (832 x 480
#'   at 16:9). H3 preserves the native pixel dimensions. Ref2VA and both
#'   pi-H3 variants retain generated sound as AAC. The MP4 includes
#'   the first frame plus 16 frames per second for FastWan or 24 for the other
#'   models. Native render dimensions align to 32 pixels. Set `GENFLOW_SDCPP_BIN` and
#'   `GENFLOW_SDCPP_MODELS_DIR` for custom installations.
#'   With vgenv set VGENV_API_KEY and a model such as "base/swift". Defaults
#'   are 5 seconds, 768p and 16:9. Submission quotes the requested combination
#'   before creating a paid job. See [gen_video_estimate()] and [gen_video_quote()].
#' @return A common Genflow result. Remote jobs include a video_receipt for recovery.
#' @export
gen_video <- function(prompt, ...) { if(missing(prompt)) return(gen_video.default(...)); UseMethod('gen_video') }
#' @rdname gen_video
#' @export
gen_video.default <- function(prompt,image=NULL,audio=NULL,service='fal',model=NULL,add=NULL,directory=NULL,label=NULL,timeout_api=1800,poll_interval=3,persist=TRUE,source_video=NULL,reference_clip=NULL,reference_sound=NULL,add_img=NULL,duration_seconds=NULL,aspect_ratio=NULL,resolution=NULL,steps=NULL,seed=NULL,negative_prompt=NULL,last_image=NULL,
                              prompt_optimization=NULL,audio_mode=NULL,preserve_source_audio=NULL,...) {
  withCallingHandlers({
    checked <- .gen_internal_validate('gen_video',version=1L)
    started <- Sys.time(); receipt <- NULL; completed <- FALSE
    result <- tryCatch(if (service == "local-native") {
      .gen_native_video_generate(checked$args)
    } else {
      receipt <- gen_video_submit(prompt,image,audio,service,model,add,timeout=min(120,timeout_api),source_video=source_video,reference_clip=reference_clip,reference_sound=reference_sound,add_img=add_img,duration_seconds=duration_seconds,aspect_ratio=aspect_ratio,resolution=resolution,
        last_image=last_image,seed=seed,prompt_optimization=prompt_optimization,audio_mode=audio_mode,preserve_source_audio=preserve_source_audio)
      repeat {
        left <- timeout_api-as.numeric(difftime(Sys.time(),started,units='secs'))
        if(left<=0) stop('Video deadline reached; resume using the retained receipt.')
        polled <- gen_video_poll(receipt,timeout=min(60,left)); receipt <- polled$receipt
        if(polled$state=='failed') .gen_stop('provider_task_failed',stage='poll',outcome='failed')
        if(polled$state=='ready') { completed <- TRUE; break }
        Sys.sleep(min(poll_interval,left))
      }
      gen_video_collect(receipt,directory,label,persist,timeout=max(1,timeout_api-as.numeric(difftime(Sys.time(),started,units='secs'))),audio=audio)
    },error=function(e) .genflow_complete_result(list(status_api='ERROR',status_msg=conditionMessage(e),response_value=NULL,service=service,model=model,video_receipt=receipt),inference_status=if(completed) 'SUCCESS' else 'ERROR',error=.genflow_provider_failure(e)$error))
    result$duration <- as.numeric(difftime(Sys.time(),started,units='secs')); result
  },error=.gen_boundary_error)
}
#' @rdname gen_video
#' @export
gen_video.genflow_agent <- function(prompt,...) {
  a <- .genflow_normalize_agent_fields(prompt); a$prompt <- a[["prompt"]] %||% a$context %||% a$instructions
  do.call(gen_video.default,.genflow_prepare_agent_args(a,list(...),formals(gen_video.default),required='prompt'),quote=TRUE)
}

#' Submit one remote video task
#' @inheritParams gen_video
#' @param service A remote video provider. For local-native, call `gen_video()` directly.
#' @param timeout Submission time budget in seconds.
#' @param idempotency_key Optional unique key for one vgenv submission. A random
#'   key is generated by default. Only the identical serialized request may
#'   be retried under this key. Use the receipt to poll or collect an accepted job.
#' @return A portable receipt without credentials or input media.
#' @export
gen_video_submit <- function(prompt,image=NULL,audio=NULL,service='fal',model=NULL,add=NULL,timeout=120,source_video=NULL,reference_clip=NULL,reference_sound=NULL,add_img=NULL,duration_seconds=NULL,aspect_ratio=NULL,resolution=NULL,
                             last_image=NULL,seed=NULL,prompt_optimization=NULL,audio_mode=NULL,preserve_source_audio=NULL,idempotency_key=NULL) {
  .gen_video_submit(prompt,image,audio,service,model,add,timeout,source_video=source_video,reference_clip=reference_clip,reference_sound=reference_sound,add_img=add_img,duration_seconds=duration_seconds,aspect_ratio=aspect_ratio,resolution=resolution,
    last_image=last_image,seed=seed,prompt_optimization=prompt_optimization,audio_mode=audio_mode,preserve_source_audio=preserve_source_audio,idempotency_key=idempotency_key)
}
.gen_video_submit <- function(prompt,image,audio,service,model,add=NULL,timeout=120,request=.gen_video_http,source_video=NULL,reference_clip=NULL,reference_sound=NULL,add_img=NULL,duration_seconds=NULL,aspect_ratio=NULL,resolution=NULL,
                              last_image=NULL,seed=NULL,prompt_optimization=NULL,audio_mode=NULL,preserve_source_audio=NULL,idempotency_key=NULL) {
  add_img_paths <- if (is.null(add_img)) NULL else as.character(unlist(add_img,use.names=FALSE))
  if (length(add_img_paths) == 0L) add_img_paths <- NULL
  add_img_arg <- if (is.null(add_img_paths)) NULL else if (length(add_img_paths) == 1L) add_img_paths[[1L]] else as.list(add_img_paths)
  checked <- gen_validate_call('gen_video',list(prompt=prompt,image=image,add_img=add_img_arg,audio=audio,source_video=source_video,reference_clip=reference_clip,reference_sound=reference_sound,duration_seconds=duration_seconds,aspect_ratio=aspect_ratio,resolution=resolution,service=service,model=model,add=add,
    last_image=last_image,seed=seed,prompt_optimization=prompt_optimization,audio_mode=audio_mode,preserve_source_audio=preserve_source_audio),1L)
  if(!checked$valid) .gen_validation_stop(checked$errors,'gen_video')
  service <- checked$args$service; model <- checked$args$model
  if (service == "local-native") .gen_stop("video_native_sync", stage="preflight", outcome="not_started")
  if (service == "vgenv") return(.vgenv_submit(checked$args, timeout, idempotency_key))
  if (!is.null(idempotency_key)) .gen_stop("invalid_combination",stage="preflight",outcome="not_started")
  .gen_sound_tools(); budget <- .gen_image_budget(timeout)
  prompt <- .genflow_prepare_prompt(prompt,add)
  if(service == "modal") return(.gen_modal_video_submit(model,prompt,image,budget))
  if(service == "qwencloud")
    return(.qwencloud_video_submit(model,prompt,image,source_video,budget,reference_clip,reference_sound,
      add_img=add_img_paths,duration_seconds=duration_seconds,aspect_ratio=aspect_ratio,resolution=resolution))
  if(service %in% c("openrouter","gemini"))
    return(.gen_remote_video_submit(service,model,prompt,image,source_video,budget,reference_clip,reference_sound,
      add_img=add_img_paths,duration_seconds=duration_seconds,aspect_ratio=aspect_ratio,resolution=resolution))
  files <- Filter(Negate(is.null),list(image=image,add_img=add_img_paths,audio=audio,source_video=source_video,reference_clip=reference_clip,reference_sound=reference_sound))
  routes <- gen_model_routes(service,model)
  eligible <- Filter(function(r) .gen_match_routes(list(r),"video.generate",rep(names(files),lengths(files)),TRUE)$compatible,routes)
  if(!length(eligible)) stop("Unsupported video inputs.")
  route <- eligible[[1L]]; profile <- .gen_video_profile(service,model)
  limits <- route$limits %||% list()
  wire <- limits$wire %||% profile %||% list()
  array_fields <- unlist(limits$array_fields,use.names=FALSE)
  n_images <- length(unlist(files$image)) + length(unlist(files$add_img))
  if (!is.null(limits$max_images) && n_images > limits$max_images)
    stop(sprintf("This model accepts at most %d reference images.", limits$max_images))
  n_videos <- length(unlist(files$source_video)) + length(unlist(files$reference_clip))
  if (!is.null(limits$max_videos) && n_videos > limits$max_videos)
    stop(sprintf("This model accepts at most %d reference videos.", limits$max_videos))
  probe_kind <- function(role) if(role %in% c("source_video","reference_clip")) "video" else if(role %in% c("audio","reference_sound")) "audio" else "image"
  input <- c(list(prompt=prompt), limits$defaults %||% list())
  au <- NULL
  for(role in names(files)) {
    field <- wire[[role]]
    if(is.null(field)) stop("No wire mapping for the supplied media.")
    paths <- as.character(unlist(files[[role]],use.names=FALSE))
    kind <- probe_kind(role)
    metas <- lapply(paths,.gen_video_probe,kind=kind,timeout=budget())
    if (role == "audio") {
      au <- metas[[1L]]
      if (au$duration_seconds > (limits$max_seconds %||% Inf)) stop("Speech input exceeds the model limit.")
    }
    if (kind == "video") {
      for (m in metas) {
        if (!is.null(limits$min_video_seconds) && m$duration_seconds < limits$min_video_seconds - 0.05)
          stop(sprintf("Video input (%.1fs) is shorter than the minimum required by this model (%ss).", m$duration_seconds, limits$min_video_seconds))
        if (!is.null(limits$max_video_seconds) && m$duration_seconds > limits$max_video_seconds + 0.05)
          stop(sprintf("Video input (%.1fs) exceeds the maximum allowed by this model (%ss).", m$duration_seconds, limits$max_video_seconds))
        if ((!is.null(limits$min_width) && m$width < limits$min_width) || (!is.null(limits$min_height) && m$height < limits$min_height))
          stop(sprintf("Video input (%dx%d) is smaller than the minimum resolution required by this model (%dx%d).", m$width, m$height, limits$min_width %||% 0L, limits$min_height %||% 0L))
      }
    }
    uris <- lapply(seq_along(paths),function(i) .gen_video_upload(paths[[i]],metas[[i]],service,budget(),request))
    if (field %in% array_fields) input[[field]] <- c(input[[field]] %||% list(), uris)
    else input[[field]] <- uris[[1L]]
  }
  if (!is.null(duration_seconds))
    input[[if (identical(limits$duration_field,"duration_seconds")) "duration_seconds" else "duration"]] <- if (identical(limits$duration_type,"string")) as.character(as.integer(duration_seconds)) else as.integer(duration_seconds)
  if (!is.null(aspect_ratio)) input$aspect_ratio <- aspect_ratio
  if (!is.null(resolution)) {
    layout <- .gen_video_wire_size(limits,resolution)
    input[names(layout)] <- layout
  }
  body <- if(service=='fal') input else list(input=input)
  url <- if(service=='fal') paste0('https://queue.fal.run/',model) else paste0('https://api.replicate.com/v1/models/',model,'/predictions')
  if(service=="replicate" && !is.null(route$revision)) {
    body$version <- route$revision
    url <- "https://api.replicate.com/v1/predictions"
  }
  reply <- request(service,'POST',url,body=body,timeout=budget())
  id <- if(service=='fal') reply$request_id else reply$id
  .gen_video_check_receipt(list(schema_version=1L,service=service,model=model,id=id,queue_url=if(service=="fal") reply$response_url,audio_seconds=au$duration_seconds,audio_sha256=if(!is.null(audio)) .genflow_persistence(audio,FALSE)$sha256))
}

#' Poll an existing video task without submitting another
#' @param receipt Receipt from gen_video_submit or gen_video_poll.
#' @param timeout HTTP time budget in seconds.
#' @return state (pending, ready, failed) and updated receipt.
#' @export
gen_video_poll <- function(receipt,timeout=60) .gen_video_poll(receipt,timeout)
.gen_video_poll <- function(receipt,timeout=60,request=.gen_video_http) {
  r <- .gen_video_check_receipt(receipt)
  if(r$service == "vgenv") return(.vgenv_poll(r,timeout))
  if(r$service == "modal") return(.gen_modal_video_poll(r,timeout))
  if(r$service == "qwencloud") return(.qwencloud_video_poll(r,timeout))
  if(r$service %in% c("gemini","openrouter")) return(.gen_remote_video_poll(r,timeout))
  body <- request(r$service,'GET',.gen_video_url(r,TRUE),timeout=timeout)
  status <- body$status
  pending <- if(r$service=='fal') c('IN_QUEUE','IN_PROGRESS') else c('starting','processing')
  ready <- if(r$service=='fal') 'COMPLETED' else 'succeeded'
  failed <- if(r$service=='fal') c('FAILED','CANCELLED','CANCELED') else c('failed','canceled')
  if(!.gen_scalar(status) || !status %in% c(pending,ready,failed)) stop('Invalid provider task status.')
  list(state=if(status %in% failed || !is.null(body$error)) 'failed' else if(status==ready) 'ready' else 'pending',receipt=r)
}

#' Download and validate an existing video; never submit generation
#' @inheritParams gen_video
#' @param receipt Receipt for the completed video task.
#' @param timeout Download and validation time budget.
#' @param audio Optional original audio path. When supplied, its hash must match
#'   the submission receipt; the final MP4 uses this audio instead of the provider track.
#'   vgenv always retains its own output track, including guide and mute settings.
#' @return Common Genflow result with measured video metadata.
#' @export
gen_video_collect <- function(receipt,directory=NULL,label=NULL,persist=TRUE,timeout=300,audio=NULL) .gen_video_collect(receipt,directory,label,persist,timeout,audio=audio)
.gen_video_collect <- function(receipt,directory=NULL,label=NULL,persist=TRUE,timeout=300,request=.gen_video_http,download=.gen_video_download,audio=NULL) {
  r <- .gen_video_check_receipt(receipt); budget <- .gen_image_budget(timeout); retained <- NULL
  if (r$service == "vgenv") {
    item <- .vgenv_file(r, budget)
    path <- item$path
    r <- item$receipt
    audio <- NULL
  } else if (r$service == "modal") {
    item <- .gen_modal_video_file(r, budget)
    path <- item$path
    r$stats <- item$stats
  } else if(r$service == "qwencloud") path <- .qwencloud_video_file(r,budget) else if(r$service %in% c("openrouter","gemini")) path <- .gen_remote_video_file(r,budget) else {
    body <- request(r$service,'GET',.gen_video_url(r),timeout=budget())
    if(r$service=='replicate' && !identical(body$status,'succeeded')) stop('Video is not ready.')
    url <- if(r$service=='fal') body$video$url else body$output
    if(is.list(url) && length(url)==1L) url <- url[[1L]]
    path <- download(url,r$service,budget())
  }
  downloaded <- path; on.exit(if(!identical(retained,downloaded)) unlink(downloaded),add=TRUE)
  meta <- .gen_video_probe(path,'video',budget())
  if (r$service == "modal") {
    if (meta$width != 1280 || meta$height != 720 || abs(meta$duration_seconds - 81/16) > 0.01 || meta$has_audio)
      stop("Unexpected Wan output format.")
    meta$stats <- r$stats
  }
  if(!is.null(r$audio_seconds) && !meta$has_audio && is.null(audio)) stop('The returned video has no custom audio stream.')
  if(!is.null(r$audio_seconds) && abs(meta$duration_seconds-r$audio_seconds)>max(1,r$audio_seconds*.1)) stop('Returned video duration does not match the supplied speech; output was not accepted.')
  decoded <- processx::run('ffmpeg',c('-v','error','-xerror','-threads','1','-i',path,'-map','0:v:0','-map','0:a:0?','-f','null','-'),timeout=budget(),error_on_status=FALSE)
  if(decoded$status!=0L || nzchar(decoded$stderr)) stop('Generated video could not be fully decoded.')
  if(!is.null(audio)) {
    .gen_video_probe(audio,'audio',budget())
    if(is.null(r$audio_sha256) || !identical(.genflow_persistence(audio,FALSE)$sha256,r$audio_sha256)) stop('Original audio does not match the submitted audio.')
    remux<-tempfile(fileext='.mp4');on.exit(if(!identical(retained,remux)) unlink(remux),add=TRUE)
    .gen_video_ffmpeg(c('-i',path,'-i',normalizePath(audio),'-map','0:v:0','-map','1:a:0','-c:v','copy','-c:a','aac','-b:a','192k','-shortest','-movflags','+faststart',remux),budget)
    path<-remux;meta<-.gen_video_probe(path,'video',budget());meta$original_audio_preserved<-TRUE
  }
  result <- .gen_video_publish(path, meta, directory, label, persist, r$service, r$model, r)
  if (r$service == "vgenv" && !is.null(r$price)) {
    result$usage$source <- "provider"
    result$usage$price <- r$price
  }
  if (r$service == "modal") {
    result$usage$source <- "provider"
    result$usage$compute <- r$stats
  }
  retained <- result$response_value
  result
}

.gen_video_publish <- function(path, meta, directory, label, persist, service, model, receipt = NULL) {
  target <- tryCatch({
    dir <- .genflow_media_directory(directory, "videos", persist)
    .genflow_copy_artifact(path, dir, label, service, model, "mp4")
  }, error = identity)
  failed <- inherits(target, "error")
  .genflow_complete_result(list(status_api = "SUCCESS", status_msg = "OK",
    response_value = if (failed) path else target, service = service, model = model,
    video = meta, video_receipt = receipt), inference_status = "SUCCESS",
    persistence = if (failed) .genflow_persistence(error = target) else .genflow_persistence(target, requested = persist))
}
.gen_video_download <- function(url,service,timeout,extension="mp4") {
  u <- if(.gen_scalar(url)) httr::parse_url(url) else NULL
  hosts <- if(service=='fal') c('fal.media') else c('replicate.delivery')
  valid <- !is.null(u) && identical(u$scheme,'https') && !length(u$username) && !length(u$password) && !length(u$port) &&
    any(vapply(hosts,function(h) identical(u$hostname,h) || endsWith(u$hostname,paste0('.',h)),logical(1)))
  if(!valid) stop('Video URL is outside the provider delivery hosts.')
  path <- tempfile('genflow-media-',fileext=paste0('.',extension)); success <- FALSE
  on.exit(if(!success) unlink(path),add=TRUE)
  response <- httr::GET(url,httr::write_disk(path),httr::timeout(timeout),httr::config(followlocation=0,maxfilesize=512*1024^2))
  .gen_provider_check(response,expected=200L,stage='download'); success <- TRUE; path
}
