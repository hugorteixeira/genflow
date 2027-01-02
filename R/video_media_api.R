# OpenRouter queues a video job. Gemini URI delivery returns a file resource
# which can be polled and downloaded independently after generation.
.gen_remote_video_submit <- function(service,model,prompt,image,source_video,budget,reference_clip=NULL,reference_sound=NULL,add_img=NULL,duration_seconds=NULL,aspect_ratio=NULL,resolution=NULL) {
  routes <- Filter(function(r) identical(r$operation,"video.generate") && !is.null(r$transport), gen_model_routes(service,model))
  limits <- if (length(routes)) routes[[1L]]$limits %||% list() else list()
  encode <- function(path,kind) {
    info <- .gen_video_probe(path,kind,budget())
    if (kind=="video" && info$bytes > 50*1024^2) stop("Source video exceeds 50 MiB.")
    max_s <- limits$max_video_seconds %||% if(model=="black-forest-labs/flux-video-edit") 15 else NULL
    if(kind=="video" && !is.null(max_s) && info$duration_seconds > max_s + 0.05) stop(sprintf("Source video exceeds %s seconds.", max_s))
    if(kind=="video" && !grepl("mp4",info$container,fixed=TRUE)) stop("Use an MP4 source video.")
    .gen_video_upload(path,info,service,budget())
  }
  extra_imgs <- if (is.null(add_img)) character() else as.character(unlist(add_img,use.names=FALSE))
  if(service=="openrouter") {
    body <- list(prompt=prompt,model=model)
    if(!is.null(image)) body$frame_images <- list(list(type="image_url",frame_type="first_frame",image_url=list(url=encode(image,"image"))))
    refs <- list()
    if(!is.null(source_video)) refs <- c(refs,list(list(type="video_url",video_url=list(url=encode(source_video,"video")))))
    if(!is.null(reference_clip)) refs <- c(refs,list(list(type="video_url",video_url=list(url=encode(reference_clip,"video")))))
    for(img in extra_imgs) refs <- c(refs,list(list(type="image_url",image_url=list(url=encode(img,"image")))))
    if(!is.null(reference_sound)) refs <- c(refs,list(list(type="audio_url",audio_url=list(url=encode(reference_sound,"audio")))))
    if(length(refs)) body$input_references <- refs
    if(!is.null(duration_seconds)) body$duration <- as.integer(duration_seconds)
    if(!is.null(aspect_ratio)) body$aspect_ratio <- aspect_ratio
    if(!is.null(resolution)) {
      layout <- .gen_video_wire_size(limits,resolution)
      body[names(layout)] <- layout
    }
    x <- .gen_media_request(service,"POST","/api/v1/videos",body,budget())
    id <- x$id
  } else {
    videos <- c(if(!is.null(source_video)) source_video, if(!is.null(reference_clip)) reference_clip)
    images <- c(if(!is.null(image)) image, extra_imgs)
    if(!is.null(limits$max_videos) && length(videos) > limits$max_videos)
      stop(sprintf("This model accepts at most %d reference videos.", limits$max_videos))
    if(!is.null(limits$max_images) && length(images) > limits$max_images)
      stop(sprintf("This model accepts at most %d reference images.", limits$max_images))
    parts <- list(list(type="text",text=prompt))
    for(v in videos) parts <- c(parts,list(.gen_inline_part(encode(v,"video"),"video")))
    for(img in images) parts <- c(parts,list(.gen_inline_part(encode(img,"image"),"image")))
    rf <- list(type="video",delivery="uri")
    if(!is.null(aspect_ratio)) rf$aspect_ratio <- aspect_ratio
    if(!is.null(duration_seconds)) rf$duration <- paste0(as.integer(duration_seconds),"s")
    if(!is.null(resolution)) rf$resolution <- resolution
    x <- .gen_media_request(service,"POST","/v1beta/interactions",list(model=model,input=parts,response_format=rf),budget())
    part <- .gen_interaction_output(x,"video")
    uri <- part$uri %||% part$file_uri %||% part$download_uri %||% part$name
    prefix <- "^(https://generativelanguage[.]googleapis[.]com(/download)?/v1beta/)?files/"
    if(!.gen_scalar(uri) || !grepl(paste0(prefix,"[a-zA-Z0-9_-]+(:download([?][^[:space:]]*)?)?$"),uri))
      stop(sprintf("Invalid Gemini file receipt (%s).", if(.gen_scalar(uri)) substr(uri,1L,160L) else paste(names(part),collapse=",")))
    id <- sub(":download.*$","",sub(prefix,"",uri))
  }
  .gen_video_check_receipt(list(schema_version=1L,service=service,model=model,id=id))
}

.gen_remote_video_poll <- function(r,timeout) {
  if(r$service=="openrouter") {
    x <- .gen_media_request("openrouter","GET",paste0("/api/v1/videos/",r$id),timeout=timeout)
    states <- c(pending="pending",processing="pending",in_progress="pending",completed="ready",failed="failed",expired="failed",cancelled="failed")
    state <- states[x$status]
  } else {
    x <- .gen_media_request("gemini","GET",paste0("/v1beta/files/",r$id),timeout=timeout)
    state <- c(PROCESSING="pending",ACTIVE="ready",FAILED="failed")[x$state]
  }
  if(length(state)!=1L || is.na(state)) stop("Unexpected video job status.")
  list(state=unname(state),receipt=r)
}
.gen_remote_video_file <- function(r,budget) {
  route <- if(r$service=="gemini") paste0("/v1beta/files/",r$id,":download?alt=media") else paste0("/api/v1/videos/",r$id,"/content?index=0")
  url <- paste0(.gen_media_origin(r$service),route)
  path <- tempfile(fileext=".mp4"); success <- FALSE
  on.exit(if(!success) unlink(path),add=TRUE)
  response <- httr::GET(url,.gen_media_headers(r$service),httr::timeout(budget()),httr::write_disk(path),
    httr::config(followlocation=FALSE,maxfilesize=512*1024^2))
  if(httr::status_code(response) %in% c(301L,302L,303L,307L,308L)) {
    location <- httr::headers(response)$location
    if(!.gen_scalar(location) || !startsWith(location,"https://")) stop("Invalid provider download redirect.")
    response <- httr::GET(location,httr::timeout(budget()),httr::write_disk(path,overwrite=TRUE),
      httr::config(followlocation=FALSE,maxfilesize=512*1024^2))
  }
  .gen_provider_check(response,expected=200L,stage="download")
  success <- TRUE; path
}
