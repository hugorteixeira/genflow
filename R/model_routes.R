# A route describes one operation. Input names are Genflow arguments; wire
# field names stay inside the corresponding adapter.
.gen_route <- function(operation, inputs, output, required=character(), transport=NULL,
                       source=NULL, revision=NULL, limits=list()) {
  list(operation=operation, inputs=as.list(inputs), required=as.list(required),
       output=output, transport=transport, source=source, revision=revision, limits=limits)
}

.gen_video_routes <- function(service, model) {
  if (service == "vgenv") return(.vgenv_routes(model))
  make <- function(inputs=character(), required=character(), limits=list())
    .gen_route("video.generate", inputs, "video", required, service, model, limits=limits)
  if (service == "modal" && identical(model, .gen_modal_model))
    return(list(make("image", "image", limits = list(max_images = 1L, durations = list(5L),
      resolutions = list("720p"), aspect_ratios = list("16:9")))))
  if (service == "local-native" && model %in% names(.gen_native_video_profiles)) {
    profile <- .gen_native_video_profiles[[model]]
    refs <- !is.null(profile$references)
    required <- if (isTRUE(profile$first_frame) || refs) "image" else character()
    limits <- list(max_images = profile$references %||% 1L, durations = as.list(profile$durations),
      resolutions = as.list(profile$resolutions),
      aspect_ratios = as.list(profile$aspect_ratios %||% c("16:9", "9:16", "1:1", "4:3", "3:4")))
    if (!is.null(profile$canvases)) {
      limits$canvases <- lapply(profile$canvases, function(sizes)
        lapply(sizes, function(x) list(width = x[1L], height = x[2L])))
      limits$defaults <- list(resolution = profile$resolutions[[1L]], aspect_ratio = "16:9",
                              duration_seconds = profile$default_duration, fps = profile$fps)
    }
    if (!is.null(profile$dwd)) {
      limits$max_images <- 2L
      limits$steps <- as.list(profile$step_choices)
      limits$defaults$steps <- profile$steps
      return(list(make(c("image", "last_image"), required, limits)))
    }
    return(list(make(c("image", if (refs) "add_img"), required, limits)))
  }
  if (service=="fal" && model %in% c("fal-ai/kling-video/ai-avatar/v2/standard","fal-ai/kling-video/ai-avatar/v2/pro"))
    return(list(make(c("image","audio"),c("image","audio"),list(max_seconds=300))))
  if (service=="replicate" && model=="wan-video/wan-2.2-s2v")
    return(list(make(c("image","audio"),c("image","audio"),list(max_seconds=60))))
  if (service=="replicate" && model %in% c("google/veo-3.1","google/veo-3.1-fast"))
    return(list(make("image",limits=list(wire=list(image="image")))))
  if (service=="openrouter") {
    if (model %in% c("bytedance/seedance-2.0","bytedance/seedance-2.5-flash"))
      return(list(make("image"),make(c("reference_clip","reference_sound"),"reference_clip")))
    if (model %in% c("google/veo-3.1","google/veo-3.1-fast"))
      return(list(make("image")))
    if (model=="black-forest-labs/flux-video-edit") return(list(make("source_video","source_video",list(max_seconds=15,max_bytes=50*1024^2))))
  }
  if (service=="fal" && model %in% c("google/gemini-omni-flash/v1.2/reference-to-video","google/gemini-omni-flash/v1.1/reference-to-video"))
    return(list(make(c("image","add_img","reference_clip","source_video"),character(),list(
      wire=list(image="image_urls",add_img="image_urls",reference_clip="reference_video_urls",source_video="reference_video_urls"),
      array_fields=list("image_urls","reference_video_urls"),
      max_images=10L,max_videos=3L,max_video_seconds=15,
      durations=as.list(if (grepl("v1.2",model,fixed=TRUE)) 3:15 else 3:10),duration_type="integer",
      aspect_ratios=list("16:9","9:16"),resolutions=list("360p","720p","1080p","4k"),
      prompt_syntax="positional"))))
  if (service=="fal" && model %in% c(
    "fal-ai/kling-video/o3/pro/video-to-video/edit","fal-ai/kling-video/o3/standard/video-to-video/edit",
    "fal-ai/kling-video/o3/pro/video-to-video/reference","fal-ai/kling-video/o3/standard/video-to-video/reference"
  )) {
    lim <- list(
      wire=list(source_video="video_url",reference_clip="video_url",add_img="image_urls"),
      array_fields=list("image_urls"),
      max_images=4L,min_video_seconds=3,max_video_seconds=15,min_width=720L,min_height=720L,
      durations=as.list(3:15),duration_type="string",aspect_ratios=list("16:9","9:16","1:1"),
      defaults=list(keep_audio=FALSE),prompt_syntax="at_tags")
    return(list(make(c("source_video","add_img"),"source_video",lim),
                make(c("reference_clip","add_img"),"reference_clip",lim)))
  }
  if (service=="fal" && model=="kling/v4/video-to-video/edit") {
    lim <- list(
      wire=list(source_video="video_url",reference_clip="video_url",image="start_image_url",add_img="image_urls"),
      array_fields=list("image_urls"),
      max_images=10L,min_video_seconds=3,max_video_seconds=30,min_width=700L,min_height=700L,
      durations=as.list(3:30),duration_type="integer",
      aspect_ratios=list("16:9","9:16","1:1","4:3","3:4","21:9"),resolutions=list("720p","1080p","4k"),
      defaults=list(keep_audio=FALSE),prompt_syntax="at_tags")
    return(list(make(c("source_video","image","add_img"),"source_video",lim),
                make(c("reference_clip","image","add_img"),"reference_clip",lim)))
  }
  if (service=="fal" && model=="kling/v4/reference-to-video")
    return(list(make(c("reference_clip","source_video","image","add_img"),character(),list(
      wire=list(reference_clip="video_urls",source_video="video_urls",image="start_image_url",add_img="image_urls"),
      array_fields=list("video_urls","image_urls"),
      max_images=10L,max_videos=5L,min_video_seconds=3,max_video_seconds=30,
      durations=as.list(3:30),duration_type="integer",
      aspect_ratios=list("16:9","9:16","1:1","4:3","3:4","21:9"),resolutions=list("720p","1080p","4k"),
      defaults=list(keep_audio=FALSE),prompt_syntax="at_tags"))))
  if (service=="fal" && model %in% c("bytedance/seedance-2.5/us/reference-to-video","bytedance/seedance-2.5/flash/reference-to-video")) {
    flash <- grepl("/flash/",model,fixed=TRUE)
    return(list(make(c("reference_clip","source_video","image","add_img","reference_sound"),character(),list(
      wire=list(reference_clip="video_urls",source_video="video_urls",image="image_urls",add_img="image_urls",reference_sound="audio_urls"),
      array_fields=list("video_urls","image_urls","audio_urls"),
      max_images=10L,max_videos=if(flash) 5L else 10L,
      durations=as.list(4:30),duration_type="string",
      aspect_ratios=list("16:9","9:16","1:1","4:3","3:4","21:9"),
      resolutions=if(flash) list("480p","720p") else list("480p","720p","1080p","4k"),
      defaults=list(task="reference"),prompt_syntax="at_tags"))))
  }
  if (service=="gemini" && model=="gemini-omni-1.2-flash")
    return(list(make(c("image","add_img","source_video","reference_clip"),character(),list(
      max_images=6L,max_videos=3L,max_video_seconds=15,
      durations=as.list(3:15),aspect_ratios=list("16:9","9:16"),
      resolutions=list("360p","720p","1080p","4k"),prompt_syntax="positional"))))
  if (service=="qwencloud") {
    if (model %in% c("happywan","happywan-prime"))
      return(list(make(c("image","add_img","source_video","reference_clip","reference_sound"),character(),list(
        max_images=50L,max_videos=10L,max_audio=10L,
        durations=as.list(2:45),duration_type="integer",
        aspect_ratios=list("16:9","9:16","1:1","4:3","3:4","21:9"),
        resolutions=list("480p","720p","1080p"),prompt_syntax="qwen_tags"))))
    if (model %in% c("wan3.0-video","wan2.7-r2v","wan2.6-r2v"))
      return(list(make(c("image","add_img","source_video","reference_clip","reference_sound"),character(),list(
        max_images=10L,max_videos=3L,
        durations=as.list(2:15),duration_type="integer",
        aspect_ratios=list("16:9","9:16","1:1","4:3","3:4"),
        resolutions=list("480p","720p","1080p"),prompt_syntax="positional"))))
    if (model %in% c("wan2.7-i2v","wan2.6-i2v","wan2.6-i2v-flash"))
      return(list(make(c("image","reference_sound"),"image",list(
        max_images=1L,durations=as.list(2:15),duration_type="integer",
        resolutions=list("480p","720p","1080p")))))
    if (model %in% c("wan2.7-t2v","wan2.6-t2v"))
      return(list(make(character(),character(),list(
        durations=as.list(2:15),duration_type="integer",
        aspect_ratios=list("16:9","9:16","1:1","4:3","3:4"),
        resolutions=list("480p","720p","1080p")))))
  }
  list()
}

# Known file models are usable before the first catalog refresh. When a provider
# publishes its transcription catalog, only its advertised routes are listed.
.stt_file_models <- list(
  gemini = c("gemini-transcribe-1", "gemini-3.5-transcribe"),
  openrouter = c("openai/whisper-1", "google/gemini-3.5-transcribe")
)

.gen_stt_route <- function(service, source, revision=NULL, available=TRUE) {
  .gen_route("audio.transcribe","audio","text","audio",transport=if (available) service,
    source=source,revision=revision)
}

.gen_reviewed_routes <- function(service,model) {
  if (!.gen_scalar(model)) return(list())
  reconstruction <- .gen_3d_model_route(service,model)
  if (!is.null(reconstruction)) return(list(reconstruction))
  if (service == "openai") return(.openai_routes(.openai_record(model)))
  if (service == "local-native" && model == .gen_flux3_id)
    return(list(.gen_route("image.generate", "add_img", "image", transport = service, source = model,
      limits = list(min_images = 0L, max_images = .gen_flux3_max_refs, dimension_multiple = .gen_flux3_step))))
  if (service == "local-native") return(c(.gen_native_sound_routes(model), .gen_video_routes(service, model)))
  if (model %in% .stt_file_models[[service]]) {
    source <- if (service == "gemini") paste0("https://generativelanguage.googleapis.com/v1beta/models/",model) else
      .gen_openrouter_catalog_url("transcription")
    return(list(.gen_stt_route(service,source)))
  }
  if(service=="replicate" && model=="openai/whisper")
    return(list(.gen_route("audio.transcribe","audio","text","audio",service,"https://replicate.com/openai/whisper/api/schema")))
  if(service=="replicate" && model=="qwen/qwen3-tts")
    return(list(.gen_route("audio.speak",character(),"audio",transport=service,source="https://replicate.com/qwen/qwen3-tts/api/schema")))
  if((service=="replicate" && model=="black-forest-labs/flux-schnell") ||
     (service=="fal" && model %in% c("fal-ai/flux/schnell","fal-ai/flux-2/edit"))) {
    edit <- model=="fal-ai/flux-2/edit"
    return(list(.gen_route("image.generate",if(edit) "add_img","image",if(edit) "add_img",service,model,limits=list(max_images=if(edit) 4 else 0))))
  }
  video <- .gen_video_routes(service,model)
  if (length(video)) return(video)
  if (service=="gemini") {
    source <- paste0("https://aistudio.google.com/docs/models/", model)
    if (model %in% c("gemini-3.1-pro-preview","gemini-3-flash-preview","gemini-3.5-flash","gemini-3.8-flash","gemini-3.6-flash","gemini-2.5-pro","gemini-2.5-flash","gemini-2.5-flash-lite"))
      return(list(.gen_route("text.generate",c("add_img","context_video","context_audio","pdf"),"text",transport="gemini",source=source)))
    if (model %in% c("gemini-3.1-flash-image","gemini-nano-banana-2.1","gemini-2.5-flash-image"))
      return(list(.gen_route("image.generate","add_img","image",transport=service,source=source,limits=list(max_images=1L))))
    if (model %in% c("gemini-3.8-flash-tts","gemini-3.8-flash-lite-tts"))
      return(list(.gen_route("audio.speak","instructions","audio",transport=service,source=source,limits=list(voices=list("Kore","Puck","Aoede","Charon","Fenrir","Leda","Orus","Zephyr")))))
    if (model %in% c("lyria-3-pro-preview","lyria-3.5","lyria-3-clip-preview"))
      return(list(.gen_route("audio.music","lyrics","audio",transport=service,source=source)))
  }
  if (service=="openrouter" && model=="google/gemini-3.1-flash-image-preview")
    return(list(.gen_route("image.generate","add_img","image",transport=service,source="https://openrouter.ai/api/v1/images/models",limits=list(max_images=1L))))
  if (service=="openrouter" && model=="mistralai/voxtral-mini-tts-2603")
    return(list(.gen_route("audio.speak",character(),"audio",transport=service,source="https://openrouter.ai/docs/guides/overview/multimodal/tts",limits=list(voices=list("en_paul_neutral"),wire_format="mp3"))))
  if (service=="openrouter" && model %in% c("google/lyria-3-clip-preview","google/lyria-3-pro-preview"))
    return(list(.gen_route("audio.music","lyrics","audio",transport=service,source="https://openrouter.ai/collections/audio-models")))
  if (service=="qwencloud") {
    source <- "https://qwencloud.com/docs"
    if (model %in% c("qwen3.7-max", "qwen3.6-flash", "qwen4-max")) {
      # Old compatibility catalogs inferred vision for the entire 3.x family.
      source <- paste0("https://docs.qwencloud.com/models/", gsub(".", "-", model, fixed = TRUE))
      roles <- if (model == "qwen3.7-max") character() else c("add_img", "context_video")
      return(list(.gen_route("text.generate", roles, "text", transport = service, source = source,
                             limits = list(features = list("reasoning")))))
    }
    if (model %in% c("qwen3.8-max","qwen3.8-flash","qwen3.7-plus","qwen3.5-plus","qwen3.5-flash","qwen3-vl-plus"))
      return(list(.gen_route("text.generate",c("add_img","context_video"),"text",transport=service,source=source)))
    if (model == "qwen3-omni-flash")
      return(list(.gen_route("text.generate",c("add_img","context_video","context_audio"),"text",transport=service,source=source)))
    if (model %in% c("qwen-max","qwen-plus","qwen-turbo","qwen3-coder-plus"))
      return(list(.gen_route("text.generate",character(),"text",transport=service,source=source)))
    if (model %in% c("qwen-image-3.0-pro","qwen-image-3.0","qwen-image-2.1-pro","qwen-image-2.1-turbo","qwen-image-2.0-pro","wan2.7-image-pro","wan2.7-image"))
      return(list(.gen_route("image.generate","add_img","image",transport=service,source=source,limits=list(min_images=0L,max_images=6L))))
    if (model %in% c("qwen-image-edit-max","qwen-image-edit-plus"))
      return(list(.gen_route("image.generate","add_img","image","add_img",transport=service,source=source,limits=list(min_images=1L,max_images=6L))))
    if (model %in% c("qwen-image-max","qwen-image-plus"))
      return(list(.gen_route("image.generate",character(),"image",transport=service,source=source,limits=list(min_images=0L,max_images=0L))))
    if (model == "qwen3-tts-flash")
      return(list(.gen_route("audio.speak",character(),"audio",transport=service,source=source,limits=list(voices=as.list(.QWENCLOUD_TTS_VOICES)))))
    if (model == "qwen3-tts-instruct-flash")
      return(list(.gen_route("audio.speak","instructions","audio",transport=service,source=source,limits=list(voices=as.list(.QWENCLOUD_TTS_VOICES)))))
    if (model == "qwen3-asr-flash")
      return(list(.gen_route("audio.transcribe","audio","text","audio",transport=service,source=source)))
  }
  list()
}

.gen_catalog_get <- function(url,service,query=NULL) {
  header <- switch(service,replicate=httr::add_headers(Authorization=paste("Bearer",Sys.getenv("REPLICATE_API_TOKEN"))),
    fal=httr::add_headers(Authorization=paste("Key",.genflow_first_env(c("FAL_API_KEY","FAL_KEY")))), httr::accept_json())
  # httr removes an existing pagination/filter query when passed query=NULL.
  args <- list("GET",url,header,httr::timeout(60),httr::config(followlocation=FALSE),
               times=3,pause_cap=10,terminate_on=c(400L,401L,403L,404L),quiet=TRUE)
  if(length(query)) args$query <- query
  r <- do.call(httr::RETRY,args)
  .gen_provider_check(r,expected=200L,stage="management")
  jsonlite::fromJSON(httr::content(r,as="text",encoding="UTF-8"),simplifyVector=FALSE)
}

.gen_catalog_row <- function(service,id,type,description,routes,pricing="",features=character()) {
  if (!.gen_scalar(id) || !nzchar(id)) stop("Missing model identifier.")
  data.frame(service=service,model=id,type=type,pricing=pricing,description=description %||% "",
    features=paste(unique(features),collapse="|"),
    routes=as.character(jsonlite::toJSON(unname(routes),auto_unbox=TRUE,null="null")),stringsAsFactors=FALSE)
}

.gen_openrouter_row <- function(x,kind) {
  id <- x$id; reviewed <- .gen_reviewed_routes("openrouter",id)
  source <- .gen_openrouter_catalog_url(kind)
  input <- .gen_modalities(x$architecture$input_modalities)
  output <- .gen_modalities(x$architecture$output_modalities)
  routes <- list()
  if (kind=="transcription") {
    available <- "audio" %in% input && "transcription" %in% output &&
      "/api/v1/audio/transcriptions" %in% unlist(x$endpoints)
    routes <- list(.gen_stt_route("openrouter",source,x$canonical_slug,available))
    type <- "STT"
  } else if (kind=="speech") {
    routes <- list(.gen_route("audio.speak",if(startsWith(id,"google/")) "instructions","audio",transport=if(length(x$supported_voices) && "/api/v1/audio/speech" %in% unlist(x$endpoints) && !grepl("dialogue",id,fixed=TRUE)) "openrouter",source=source,revision=x$canonical_slug,
      limits=list(voices=x$supported_voices,wire_format=if(startsWith(id,"google/") || startsWith(id,"heygen/")) "pcm" else "mp3",sample_rate=if(startsWith(id,"heygen/")) 44100 else 24000)))
    type <- "TTS"
  } else if (kind=="models") {
    roles <- c(image="add_img",audio="context_audio",video="context_video",file="pdf")
    if ("text" %in% input && "text" %in% output && !("decision" %in% output || id == "google/lyria-4") && !any(vapply(reviewed,function(r) identical(r$operation,"audio.music"),logical(1)))) routes <- list(.gen_route("text.generate",unname(roles[intersect(names(roles),input)]),
      "text",transport="openrouter",source=source,revision=x$canonical_slug,
      limits=list(features=as.list(intersect(c("reasoning","tools"), unlist(x$supported_parameters))))))
    if ("audio" %in% output) routes <- c(routes,Filter(function(r) identical(r$operation,"audio.music"),reviewed))
    type <- if ("audio.music" %in% vapply(reviewed,`[[`,"","operation")) "Music" else if ("text" %in% output) "Chat" else "Unknown"
  } else if (kind=="images/models") {
    parameters <- x$supported_parameters
    min_images <- parameters$input_references$min %||% 0L
    max_images <- parameters$input_references$max %||% 0L
    formats <- unlist(parameters$output_format$values)
    raster <- intersect(c("png","jpeg","webp","jpg"),formats)
    routes <- list(.gen_route("image.generate",if(max_images>0) "add_img","image",if(min_images>0) "add_img",
      transport=if(!length(formats) || length(raster)) "openrouter",source=source,
      limits=list(min_images=min_images,max_images=max_images,output_format=if(length(raster)) raster[[1]],parameters=parameters)))
    type <- "Image"
  } else {
    routes <- Filter(function(r) identical(r$operation,"video.generate"),reviewed)
    if(!length(routes) && is.null(x$upscale_factor) && "first_frame" %in% unlist(x$supported_frame_images))
      routes <- list(.gen_route("video.generate","image","video","image","openrouter",source))
    if (!length(routes)) routes <- list(.gen_route(if(!is.null(x$upscale_factor)) "video.upscale" else "video.unknown",
      character(),"video",source=source))
    for(i in seq_along(routes)) {
      routes[[i]]$revision <- x$canonical_slug
      routes[[i]]$limits <- c(routes[[i]]$limits,x[intersect(names(x),c("supported_frame_images","supported_durations","generate_audio","upscale_factor"))])
      if (!is.null(routes[[i]]$transport))
        routes[[i]]$limits <- .gen_openrouter_video_limits(x,routes[[i]]$limits)
    }
    type <- "Video"
  }
  price <- x$pricing
  pricing <- if (!is.null(price$prompt) && !is.null(price$completion)) paste(1e6*as.numeric(price$prompt),1e6*as.numeric(price$completion),sep="/") else ""
  .gen_catalog_row("openrouter",id,type,x$description,routes,pricing,.gen_openrouter_tags(x,kind))
}

.gen_catalog_write <- function(rows,service,directory) {
  if (!length(rows)) stop("Provider returned an empty catalog.")
  out <- do.call(rbind,rows)
  dir.create(directory,recursive=TRUE,showWarnings=FALSE)
  utils::write.csv(out,file.path(directory,paste0(service,".csv")),row.names=FALSE,na="",fileEncoding="UTF-8")
  invisible(out)
}

.gen_model_index_cache <- new.env(parent=emptyenv())
.gen_model_index <- function(service,directory=NULL) {
  if (service == "openai" || !grepl("^[a-z0-9][a-z0-9._-]*$", service)) return(list())
  path <- file.path(.genflow_resolve_models_dir(directory),paste0(service,".csv"))
  stat <- file.info(path)
  if (is.na(stat$size)) return(list())
  stamp <- c(as.numeric(stat$mtime),as.numeric(stat$ctime),stat$size)
  cached <- .gen_model_index_cache[[service]]
  if (identical(cached$stamp,stamp) && identical(cached$path,path)) return(cached$index)
  df <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, colClasses = "character")
  index <- new.env(hash=TRUE,parent=emptyenv())
  names(df) <- tolower(names(df))
  ids <- trimws(as.character(df$model %||% df$id))
  owner <- df$service %||% df$provider
  if (length(owner)) {
    owner[is.na(owner) | !nzchar(trimws(owner))] <- service
    owners <- unique(owner)
    accepted <- owners[vapply(owners, .genflow_normalize_service_alias, "") == service]
    ids[!owner %in% accepted] <- NA_character_
  }
  for (i in seq_along(ids)) {
    id <- ids[[i]]
    if (is.na(id) || !nzchar(id)) next
    entry <- index[[id]] %||% list(type = as.character(df$type[i]))
    if (service %in% .gen_routed_services && "routes" %in% names(df) &&
        !is.na(df$routes[i]) && nzchar(df$routes[i])) {
      routes <- jsonlite::fromJSON(df$routes[i], simplifyVector = FALSE)
      entry$routes <- c(entry$routes, routes)
      if (service == "openrouter" && is.null(entry$canonical_id) && length(routes)) {
        slug <- routes[[1]]$revision
        if (.gen_scalar(slug) && nzchar(slug)) entry$canonical_id <- slug
      }
    }
    if (service == "gemini" && .gen_scalar(df$canonical_id[i]) && nzchar(df$canonical_id[i]))
      entry$canonical_id <- df$canonical_id[i]
    if (.gen_scalar(df$features[i]) && nzchar(df$features[i]))
      entry$features <- union(entry$features, strsplit(df$features[i], "|", fixed = TRUE)[[1]])
    if (service == "hf" && .gen_scalar(df$description[i]) && startsWith(df$description[i], "task="))
      entry$task <- sub(";.*", "", substring(df$description[i], 6L))
    if (service == "hf" && .gen_scalar(df$description[i]) && grepl("providers=", df$description[i], fixed = TRUE)) {
      providers <- sub(";.*", "", sub(".*providers=", "", df$description[i]))
      entry$native <- "hf-inference" %in% strsplit(providers, "|", fixed = TRUE)[[1L]]
    }
    index[[id]] <- entry
  }
  .gen_model_index_cache[[service]] <- list(path=path,stamp=stamp,index=index)
  index
}

#' Read documented operations and input roles for a model
#' @param service Provider identifier.
#' @param model Provider model identifier.
#' @param directory Optional model catalog directory.
#' @return List of routes with their input roles, restrictions and source.
#' @export
gen_model_routes <- function(service,model,directory=NULL) {
  if (!.gen_scalar(service) || !.gen_scalar(model) || !nzchar(model)) return(list())
  frozen <- getOption("genflow.model_routes")
  if(identical(frozen$service,service) && identical(frozen$model,model)) return(frozen$routes)
  ctx <- .gen_record_context(.genflow_normalize_service_alias(service), directory)
  .gen_model_record(ctx, model)$routes
}

.gen_effective_routes <- function(service,model,routes,directory,has_details) {
  reconstruction <- .gen_3d_model_route(service,model)
  if (!is.null(reconstruction)) return(list(reconstruction))
  if(has_details) {
    path <- .gen_route_file(service,model,directory)
    if(file.exists(path)) {
      catalog <- file.path(.genflow_resolve_models_dir(directory),paste0(service,".csv"))
      if(!file.exists(catalog) || file.mtime(path)>=file.mtime(catalog))
        return(jsonlite::read_json(path,simplifyVector=FALSE))
    }
  }
  reviewed <- .gen_reviewed_routes(service,model)
  if (service == "qwencloud" && length(reviewed) && reviewed[[1L]]$operation == "text.generate" &&
      (!length(routes) || identical(routes[[1L]]$transport, service))) return(reviewed)
  if (length(reviewed) && identical(reviewed[[1L]]$operation,"video.generate") && !is.null(reviewed[[1L]]$transport)) {
    if (length(routes) && !is.null(routes[[1L]]$revision)) {
      for (i in seq_along(reviewed)) if (is.null(reviewed[[i]]$revision)) reviewed[[i]]$revision <- routes[[1L]]$revision
    }
    # Reapply the reviewed input contract, keeping size evidence from a
    # qualified endpoint. A catalog must never replace the reviewed transport.
    media <- Filter(function(r) identical(r$operation,"video.generate") && identical(r$transport,service),routes)
    if (length(media)) {
      facts <- media[[1L]]$limits
      keys <- intersect(names(facts),c("size_defaults","resolution_field","resolution_values","resolution_numeric",
        "supported_sizes","pixel_grid","resolutions","aspect_ratios","supported_durations","duration_field","duration_type","durations"))
      for (i in seq_along(reviewed)) reviewed[[i]]$limits[keys] <- facts[keys]
    }
    return(reviewed)
  }
  if(length(routes)) routes else reviewed
}

#' Match the actual piece inputs against documented model routes
#' @inheritParams gen_model_routes
#' @param operation Studio operation ID.
#' @param inputs Connected media arguments. Repeat each argument once per item.
#' @param complete Require every mandatory input (execution rather than editing).
#' @return A list with compatible and reason fields.
#' @export
gen_model_match <- function(service,model,operation,inputs=character(),complete=TRUE,directory=NULL) {
  routes <- gen_model_routes(service,model,directory)
  .gen_match_routes(routes,operation,inputs,complete)
}

#' List models with an authoring decision for the current piece
#' @inheritParams gen_model_match
#' @param empty_inputs Reserved but unfilled media arguments, repeated per slot.
#' @return Catalog data frame with model compatibility and reason columns.
#'   Every service exposes `canonical_id`, `capability_tags`, `pending_tags`
#'   and `operations`. Provider-declared tags alone do not grant compatibility.
#'   A missing decision (`compatible = NA`) indicates unverified support.
#'   `needs_inputs` identifies authoring choices missing a required input.
#'   The `manual` attribute indicates whether unlisted IDs may be entered.
#' @export
gen_model_choices <- function(service,operation,inputs=character(),directory=NULL,empty_inputs=character()) {
  if(!.gen_scalar(service)) stop("Select a provider.")
  service <- .genflow_normalize_service_alias(service)
  df <- gen_models(service,directory)
  if (service == "vgenv" && !nrow(df) && identical(operation,"video.generate")) {
    # Only an authenticated refresh can advertise a project's restricted Origin tiers.
    df <- .vgenv_catalog()
    df$source_file <- ""
  }
  if (identical(operation,"model3d.generate")) {
    profiles <- gen_3d_models(service)
    df <- df[FALSE,,drop=FALSE]
    for (p in profiles) df <- rbind(df,data.frame(service=service,model=p$model,type="Model3D",pricing="",description=p$label,source_file=""))
    return(.gen_qualify_choices(df, operation, inputs, directory, FALSE, empty_inputs))
  }
  if (service %in% .gen_server_stt) {
    df <- data.frame(service = service, model = .stt_default_model(service), type = "STT",
                     pricing = "", description = "", source_file = "")
  }
  if (service == "local-native" && operation %in% c("audio.transcribe", "audio.speak")) {
    # Managed files can be installed or deleted independently of the CSV.
    native <- gen_native_models(managed_only = TRUE)
    native <- native[native$modality %in% c("stt", "tts"), , drop = FALSE]
    empty <- rep("", nrow(native))
    df <- data.frame(service = rep(service, nrow(native)), model = native$filename,
                     type = toupper(native$modality), pricing = empty, description = empty,
                     source_file = empty)
    if (operation == "audio.speak" && is.null(directory)) {
      path <- .gen_mimi_path()
      if (nzchar(path) && file.exists(.gen_mimi_sample(path)) && !.mimi$model %in% df$model)
        df <- rbind(df, data.frame(service=service, model=.mimi$id, type="TTS",
          pricing="", description="Mimi · 5 épocas", source_file=""))
    }
  }
  if (service == "elevenlabs") {
    ids <- .gen_sound_models()
    df <- data.frame(service = service, model = unlist(ids, use.names = FALSE),
                     type = rep(c("SFX", "Music"), lengths(ids)), pricing = "", description = "", source_file = "")
  }
  if (service == "local-native" && operation %in% c("audio.music", "audio.sfx", "video.generate", "image.generate")) {
    native <- switch(operation, image.generate = .gen_native_image_catalog(),
      video.generate = .gen_native_video_catalog(), .gen_native_sound_catalog())
    native$source_file <- ""
    df <- rbind(native, df[!df$model %in% native$model, , drop = FALSE])
  }
  if (!service %in% .gen_routed_services) {
    manual <- !service %in% c("local-native", "assemblyai", "cloudflare", "voicegain", "elevenlabs", "comfyui")
    return(.gen_qualify_choices(df, operation, inputs, directory, manual, empty_inputs))
  }
  if (service == "vgenv") return(.gen_qualify_choices(df, operation, inputs, directory, FALSE, empty_inputs))
  if (service == "qwencloud") {
    for (entry in .qwencloud_catalog_entries()) {
      if (!entry$model %in% df$model) {
        df <- rbind(df, data.frame(service="qwencloud", model=entry$model, type=entry$type,
          pricing="", description=entry$description, source_file="", stringsAsFactors=FALSE))
      }
    }
  }
  defaults <- gen_block_contracts()
  blocks <- Filter(function(b) identical(b$studio$id,operation),defaults)
  known <- if(length(blocks)) blocks[[1]]$arguments$properties$model[["x-default-by"]]$values[[service]]
  if (operation=="video.generate") {
    video <- gen_block_contracts("gen_video")$studio$models
    known <- unique(c(known,vapply(Filter(function(m) m$service==service,video),`[[`,"","model")))
  }
  if(operation=="text.generate" && service=="gemini") known <- c(known,.GEMINI_TEXT_DEFAULT_MODEL)
  if(operation=="audio.transcribe" && service=="replicate") known <- c(known,"openai/whisper")
  file_stt <- operation=="audio.transcribe" && service %in% names(.stt_file_models)
  if (file_stt) known <- if (!any(df$type %in% "STT")) .stt_file_models[[service]]
  if(operation=="video.generate" && service=="replicate") known <- c(known,"google/veo-3.1","google/veo-3.1-fast")
  for(id in setdiff(unlist(known),df$model)) df <- rbind(df,data.frame(service=service, model=id,
    type=if (file_stt) "STT" else "Unknown",pricing="",description="",source_file=""))
  if (file_stt) df <- df[order(df$type != "STT"),,drop=FALSE]
  .gen_qualify_choices(df, operation, inputs, directory, FALSE, empty_inputs)
}

.gen_qualify_choices <- function(df, operation, inputs, directory, manual, empty_inputs = character()) {
  df <- df[!duplicated(df$model), , drop = FALSE]
  records <- .gen_model_records(df, directory)
  df <- .gen_model_tags(df, records, choices = TRUE)
  decisions <- lapply(records, .gen_choice_decision, operation = operation, inputs = inputs,
                      empty_inputs = empty_inputs)
  df$compatible <- vapply(decisions, `[[`, logical(1), "compatible")
  df$reason <- vapply(decisions, function(d) d$reason %||% "", character(1))
  df$needs_inputs <- vapply(decisions, function(d) length(d$missing) > 0L, logical(1))
  attr(df, "manual") <- manual
  df
}
