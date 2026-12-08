# A route describes one operation. Input names are Genflow arguments; wire
# field names stay inside the corresponding adapter.
.gen_route <- function(operation, inputs, output, required=character(), transport=NULL,
                       source=NULL, revision=NULL, limits=list()) {
  list(operation=operation, inputs=as.list(inputs), required=as.list(required),
       output=output, transport=transport, source=source, revision=revision, limits=limits)
}

.gen_video_routes <- function(service, model) {
  make <- function(inputs=character(), required=character(), limits=list())
    .gen_route("video.generate", inputs, "video", required, service, model, limits=limits)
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

.gen_reviewed_routes <- function(service,model) {
  if (!.gen_scalar(model)) return(list())
  reconstruction <- .gen_3d_model_route(service,model)
  if (!is.null(reconstruction)) return(list(reconstruction))
  if (service == "local-native") return(.gen_native_sound_routes(model))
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
    if (model %in% c("qwen4-max","qwen3.8-max","qwen3.8-flash","qwen3.7-plus","qwen3.5-plus","qwen3.5-flash","qwen3-vl-plus"))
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

.gen_catalog_row <- function(service,id,type,description,routes,pricing="") {
  if (!.gen_scalar(id) || !nzchar(id)) stop("Missing model identifier.")
  data.frame(service=service,model=id,type=type,pricing=pricing,description=description %||% "",
    routes=as.character(jsonlite::toJSON(unname(routes),auto_unbox=TRUE,null="null")),stringsAsFactors=FALSE)
}

.gen_openrouter_row <- function(x,kind) {
  id <- x$id; reviewed <- .gen_reviewed_routes("openrouter",id)
  source <- paste0("https://openrouter.ai/api/v1/",if(kind=="speech") "models?output_modalities=speech" else kind)
  input <- unlist(x$architecture$input_modalities)
  output <- unlist(x$architecture$output_modalities)
  routes <- list()
  if (kind=="speech") {
    routes <- list(.gen_route("audio.speak",if(startsWith(id,"google/")) "instructions","audio",transport=if(length(x$supported_voices) && "/api/v1/audio/speech" %in% unlist(x$endpoints) && !grepl("dialogue",id,fixed=TRUE)) "openrouter",source=source,revision=x$canonical_slug,
      limits=list(voices=x$supported_voices,wire_format=if(startsWith(id,"google/") || startsWith(id,"heygen/")) "pcm" else "mp3",sample_rate=if(startsWith(id,"heygen/")) 44100 else 24000)))
    type <- "TTS"
  } else if (kind=="models") {
    roles <- c(image="add_img",audio="context_audio",video="context_video",file="pdf")
    if ("text" %in% input && "text" %in% output && !any(vapply(reviewed,function(r) identical(r$operation,"audio.music"),logical(1)))) routes <- list(.gen_route("text.generate",unname(roles[intersect(names(roles),input)]),
      "text",transport="openrouter",source=source,revision=x$canonical_slug))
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
    }
    type <- "Video"
  }
  price <- x$pricing
  pricing <- if (!is.null(price$prompt) && !is.null(price$completion)) paste(1e6*as.numeric(price$prompt),1e6*as.numeric(price$completion),sep="/") else ""
  .gen_catalog_row("openrouter",id,type,x$description,routes,pricing)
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
  if (!service %in% c("openrouter","replicate","fal","gemini","qwencloud")) return(list())
  path <- file.path(.genflow_resolve_models_dir(directory),paste0(service,".csv"))
  stat <- file.info(path)
  if (is.na(stat$size)) return(list())
  stamp <- c(as.numeric(stat$mtime),as.numeric(stat$ctime),stat$size)
  cached <- .gen_model_index_cache[[service]]
  if (identical(cached$stamp,stamp) && identical(cached$path,path)) return(cached$index)
  df <- utils::read.csv(path,stringsAsFactors=FALSE,check.names=FALSE)
  index <- new.env(hash=TRUE,parent=emptyenv())
  if ("routes" %in% names(df)) for(i in seq_len(nrow(df))) {
    id <- df$model[i]
    if (nzchar(id) && !is.na(df$routes[i]) && nzchar(df$routes[i]))
      index[[id]] <- c(index[[id]],jsonlite::fromJSON(df$routes[i],simplifyVector=FALSE))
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
  routes <- .gen_model_index(service,directory)[[model]]
  .gen_effective_routes(service,model,routes,directory,service %in% c("fal","replicate"))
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
  if (length(reviewed) && identical(reviewed[[1L]]$operation,"video.generate") && !is.null(reviewed[[1L]]$transport)) {
    if (length(routes) && !is.null(routes[[1L]]$revision)) {
      for (i in seq_along(reviewed)) if (is.null(reviewed[[i]]$revision)) reviewed[[i]]$revision <- routes[[1L]]$revision
    }
    return(reviewed)
  }
  if(length(routes)) routes else reviewed
}

#' Match the actual piece inputs against documented model routes
#' @inheritParams gen_model_routes
#' @param operation Studio operation ID.
#' @param inputs Connected media arguments.
#' @param complete Require every mandatory input (execution rather than editing).
#' @return A list with compatible and reason fields.
#' @export
gen_model_match <- function(service,model,operation,inputs=character(),complete=TRUE,directory=NULL) {
  routes <- gen_model_routes(service,model,directory)
  .gen_match_routes(routes,operation,inputs,complete)
}

.gen_match_routes <- function(routes,operation,inputs,complete) {
  matching <- Filter(function(x) identical(x$operation,operation) && !is.null(x$transport),routes)
  labels <- c(add_img="imagem",image="imagem da cena",audio="fala",source_video="vídeo para editar",
    reference_clip="vídeo de referência",reference_sound="áudio de referência",reference_audio="referência de voz",
    context_video="vídeo para análise",context_audio="áudio para análise",pdf="PDF",lyrics="letra",instructions="instruções")
  describe <- function(keys) paste(ifelse(keys %in% names(labels),unname(labels[keys]),keys),collapse=", ")
  reason <- "Sem integração confirmada para esta operação"
  pending <- NULL
  for (route in matching) {
    extra <- setdiff(inputs,unlist(route$inputs)); missing <- setdiff(unlist(route$required),inputs)
    if (!length(extra) && !length(missing)) return(list(compatible=TRUE,reason=NULL,missing=list()))
    if(!length(extra)) {
      reason <- paste("Requer",describe(missing))
      if(is.null(pending) || length(missing)<length(pending$missing))
        pending <- list(compatible=!complete,reason=reason,missing=as.list(missing))
    } else reason <- paste("Entrada sem suporte:",describe(extra))
  }
  pending %||% list(compatible=FALSE,reason=reason,missing=list())
}

#' List models with an authoring decision for the current piece
#' @inheritParams gen_model_match
#' @return Catalog data frame with model compatibility and reason columns.
#' @export
gen_model_choices <- function(service,operation,inputs=character(),directory=NULL) {
  if(!.gen_scalar(service)) stop("Select a provider.")
  df <- gen_models(service,directory)
  if (identical(operation,"model3d.generate")) {
    profiles <- gen_3d_models(service)
    df <- df[FALSE,,drop=FALSE]
    for (p in profiles) df <- rbind(df,data.frame(service=service,model=p$model,type="Model3D",pricing="",description=p$label,source_file=""))
    choices <- lapply(df$model,function(id) .gen_match_routes(.gen_reviewed_routes(service,id),operation,inputs,FALSE))
    df$compatible <- vapply(choices,`[[`,logical(1),"compatible")
    df$reason <- vapply(choices,function(x)x$reason %||% "",character(1))
    df$needs_inputs <- vapply(choices,function(x)length(x$missing)>0L,logical(1))
    return(df)
  }
  native_sound <- service == "local-native" && operation %in% c("audio.music", "audio.sfx")
  if (native_sound) {
    sound <- .gen_native_sound_catalog()
    sound$source_file <- ""
    df <- rbind(sound, df[!df$model %in% sound$model, , drop = FALSE])
  } else if (!service %in% c("openrouter","gemini","replicate","fal","qwencloud")) return(df)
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
  if(operation=="video.generate" && service=="replicate") known <- c(known,"google/veo-3.1","google/veo-3.1-fast")
  for(id in setdiff(unlist(known),df$model)) df <- rbind(df,data.frame(service=service, model=id,
    type="Unknown",pricing="",description="",source_file=""))
  df <- df[!duplicated(df$model),,drop=FALSE]
  index <- .gen_model_index(service,directory)
  schema_dir <- file.path(.genflow_resolve_models_dir(directory),"schemas")
  has_details <- service %in% c("fal","replicate") && dir.exists(schema_dir) && any(startsWith(list.files(schema_dir),paste0(service,"-")))
  df$compatible <- rep(NA,nrow(df)); df$reason <- rep("",nrow(df)); df$needs_inputs <- rep(FALSE,nrow(df))
  for(i in seq_len(nrow(df))) {
    id <- df$model[i]
    routes <- .gen_effective_routes(service,id,index[[id]],directory,has_details)
    decision <- .gen_match_routes(routes,operation,inputs,FALSE)
    df$compatible[i] <- decision$compatible; df$reason[i] <- decision$reason %||% ""
    df$needs_inputs[i] <- length(decision$missing)>0L
  }
  df
}
