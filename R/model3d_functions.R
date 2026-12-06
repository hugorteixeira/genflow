#' Reconstruct a GLB from views of one subject
#'
#' The model catalog and view names come from the model3d.generate contract.
#' A local call runs TRELLIS directly. API calls submit once and retain a
#' receipt so polling and downloading can resume without another generation.
#' @param image Local frontal reference image, or a genflow agent.
#' @param views Named local paths, using front, left, back and right. Supply the
#'   front either here or through image. All views should depict the same pose.
#' @param service local-native, fal, or comfyui.
#' @param model A model ID returned by gen_3d_models.
#' @param resolution Optional local TRELLIS generation grid, 512 or 1024.
#' @param rigging Request a rigged GLB on a supporting endpoint.
#' @param directory Output directory.
#' @param label Output filename label.
#' @param persist Persist the GLB in the chosen directory.
#' @param timeout_api Whole-call deadline in seconds. The default for TRELLIS.2 is 600 seconds.
#' @param poll_interval Seconds between remote status checks.
#' @param timeout Time budget in seconds for one operation.
#' @param key Submission identity used by the ComfyUI workflow.
#' @param receipt Receipt from gen_3d_submit or gen_3d_poll.
#' @param ... Named call or agent overrides.
#' @return gen_3d and gen_3d_collect return a common Genflow result with a GLB
#'   path. Remote operations retain model3d_receipt. gen_3d_models returns
#'   supported profiles, preflight reports readiness, submit returns a receipt,
#'   and poll returns its state.
#' @export
gen_3d <- function(image=NULL, ...) UseMethod("gen_3d")

#' @rdname gen_3d
#' @export
gen_3d_models <- function(service=NULL) {
  profiles <- gen_block_contracts("model3d.generate")$reconstruction$models
  if (is.null(service)) return(profiles)
  Filter(function(p) identical(p$service,service),profiles)
}

.gen_3d_invalid <- function(reason) .gen_stop("model3d_settings",params=list(reason=reason),
  stage="validation",outcome="not_started")

.gen_3d_model_route <- function(service,model) {
  if (!service %in% c("local-native","fal","comfyui")) return(NULL)
  for (p in gen_3d_models(service)) if (identical(p$model,model))
    return(.gen_route("model3d.generate",c("image",if(p$max_views>1L)c("left","back","right")),"model3d",
      "image",service,p$source %||% p$model,limits=list(max_views=p$max_views,rigging=isTRUE(p$rigging))))
  NULL
}

.gen_3d_profile <- function(service,model=NULL,resolution=NULL,rigging=FALSE) {
  profiles <- gen_3d_models(service)
  if (!is.null(model)) profiles <- Filter(function(p) identical(p$model,model),profiles)
  if (!length(profiles) || !.gen_scalar(service)) .gen_3d_invalid("Selecione um serviço e modelo 3D compatíveis.")
  p <- profiles[[1L]]
  if (!is.null(resolution) && (length(resolution)!=1L || !is.numeric(resolution) || !resolution %in% unlist(p$resolutions)))
    .gen_3d_invalid("A resolução selecionada não é oferecida por este modelo.")
  if (!is.logical(rigging) || length(rigging)!=1L || is.na(rigging) || (rigging && !isTRUE(p$rigging)))
    .gen_3d_invalid("Este modelo não oferece o esqueleto solicitado.")
  p
}

.gen_3d_views <- function(image,views,max_views) {
  order <- unlist(gen_block_contracts("model3d.generate")$reconstruction$views,use.names=FALSE)
  if (!is.null(views) && !is.list(views) && !is.character(views)) .gen_3d_invalid("Use caminhos de imagens nomeados por vista.")
  views <- as.list(views)
  if (length(views) && (is.null(names(views)) || anyDuplicated(names(views)) || !all(names(views) %in% order)))
    .gen_3d_invalid("Identifique cada vista uma vez como front, left, back ou right.")
  if (!is.null(image) && !is.null(views$front)) .gen_3d_invalid("Forneça uma única vista frontal.")
  if (!is.null(image)) views$front <- image
  if (is.null(views$front) || length(views)>max_views) .gen_3d_invalid("Confira a vista frontal e a quantidade de vistas aceita pelo modelo.")
  views <- views[intersect(order,names(views))]
  if (!all(vapply(views,function(path) .gen_scalar(path) && utils::file_test("-f",path) && file.access(path,4L)==0L,logical(1))))
    .gen_3d_invalid("Uma das imagens não existe ou não pode ser lida.")
  views
}

.gen_3d_request <- function(p,views,rigging,timeout) {
  budget <- .gen_image_budget(timeout)
  hunyuan <- identical(p$model,"fal-ai/hunyuan-3d/v3.1/pro/image-to-3d")
  urls <- lapply(views,function(path) {
    inspected <- .gen_image_inspect(.gen_image_read_file(path),budget())
    meta <- inspected$metadata; bytes <- inspected$bytes
    formats <- if (hunyuan) c("png","jpeg","webp") else c("png","jpeg")
    if (!meta$format %in% formats || (hunyuan && (length(bytes)>8*1024^2 || min(meta$width,meta$height)<128 || max(meta$width,meta$height)>5000)))
      .gen_3d_invalid(paste("Confira formato e dimensões da imagem para",p$label))
    paste0("data:",meta$mime,";base64,",openssl::base64_encode(bytes))
  })
  if (hunyuan) {
    wire <- c(front="input_image_url",left="left_image_url",back="back_image_url",right="right_image_url")
    names(urls) <- unname(wire[names(urls)])
    return(c(urls,list(generate_type="Normal",enable_pbr=TRUE)))
  }
  list(image_urls=unname(urls),should_texture=TRUE,enable_pbr=TRUE,enable_rigging=rigging)
}

#' @rdname gen_3d
#' @export
gen_3d_preflight <- function(image=NULL,views=NULL,service="fal",model=NULL,rigging=FALSE,timeout=30,resolution=NULL) {
  tryCatch({
    p <- .gen_3d_profile(service,model,resolution,rigging)
    views <- .gen_3d_views(image,views,p$max_views)
    if (service=="local-native") .gen_3d_native_runtime(length(views)>1L,resolution %||% 512L)
    if (service=="fal") {
      if (!nzchar(.genflow_first_env(c("FAL_API_KEY","FAL_KEY"))))
        .gen_stop("missing_credential",params=list(credential="FAL_API_KEY"),stage="preflight",outcome="not_started")
      .gen_3d_request(p,views,rigging,timeout)
    }
    if (service=="comfyui") return(gen_model3d_preflight(timeout))
    list(ready=TRUE)
  },error=function(e) list(ready=FALSE,reason=conditionMessage(e),error=gen_diagnostic(e,stage="preflight",outcome="not_started")))
}

.gen_3d_receipt <- function(r) {
  if (!is.list(r) || !identical(r$kind,"model3d") || !isTRUE(r$schema_version==1L) ||
      !.gen_scalar(r$id) || !.gen_scalar(r$service) || !r$service %in% c("fal","comfyui") || !.gen_scalar(r$model))
    stop("Recibo de reconstrução 3D inválido.",call.=FALSE)
  .gen_3d_profile(r$service,r$model,rigging=r$rigging %||% FALSE)
  if (r$service=="fal") .gen_video_url(r)
  r
}

#' @rdname gen_3d
#' @export
gen_3d_submit <- function(image=NULL,views=NULL,service="fal",model=NULL,rigging=FALSE,key=NULL,timeout=120) {
  budget <- .gen_image_budget(timeout)
  p <- .gen_3d_profile(service,model,rigging=rigging)
  views <- .gen_3d_views(image,views,p$max_views)
  if (service=="fal") {
    body <- .gen_3d_request(p,views,rigging,budget())
    answer <- .gen_video_http("fal","POST",paste0("https://queue.fal.run/",p$model),body=body,timeout=budget())
    op <- list(id=answer$request_id,queue_url=answer$response_url)
  } else if (service=="comfyui") {
    op <- gen_model3d_submit(views$front,key %||% paste(format(openssl::rand_bytes(16L)),collapse=""),timeout=budget())
  } else .gen_3d_invalid("Use gen_3d para a reconstrução local direta.")
  .gen_3d_receipt(c(list(schema_version=1L,kind="model3d",service=service,model=p$model,rigging=rigging),op))
}

#' @rdname gen_3d
#' @export
gen_3d_poll <- function(receipt,timeout=60) {
  r <- .gen_3d_receipt(receipt)
  if (r$service=="comfyui") return(gen_model3d_poll(r,timeout))
  .gen_video_poll(r,timeout)
}

#' @rdname gen_3d
#' @export
gen_3d_collect <- function(receipt,directory=NULL,label=NULL,persist=TRUE,timeout=300) {
  r <- .gen_3d_receipt(receipt)
  budget <- .gen_image_budget(timeout)
  if (r$service=="comfyui") {
    scratch <- tempfile("genflow-glb-"); dir.create(scratch)
    path <- gen_model3d_collect(r,scratch,budget())
  } else {
    answer <- .gen_video_http("fal","GET",.gen_video_url(r),timeout=budget())
    output <- if (isTRUE(r$rigging)) answer$rigged_character_glb else answer$model_glb
    if (!.gen_scalar(output$url)) .gen_stop("model3d_api_output",stage="collect",outcome="failed")
    path <- .gen_video_download(output$url,"fal",budget(),extension="glb")
  }
  keep <- FALSE
  on.exit(if (!keep) unlink(if (r$service=="comfyui") scratch else path,recursive=TRUE),add=TRUE)
  .gen_3d_check_glb(path,isTRUE(r$rigging))
  result <- list(status_api="SUCCESS",status_msg="OK",service=r$service,model=r$model,model3d_receipt=r)
  target <- tryCatch(.genflow_copy_artifact(path,.genflow_media_directory(directory,"models3d",persist),label,r$service,r$model,"glb"),error=identity)
  keep <- inherits(target,"error")
  result$response_value <- if (keep) path else target
  persistence <- if (keep) .genflow_persistence(error=target) else .genflow_persistence(target,persist)
  .genflow_complete_result(result,persistence=persistence)
}

.gen_3d_check_glb <- function(path,rigging=FALSE) {
  fail <- function() .gen_stop("model3d_api_output",stage="collect",outcome="failed")
  size <- file.size(path)
  if (is.na(size) || size<28 || size>.Machine$integer.max) fail()
  conn <- file(path,"rb"); on.exit(close(conn))
  word <- function() readBin(conn,"integer",1L,size=4L,endian="little")
  if (!identical(readBin(conn,"raw",4L),charToRaw("glTF")) || !identical(word(),2L) || word()!=size) fail()
  n <- word()
  if (n<=0 || n>min(size-20,32*1024^2) || !identical(readBin(conn,"raw",4L),charToRaw("JSON"))) fail()
  doc <- tryCatch(jsonlite::parse_json(rawToChar(readBin(conn,"raw",n)),simplifyVector=FALSE),error=function(e) NULL)
  if (!identical(doc$asset$version,"2.0") || !length(doc$meshes) ||
      !any(vapply(doc$meshes,function(m) any(vapply(m$primitives,function(v) !is.null(v$attributes$POSITION),logical(1))),logical(1)))) fail()
  resources <- c(doc$buffers,doc$images)
  if (any(vapply(resources,function(x) !is.null(x$uri) && !startsWith(x$uri,"data:"),logical(1)))) fail()
  if (size>20+n && (!identical(word(),as.integer(size-28-n)) || !identical(readBin(conn,"raw",4L),as.raw(c(66,73,78,0))))) fail()
  if (rigging && !(any(vapply(doc$skins,function(s) length(s$joints)>0L,logical(1))) &&
      any(vapply(doc$nodes,function(node) !is.null(node$skin) && !is.null(node$mesh),logical(1))))) fail()
  invisible(TRUE)
}

#' @rdname gen_3d
#' @export
gen_3d.default <- function(image=NULL,views=NULL,service="local-native",model=NULL,resolution=NULL,rigging=FALSE,
                           directory=NULL,label=NULL,persist=TRUE,timeout_api=NULL,poll_interval=3,...) {
  started <- Sys.time(); receipt <- NULL; stage <- "validation"
  result <- tryCatch({
    if (is.character(views)) views <- as.list(views)
    args <- list(image=image,views=views,service=service,model=model,resolution=resolution,rigging=rigging,
      directory=directory,label=label,persist=persist,timeout_api=timeout_api,poll_interval=poll_interval)
    check <- .gen_prepare_call("gen_3d",args,check_capabilities=FALSE,portable=FALSE)
    if (!check$valid) .gen_validation_stop(check$errors,"gen_3d")
    timeout_api <- check$args$timeout_api
    p <- .gen_3d_profile(service,model,resolution,rigging); model <- p$model
    views <- .gen_3d_views(image,views,p$max_views)
    if (service=="local-native") {
      dir <- .genflow_media_directory(directory,"models3d",persist)
      if (!dir.exists(dir)) dir.create(dir,recursive=TRUE,showWarnings=FALSE)
      native <- gen_model3d_local(views$front,dir,timeout=timeout_api,views=views[setdiff(names(views),"front")],
        resolution=resolution %||% 512L,label=label)
      native$status_msg <- if (native$status_api=="SUCCESS") "OK" else native$error$message
      .genflow_complete_result(native,persistence=.genflow_persistence(native$response_value,persist),error=native$error)
    } else {
      budget <- .gen_image_budget(timeout_api)
      stage <- "submit"
      receipt <- gen_3d_submit(views=views,service=service,model=model,rigging=rigging,timeout=min(120,budget()))
      stage <- "poll"
      repeat {
        status <- gen_3d_poll(receipt,min(60,budget())); receipt <- status$receipt
        if (status$state=="failed") .gen_stop("provider_task_failed",stage=stage,outcome="failed")
        if (status$state=="ready") break
        Sys.sleep(min(poll_interval,budget()))
      }
      stage <- "collect"
      gen_3d_collect(receipt,directory,label,persist,budget())
    }
  },error=function(e) {
    diagnostic <- if (!is.null(e$diagnostic)) gen_diagnostic(e) else gen_diagnostic(e,stage=stage,
      outcome=if(stage=="validation") "not_started" else "unknown")
    .genflow_complete_result(list(status_api="ERROR",status_msg=diagnostic$message,service=service,model=model,
      response_value=NULL,model3d_receipt=receipt),error=diagnostic)
  })
  result$duration <- as.numeric(difftime(Sys.time(),started,units="secs"))
  result
}

#' @rdname gen_3d
#' @export
gen_3d.genflow_agent <- function(image,...) {
  args <- .genflow_prepare_agent_args(.genflow_normalize_agent_fields(image),list(...),formals(gen_3d.default))
  do.call(gen_3d.default,args,quote=TRUE)
}
