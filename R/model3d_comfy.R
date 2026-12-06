# A local ComfyUI API-format workflow. Only the administrator may select a
# custom graph. Portable project documents contain neither paths nor servers.
.gen_comfy_base <- function() sub("/+$","",Sys.getenv("GENFLOW_COMFYUI_URL","http://127.0.0.1:8188"))
.gen_comfy_json <- function(response) {
  httr::stop_for_status(response)
  jsonlite::fromJSON(httr::content(response,"text",encoding="UTF-8"),simplifyVector=FALSE)
}

.gen_model3d_graph <- function() {
  file <- Sys.getenv("GENFLOW_COMFYUI_WORKFLOW",system.file("stage3d","hunyuan.json",package="genflow",mustWork=TRUE))
  graph <- jsonlite::read_json(file,simplifyVector=FALSE)
  nodes <- function(type) names(Filter(function(n)identical(n$class_type,type),graph))
  load <- nodes("LoadImage"); save <- nodes("SaveGLB")
  if (length(load)!=1L || length(save)!=1L) stop("O workflow ComfyUI deve conter um LoadImage e um SaveGLB.",call.=FALSE)
  list(nodes=graph,load=load,save=save)
}

#' Generate a model from a reference image using a local ComfyUI server
#'
#' Submit once and retain the receipt for polling and collecting the GLB.
#' The default workflow uses Hunyuan3D 2.1. GENFLOW_COMFYUI_WORKFLOW may point
#' to an API graph with one LoadImage and one SaveGLB (for example, a textured pipeline).
#' @param image Local reference image.
#' @param key Unique submission key.
#' @param receipt The returned submission receipt.
#' @param directory Local output directory.
#' @param timeout HTTP timeout in seconds.
#' @return A receipt, poll status, or path of the downloaded GLB respectively.
#' @export
gen_model3d_submit <- function(image,key,timeout=60) {
  stopifnot(file.exists(image),.gen_scalar(key))
  graph <- .gen_model3d_graph()
  load <- graph$load; save <- graph$save; graph <- graph$nodes
  base <- .gen_comfy_base()
  uploaded <- .gen_comfy_json(httr::POST(paste0(base,"/upload/image"),httr::timeout(timeout),
    body=list(image=httr::upload_file(image),type="input"),encode="multipart"))
  graph[[load]]$inputs$image <- paste(c(if(nzchar(uploaded$subfolder %||% "")) uploaded$subfolder,uploaded$name),collapse="/")
  graph[[save]]$inputs$filename_prefix <- paste0("3d/genflow-",key)
  value <- .gen_comfy_json(httr::POST(paste0(base,"/prompt"),httr::timeout(timeout),
    body=list(prompt=graph,client_id=key),encode="json"))
  if (!.gen_scalar(value$prompt_id)) stop("ComfyUI não devolveu um prompt_id.",call.=FALSE)
  list(id=value$prompt_id,output=save)
}

#' @rdname gen_model3d_submit
#' @export
gen_model3d_preflight <- function(timeout=8) {
  tryCatch({
    graph <- .gen_model3d_graph()$nodes
    info <- .gen_comfy_json(httr::GET(paste0(.gen_comfy_base(),"/object_info"),httr::timeout(timeout)))
    missing <- setdiff(vapply(graph,`[[`,character(1),"class_type"),names(info))
    if (length(missing)) return(list(ready=FALSE,reason=paste("O ComfyUI precisa destas peças:",paste(missing,collapse=", "))))
    for (node in graph) if (!is.null(node$inputs$ckpt_name) && is.character(node$inputs$ckpt_name)) {
      field <- info[[node$class_type]]$input$required$ckpt_name
      options <- if (length(field) && is.list(field[[1L]])) field[[1L]] else if(length(field)>=2L && is.list(field[[2L]])) field[[2L]]$options
      if (!is.null(options) && !node$inputs$ckpt_name %in% unlist(options,use.names=FALSE))
        return(list(ready=FALSE,reason=paste("Instale o checkpoint no ComfyUI:",node$inputs$ckpt_name)))
    }
    list(ready=TRUE)
  },error=function(e)list(ready=FALSE,reason=paste("Verifique o ComfyUI local e o workflow configurado.",conditionMessage(e))))
}

#' @rdname gen_model3d_submit
#' @export
gen_model3d_poll <- function(receipt,timeout=30) {
  path <- paste0(.gen_comfy_base(),"/history/",utils::URLencode(receipt$id,reserved=TRUE))
  history <- .gen_comfy_json(httr::GET(path,httr::timeout(timeout)))[[receipt$id]]
  if (is.null(history)) return(list(state="pending",receipt=receipt))
  if (identical(history$status$status_str,"error")) return(list(state="failed",receipt=receipt))
  outputs <- history$outputs[[receipt$output]]
  find_file <- function(x) {
    if (is.character(x) && length(x)==1L && grepl("[.]glb$",x,ignore.case=TRUE))
      return(list(filename=basename(x),subfolder=if(dirname(x)==".") "" else dirname(x),type="output"))
    if (!is.list(x)) return(NULL)
    if (.gen_scalar(x$filename) && grepl("[.]glb$",x$filename,ignore.case=TRUE))
      return(list(filename=x$filename,subfolder=x$subfolder %||% "",type="output"))
    for (item in x) { hit <- find_file(item); if (!is.null(hit)) return(hit) }
    NULL
  }
  file <- find_file(outputs)
  if (is.null(file)) return(list(state=if(isTRUE(history$status$completed)) "failed" else "pending",receipt=receipt))
  receipt$file <- file
  list(state="ready",receipt=receipt)
}

#' @rdname gen_model3d_submit
#' @export
gen_model3d_collect <- function(receipt,directory,timeout=60) {
  stopifnot(dir.exists(directory),is.list(receipt$file))
  p <- file.path(directory,"model.glb")
  response <- httr::GET(paste0(.gen_comfy_base(),"/view"),query=receipt$file,httr::timeout(timeout),httr::write_disk(p,overwrite=TRUE))
  httr::stop_for_status(response)
  p
}
