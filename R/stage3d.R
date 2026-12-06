#' Portable model and staging documents
#'
#' Positions and sizes use metres, Y is up, rotations use XYZ Euler degrees.
#' Time is measured in milliseconds from the start of one shot.
#' @param kind Document type.
#' @param document Parsed JSON document.
#' @return The JSON Schema or a validation report with field diagnostics.
#' @export
gen_3d_schema <- function(kind=c("stage","geometry")) {
  if (match.arg(kind)=="stage") gen_block_contracts("stage3d.edit")$arguments$properties$document else
    gen_block_contracts("model3d.generate")$arguments$properties$geometry
}

#' @rdname gen_3d_schema
#' @export
gen_validate_3d <- function(document,kind=c("stage","geometry")) {
  kind <- match.arg(kind)
  report <- gen_validate_schema(document,gen_3d_schema(kind))
  if (!report$valid) return(report)
  errors <- list()
  fail <- function(path,reason) errors[[length(errors)+1L]] <<- .gen_issue("invalid_storyboard",path,params=list(reason=reason))
  ids <- function(xs,key,path) {
    values <- vapply(xs,`[[`,character(1),key)
    i <- anyDuplicated(values)
    if (i) fail(paste0(path,"/",i-1L,"/",key),"Identificador repetido.")
    values
  }
  if (kind=="geometry") {
    if (all(vapply(document$parts,function(p) p$shape=="group",logical(1))))
      fail("/parts","Inclua pelo menos uma geometria visível.")
    names <- ids(document$parts,"id","/parts")
    for (i in seq_along(document$parts)) {
      parent <- document$parts[[i]]$parent
      if (!is.null(parent) && !parent %in% names[seq_len(i-1L)])
        fail(paste0("/parts/",i-1L,"/parent"),"Declare o pai antes da peça.")
    }
  } else {
    if (document$width%%2L || document$height%%2L) fail("/width","Use dimensões pares para o vídeo.")
    if ((document$frame_ms %||% 0)>document$duration_ms) fail("/frame_ms","O quadro deve estar dentro do plano.")
    track <- function(keys,path,camera=FALSE) {
      times <- vapply(keys,`[[`,numeric(1),"time_ms")
      if (times[1L]!=0 || is.unsorted(times,strictly=TRUE) || max(times)>document$duration_ms)
        fail(path,"Inicie em zero e use instantes crescentes dentro do plano.")
      for (i in seq_along(keys)) {
        k <- keys[[i]]
        if (camera && sum((unlist(k$position_m)-unlist(k$target_m))^2)<1e-10)
          fail(paste0(path,"/",i-1L,"/target_m"),"A mira e a posição da câmera devem ser diferentes.")
        for (field in c("joints","morphs")) ids(k[[field]],"name",paste0(path,"/",i-1L,"/",field))
      }
    }
    ids(document$instances,"id","/instances")
    track(document$camera,"/camera",TRUE)
    for (i in seq_along(document$instances)) {
      item <- document$instances[[i]]
      if (item$model=="direction") fail(paste0("/instances/",i-1L,"/model"),"direction é a entrada do documento.")
      track(item$keyframes,paste0("/instances/",i-1L,"/keyframes"))
    }
  }
  list(valid=!length(errors),errors=errors)
}

.gen_3d_args <- function(block,args) {
  stage <- block=="stage3d.edit"
  field <- if (stage) "document" else "geometry"
  errors <- if (is.null(args[[field]])) list() else gen_validate_3d(args[[field]],if(stage)"stage" else "geometry")$errors
  errors <- lapply(errors,function(e){e$path <- paste0("/args/",field,e$path);e})
  if (!stage) {
    fields <- intersect(names(args),c("service","model","view_assets","resolution","rigging","timeout_api"))
    err <- function(key,reason) .gen_issue("invalid_storyboard",paste0("/args/",key),params=list(reason=reason))
    if (length(fields) && !identical(args$mode,"image"))
      errors <- c(errors,list(err(fields[[1]],"Estes ajustes se aplicam à reconstrução de imagens.")))
    if (identical(args$mode,"image")) {
      check <- tryCatch(.gen_3d_profile(args$service %||% "local-native",args$model,args$resolution,args$rigging %||% FALSE),error=identity)
      if (inherits(check,"error")) errors <- c(errors,list(err("model",conditionMessage(check))))
      else if (length(args$view_assets)+1L>check$max_views) errors <- c(errors,list(err("view_assets","O modelo aceita somente a vista frontal.")))
    }
  }
  if (stage && length(args$models)) {
    slots <- vapply(args$models,`[[`,character(1),"slot")
    if (anyDuplicated(slots) || "direction" %in% slots) errors <- c(errors,list(.gen_issue("invalid_storyboard","/args/models",params=list(reason="Use entradas de modelos distintas."))))
  }
  errors
}
