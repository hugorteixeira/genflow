#' Reconstruct a textured GLB with local TRELLIS.2 GGUF models and Vulkan
#'
#' Uses the trellis.cpp CLI directly. The default installation is under
#' $XDG_DATA_HOME/genflow/trellis.cpp (normally ~/.local/share/genflow/trellis.cpp)
#' with bin/trellis-cli and models/q4. GENFLOW_TRELLIS_BIN and
#' GENFLOW_TRELLIS_MODELS override these paths. A trellis-cli on PATH is
#' also supported. Multiple views require trellis-cli with --view.
#' @param image Local frontal reference image.
#' @param views Named extra local paths (left, back, right).
#' @param resolution Geometry grid size, 512 or 1024.
#' @param label Optional output filename label.
#' @param directory Existing directory for the GLB and its inference log.
#' @param timeout Maximum inference time in seconds.
#' @return A standard generation result. On success response_value is the local
#'   path of a textured GLB. log_path identifies the process log when available.
#' @export
gen_model3d_local <- function(image, directory, timeout=600, views=NULL, resolution=512L,label=NULL) {
  model <- "TRELLIS.2-4B"
  result <- function(status, ...) list(status_api=status, inference_status=status,
    service="local-native", model=model, ...)
  fail <- function(code, stage, outcome, reason=NULL, log_path=NULL) result("ERROR",
    error=gen_diagnostic(code, stage=stage, outcome=outcome,
      params=if (!is.null(reason)) list(reason=reason)), log_path=log_path)

  if (!.gen_scalar(image) || !utils::file_test("-f",image) || file.access(image,4L)!=0L)
    return(fail("model3d_native_input","validation","not_started"))
  .gen_3d_profile("local-native",model,resolution)
  views <- .gen_3d_views(image,views,4L)
  stopifnot(.gen_scalar(directory), dir.exists(directory), length(timeout)==1L,
    is.numeric(timeout), is.finite(timeout), timeout>0)
  runtime <- tryCatch(.gen_3d_native_runtime(length(views)>1L,resolution),error=identity)
  if (inherits(runtime,"error")) return(result("ERROR",error=gen_diagnostic(runtime)))

  directory <- normalizePath(directory)
  output <- if (is.null(label)) tempfile("trellis-",tmpdir=directory,fileext=".glb") else
    .genflow_artifact_path(directory,label,"local-native",model,"glb")
  log <- sub("[.]glb$",".log",output)
  # trellis.cpp also writes a PLY and a texture atlas next to its output.
  scratch <- tempfile("trellis-work-",tmpdir=directory)
  if (!dir.create(scratch,mode="0700")) stop("Não foi possível criar a pasta da reconstrução.",call.=FALSE)
  on.exit(unlink(scratch,recursive=TRUE),add=TRUE)
  staged <- file.path(scratch,"model.glb")
  input <- c("--image",normalizePath(image))
  if (length(views)>1L) {
    azimuth <- c(front=0,left=270,back=180,right=90)
    input <- unlist(lapply(names(views),function(side)
      c("--view",paste0(normalizePath(views[[side]]),":",azimuth[[side]],":0"))),use.names=FALSE)
  }
  args <- c(input,"--output",staged,"--models",runtime$models,
    "--backend","Vulkan","--require-gpu","--res",as.character(resolution),"--webp","off")
  command <- tryCatch(processx::run(runtime$binary,args,wd=scratch,stdout=log,stderr="2>&1",
    timeout=timeout,cleanup_tree=TRUE,error_on_status=FALSE),error=identity)
  if (inherits(command,"error") || isTRUE(command$timeout) || command$status!=0L) {
    reason <- if (inherits(command,"system_command_timeout_error") || isTRUE(command$timeout)) {
      sprintf("O limite de %g segundos foi atingido.", timeout)
    } else if (inherits(command,"error")) conditionMessage(command) else {
      lines <- if (file.exists(log)) readLines(log,warn=FALSE) else character()
      important <- grep("error|fail|out of |allocat|cannot|fatal",lines,value=TRUE,ignore.case=TRUE)
      paste(c(sprintf("Código de saída %d.",command$status),utils::tail(if(length(important)) important else lines,2L)),collapse=" ")
    }
    return(fail("model3d_native_inference","inference","failed",substr(reason,1L,600L),log))
  }
  bytes <- file.size(staged)
  if (is.na(bytes) || bytes<24 || bytes>.Machine$integer.max)
    return(fail("model3d_native_output","collect","failed",log_path=log))
  stream <- file(staged,"rb")
  header <- tryCatch(list(magic=readBin(stream,"raw",4L),
    words=readBin(stream,"integer",2L,size=4L,endian="little")), finally=close(stream))
  if (!identical(header$magic,charToRaw("glTF")) || !identical(header$words,c(2L,as.integer(bytes))))
    return(fail("model3d_native_output","collect","failed",log_path=log))
  if (!file.rename(staged,output)) stop("Não foi possível salvar o GLB gerado.",call.=FALSE)
  result("SUCCESS",response_value=output,log_path=log)
}
# Locate the actual native runtime for both readiness checks and inference.
.gen_3d_native_runtime <- function(multiview,resolution) {
  unavailable <- function(reason) .gen_stop("model3d_native_setup",params=list(reason=reason),stage="validation",outcome="not_started")
  root <- file.path(Sys.getenv("XDG_DATA_HOME",path.expand("~/.local/share")),"genflow","trellis.cpp")
  default <- file.path(root,"bin","trellis-cli")
  binary <- Sys.getenv("GENFLOW_TRELLIS_BIN",if (file.exists(default)) default else "trellis-cli")
  binary <- unname(Sys.which(path.expand(binary)))
  if (!nzchar(binary)) unavailable("um trellis-cli com suporte a Vulkan")
  if (multiview) {
    help <- tryCatch(processx::run(binary,"--help",error_on_status=FALSE,timeout=10),error=function(e) NULL)
    if (!any(grepl("--view ",c(help$stdout,help$stderr),fixed=TRUE))) unavailable("trellis-cli com suporte a --view")
  }
  models <- path.expand(Sys.getenv("GENFLOW_TRELLIS_MODELS",file.path(root,"models","q4")))
  weights <- paste0(c("birefnet","dinov3","ss_dec","ss_flow","shape_dec","shape_flow_512","tex_dec","tex_flow_512",
    if(resolution==1024L) c("shape_flow_1024","tex_flow_1024")),".gguf")
  missing <- weights[file.access(file.path(models,weights),4L)!=0L]
  if(length(missing)) unavailable(paste0("pesos GGUF em ",models," (",paste(missing,collapse=", "),")"))
  list(binary=binary,models=normalizePath(models))
}

