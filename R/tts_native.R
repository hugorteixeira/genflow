# Native TTS adapter: one CLI invocation, no server lifecycle or auto-download.
# Syntax/combination rules are also used by offline workflow validation.
.gen_tts_rules <- function(args,usable,add,providers=TRUE,bound=character()) {
  if (!providers || !usable("service")) return(invisible(NULL))
  local <- identical(args$service,"local-native")
  rule <- function(key,code="tts_native_parameter") add(key,gen_error_message(code),code)
  reference <- "reference_audio" %in% bound || usable("reference_audio") && !is.null(args$reference_audio)
  if (local && .gen_is_mimi(args$model)) {
    if ("reference_audio" %in% bound || (reference && !.gen_scalar(args$reference_audio)) ||
        (reference && basename(args$reference_audio) != .mimi$sample))
      rule("reference_audio", "tts_mimi_fixed")
    if (usable("text") && .gen_mimi_direction(args$text)) rule("text", "tts_mimi_fixed")
    reference <- TRUE
  }
  if (!local) return(invisible(NULL))
  if (reference && usable("reference_consent") && !isTRUE(args$reference_consent)) rule("reference_consent","tts_reference_consent")
  if (identical(args$spoken_disclaimer,FALSE) && usable("marking_responsibility") && !isTRUE(args$marking_responsibility)) rule("marking_responsibility","tts_marking_required")
  if (usable("text")) {
    text <- args$text
    if (usable("add") && !is.null(args$add) && nzchar(args$add)) text <- paste(text,args$add)
    if (usable("model") && .gen_is_drama3(args$model)) {
      # Remove legal speaker tokens before looking for malformed or reserved ones.
      body <- gsub("<[|]speaker:([0-9]|1[0-5])[|]>","",text)
      if (!nzchar(trimws(body)) || grepl("<[|](speaker|im_start[|]>|im_end[|]>|voice[|]>|text[|]>|interleave[|]>|semantic:)",body))
        rule("text","tts_drama3_text")
    }
    if (nchar(text,type="chars")>4096L) add("text",gen_error_message("too_long",list(limit=4096,unit="characters")),"too_long")
    else if (usable("instructions") && nchar(.tts_native_text(text,args$instructions),type="chars")>4096L)
      add("instructions",gen_error_message("too_long",list(limit=4096,unit="characters")),"too_long")
  }
  invisible(NULL)
}

# Voice design is model syntax, not spoken text or a CLI option.
.tts_native_text <- function(text,instructions=NULL) {
  description <- trimws(instructions %||% "")
  if (nzchar(description)) paste0("(",description,") ",text) else text
}

.tts_native_budget <- function(seconds) {
  deadline <- Sys.time()+seconds
  function() {
    remaining <- as.numeric(difftime(deadline,Sys.time(),units="secs"))
    if (!is.finite(remaining) || remaining<=0) .gen_stop("tts_native_timeout",stage="inference",outcome="failed")
    remaining
  }
}

# processx owns the process tree on timeout and interruption; no shell parsing.
.tts_native_process <- function(command,args,budget,environment=NULL,wd=NULL) {
  result <- tryCatch(processx::run(command,args,timeout=budget(),error_on_status=FALSE,
    cleanup_tree=TRUE,env=environment,wd=wd),error=function(e) {
      if (inherits(e,"genflow_error")) stop(e)
      if (inherits(e,"system_command_timeout_error")) .gen_stop("tts_native_timeout",stage="inference",outcome="failed")
      .gen_stop("tts_native_failed",stage="inference")
    })
  if (isTRUE(result$timeout)) .gen_stop("tts_native_timeout",stage="inference",outcome="failed")
  result
}

.tts_native_setting <- function(value,field,config,default="") {
  .stt_argument_or_local_setting(value,field,toupper(paste0("GENFLOW_",field)),default,config)
}

.tts_local_native <- function(text,model,reference_audio,format,speed,timeout,
                              executable,native_device,threads,seed,steps,
                              reference_consent,reference_identity,spoken_disclaimer,marking_responsibility,model_options=list(),instructions=NULL) {
  budget <- .tts_native_budget(timeout)
  .gen_sound_tools()
  config <- .genflow_read_local_config()
  if (is.null(model) || identical(model,"auto")) model <- .tts_native_setting(NULL,"tts_native_model",config)
  path <- .tts_native_model_path(model)
  if (.gen_is_mimi(model) || .gen_is_mimi(path)) {
    if (!isTRUE(reference_consent))
      .gen_stop("tts_reference_consent", path = "/args/reference_consent", stage = "preflight")
    if (.gen_mimi_direction(text) || nzchar(instructions %||% "") ||
        (seed %||% .mimi$seed) != .mimi$seed || (steps %||% .mimi$steps) != .mimi$steps ||
        (model_options$cfg %||% .mimi$cfg) != .mimi$cfg)
      .gen_stop("tts_mimi_fixed", path = "/args/model", stage = "preflight")
    reference_audio <- .gen_mimi_reference(path, reference_audio)
    if (is.null(executable) || identical(executable, "")) executable <- .gen_mimi_engine()
    seed <- .mimi$seed
    steps <- .mimi$steps
    model_options$cfg <- .mimi$cfg
    reference_identity <- "real_person"
  }
  device <- .tts_native_setting(native_device,"tts_native_device",config,"auto")
  if (!device %in% c("auto","cpu","vulkan","cuda","metal")) .gen_stop("tts_device_invalid",path="/args/native_device",stage="preflight")
  if (.gen_drama3_gguf(path)) {
    return(.tts_drama3(text,path,format,budget,executable,device,threads,seed,model_options))
  }
  executable <- .tts_native_executable(executable,config)
  work <- tempfile("genflow-tts-"); dir.create(work,mode="0700")
  on.exit(unlink(work,recursive=TRUE),add=TRUE)
  reference <- NULL
  if (!is.null(reference_audio)) {
    ref <- path.expand(reference_audio)
    tryCatch(.gen_sound_inspect(ref,budget),error=function(e) {
      budget()
      if (identical(e$diagnostic$code,"tts_native_timeout")) stop(e)
      .gen_stop("tts_reference_invalid",path="/args/reference_audio",stage="preflight")
    })
    reference <- file.path(work,"reference.wav")
    decoded <- .tts_native_process("ffmpeg",c("-v","error","-xerror","-threads","1","-i",normalizePath(ref,mustWork=TRUE),
      "-map","0:a:0","-ac","1","-ar","16000","-c:a","pcm_s16le",reference),budget)
    if (decoded$status!=0L || !file.exists(reference)) .gen_stop("tts_reference_invalid",path="/args/reference_audio",stage="preflight")
  }
  engine_build <- .tts_native_probe(executable,budget)
  cfg <- model_options$cfg %||% .gen_adapter_schema("voxcpm2-tts")$properties$model_options$properties$cfg$default
  output <- tempfile("genflow-native-voice-",fileext=paste0(".",format))
  keep_output <- FALSE
  candidates <- c(output,if (format %in% c("opus","aac")) paste0(tools::file_path_sans_ext(output),c(".mp4",".m4a")))
  on.exit(unlink(if (keep_output) setdiff(candidates,output) else candidates),add=TRUE)
  args <- c("--backend","voxcpm2-tts","-m",path,"--threads",as.character(threads %||% 4L),
    "--seed",as.character(seed %||% 0L),"--tts-steps",as.character(steps %||% 10L),
    if (device=="cpu") "--no-gpu" else if (device!="auto") c("--gpu-backend",device),
    "--speaker-identity",reference_identity,"--tts",.tts_native_text(text,instructions),"--tts-output",output)
  if (!is.null(reference)) args <- c(args,"--voice",reference,"--i-have-rights")
  if (!spoken_disclaimer) args <- c(args,"--no-spoken-disclaimer","--accept-marking-responsibility")
  # Older VoxCPM2 CLI adapters ignore --tts-steps and --tts-cfg-scale.
  # Send validated controls through their initialization environment as well,
  # without letting unrelated inherited settings override this request.
  environment <- Sys.getenv()
  environment <- environment[setdiff(names(environment),"CRISPASR_VOXCPM2_MAX_LEN")]
  environment["CRISPASR_VOXCPM2_CFG_VALUE"] <- as.character(cfg)
  environment["CRISPASR_VOXCPM2_INFERENCE_STEPS"] <- as.character(steps %||% 10L)
  generated <- .tts_native_process(executable,args,budget,environment)
  log <- paste(generated$stdout,generated$stderr)
  fail <- function(code,stage="output_validation",path=NULL) {
    diagnostic <- gen_diagnostic(code,stage=stage,path=path,outcome="failed")
    # Retain a bounded, redacted engine diagnostic, never the prompt in the UI.
    diagnostic <- .gen_log_diagnostic(diagnostic,simpleError(substr(log,max(1L,nchar(log)-1999L),nchar(log))))
    .gen_stop(diagnostic)
  }
  if (generated$status!=0L) fail("tts_native_failed",stage="inference")
  if (!is.null(reference)) {
    lines <- trimws(strsplit(generated$stderr,"\n",fixed=TRUE)[[1L]])
    loaded <- any(startsWith(lines,paste0("crispasr[voxcpm2-tts]: loaded reference audio '",reference,"' (")))
    fallback <- any(startsWith(lines,"crispasr[voxcpm2-tts]: failed to load reference audio"))
    if (!loaded || fallback) fail("tts_reference_ignored",path="/args/reference_audio")
  }
  # CrispASR may remux Opus/AAC into MP4 to retain content credentials.
  # Resolve only known siblings, then inspect bytes and codec; never trust logs
  # claiming that the originally requested path was written.
  available <- candidates[file.exists(candidates) & !dir.exists(candidates)]
  if (length(available)!=1L) fail("tts_native_audio_invalid")
  output <- available[[1L]]
  metadata <- tryCatch(.gen_sound_inspect(output,budget),error=function(e) {
    budget()
    if (identical(e$diagnostic$code,"tts_native_timeout")) stop(e)
    fail("tts_native_audio_invalid")
  })
  remux <- format %in% c("opus","aac") && identical(metadata$format,"m4a") && identical(metadata$codec,format)
  if (!identical(metadata$format,format) && !remux) fail("tts_native_audio_invalid")
  result <- .tts_tag_audio_path(output,metadata$mime,metadata$format)
  attr(result,"tts_native") <- list(engine="crispasr",backend="voxcpm2-tts",executable=executable,build=engine_build,model=path,
    device_requested=device,device=.stt_crispasr_runtime_device(log,device),
    threads=threads %||% 4L,seed=seed %||% 0L,steps=steps %||% 10L,
    reference_used=!is.null(reference),cfg=cfg,
    text_segments=sum(startsWith(trimws(strsplit(log,"\n",fixed=TRUE)[[1L]]),"voxcpm2: tokenized '")),audio=metadata)
  keep_output <- TRUE
  result
}

.tts_native_model_path <- function(model) {
  if (.gen_is_mimi(model) && identical(basename(model), model)) {
    model <- .gen_mimi_path()
    if (!nzchar(model)) .gen_stop("tts_mimi_incomplete", path = "/args/model", stage = "preflight")
  }
  path <- path.expand(model)
  if (identical(model,basename(model))) path <- tryCatch(.genflow_crispasr_managed_model(model),error=function(e) "")
  if (!nzchar(path) || !(identical(.gen_native_architecture(path),"voxcpm2") || .gen_drama3_gguf(path)))
    .gen_stop("tts_model_invalid",path="/args/model",stage="preflight")
  path <- normalizePath(path,mustWork=TRUE)
  path
}

.tts_native_executable <- function(executable,config) {
  executable <- .tts_native_setting(executable,"tts_native_executable",config)
  if (!nzchar(executable)) executable <- config$stt_native_crispasr_executable %||% ""
  executable <- .genflow_resolve_executable(executable,if (!nzchar(executable)) "crispasr" else character())
  if (!nzchar(executable) || file.access(executable,1L)!=0L) .gen_stop("tts_engine_missing",path="/args/executable",stage="preflight")
  executable
}

.tts_native_probe <- function(executable,budget) {
  capabilities <- .tts_native_process(executable,"--list-backends-json",budget)
  backends <- if (capabilities$status==0L) tryCatch(jsonlite::fromJSON(capabilities$stdout,simplifyVector=FALSE)$backends,error=function(e) NULL) else NULL
  supported <- any(vapply(backends,function(b) is.list(b) && identical(b$name,"voxcpm2-tts") && all(c("tts","voice-cloning") %in% unlist(b$caps)),logical(1)))
  if (!supported) .gen_stop("tts_engine_unsupported",path="/args/executable",stage="preflight")
  build <- .tts_native_process(executable,"--version",budget)
  lines <- strsplit(paste(build$stdout,build$stderr),"\n",fixed=TRUE)[[1L]]
  paste(trimws(lines[grepl("version\\s*:|git sha\\s*:",lines,perl=TRUE)]),collapse="; ")
}

.genflow_native_tts_diagnostics <- function(config,timeout) {
  if (!nzchar(config$tts_native_model)) return(.genflow_diagnostic_row("Native TTS","info","No default TTS model configured; pass model explicitly or set tts_native_model."))
  tryCatch({
    model <- .tts_native_model_path(config$tts_native_model)
    if (.gen_drama3_gguf(model)) {
      engine <- .tts_drama3_engine(NULL,.tts_native_budget(timeout))
      return(.genflow_diagnostic_row("Native TTS","ok",paste("Drama 3:",model,"|",engine$executable,"|",engine$build)))
    }
    executable <- .tts_native_executable(NULL,config)
    build <- .tts_native_probe(executable,.tts_native_budget(timeout))
    .genflow_diagnostic_row("Native TTS","ok",paste("VoxCPM2:",model,"|",executable,"|",build))
  },error=function(e) .genflow_diagnostic_row("Native TTS","error",gen_error_summary(gen_diagnostic(e))))
}
