# Drama 3 packages for audio.cpp embed the codec and tokenizer. Keep every
# speaker in one invocation so that chunks share their acoustic history.
.tts_drama3_engine <- function(executable,budget) {
  bin <- .genflow_resolve_executable(executable %||% Sys.getenv("GENFLOW_AUDIOCPP_BIN","audiocpp_cli"))
  fail <- function() .gen_stop("tts_drama3_engine",path="/args/executable",stage="preflight")
  if (!nzchar(bin)) fail()
  probe <- .tts_native_process(bin,"--version",budget)
  lines <- strsplit(paste(probe$stdout,probe$stderr,sep="\n"),"\n",fixed=TRUE)[[1L]]
  version <- grep("^audio[.]cpp ",lines,value=TRUE)
  if (probe$status!=0L || !length(version)) fail()
  list(executable=bin,build=version[[1L]])
}

.tts_drama3 <- function(text,path,format,budget,executable,device,threads,seed,model_options) {
  engine <- .tts_drama3_engine(executable,budget)
  schema <- .gen_adapter_schema("fish_drama3")$properties$model_options
  # Never forward arbitrary CLI keys (e.g. file paths) from a provider profile.
  opts <- lapply(schema$properties,function(x) x$default)
  for (k in intersect(names(opts),names(model_options))) opts[[k]] <- model_options[[k]]
  request <- c("text_chunk_size","temperature","top_k","top_p")
  numeric_arg <- function(x) format(x,scientific=FALSE,trim=TRUE,decimal.mark=".")
  work <- tempfile("genflow-drama3-")
  dir.create(work,mode="0700")
  wav <- tempfile("genflow-drama3-",fileext=".wav")
  output <- NULL
  keep <- FALSE
  on.exit({
    unlink(work,recursive=TRUE)
    if (!keep || !identical(output,wav)) unlink(wav)
    if (!keep && !is.null(output)) unlink(output)
  },add=TRUE)
  args <- c("--task","tts","--family","fish_drama3","--mode","offline",
    "--model",path,"--backend",if (device=="auto") "best" else device,
    "--threads",as.character(threads %||% 4L),if (!is.null(seed)) c("--seed",as.character(seed)),
    "--session-option",paste0("fish_drama3.cpu_expert_layers=",numeric_arg(opts$cpu_expert_layers)),
    "--session-option",paste0("fish_drama3.context_length=",numeric_arg(opts$context_length)),
    "--max-tokens",numeric_arg(opts$max_tokens),
    unlist(lapply(request,function(k) c("--request-option",paste0(k,"=",numeric_arg(opts[[k]])))),use.names=FALSE),
    "--text",text,"--out",wav)
  generated <- .tts_native_process(engine$executable,args,budget,wd=work)
  if (generated$status!=0L) {
    diagnostic <- gen_diagnostic("tts_native_failed",stage="inference",outcome="failed")
    msg <- gsub(text,"[texto]",generated$stderr,fixed=TRUE)
    .gen_stop(.gen_log_diagnostic(diagnostic,simpleError(substr(msg,max(1L,nchar(msg)-1499L),nchar(msg)))))
  }
  if (!file.exists(wav) || !identical(.gen_audio_magic_format(wav),"wav"))
    .gen_stop("tts_native_audio_invalid",stage="output_validation",outcome="failed")
  output <- .gen_native_sound_encode(wav,format,budget)
  metadata <- .gen_sound_inspect(output,budget)
  if (!identical(metadata$format,format))
    .gen_stop("tts_native_audio_invalid",stage="output_validation",outcome="failed")
  result <- .tts_tag_audio_path(output,metadata$mime,metadata$format)
  limited <- grepl("generation budget reached",generated$stderr,fixed=TRUE)
  attr(result,"tts_native") <- list(engine="audio.cpp",backend="fish_drama3",
    executable=engine$executable,build=engine$build,model=path,
    device_requested=device,device=device,threads=threads %||% 4L,seed=seed,
    reference_used=FALSE,model_options=opts,reached_limit=limited,audio=metadata)
  keep <- TRUE
  result
}
