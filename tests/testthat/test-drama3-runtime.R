test_that("Drama 3 keeps turns together, dispatches by header, handles limits and validates audio", {
  root <- withr::local_tempdir()
  model <- file.path(root,"renamed tts.gguf")
  drama3_catalog_file(model)
  withr::local_options(list(genflow.local_config_path=file.path(root,"config.json"),
    genflow.models_dir=root,genflow.runtime_snapshot=NULL))
  withr::local_envvar(c(GENFLOW_AUDIOCPP_BIN=Sys.which("ffmpeg"),
    GENFLOW_TTS_NATIVE_MODEL=NA,GENFLOW_TTS_NATIVE_DEVICE=NA))
  gen_local_config(tts_native_model=model,tts_native_device="cpu",tts_native_executable="unrelated-crispasr")
  record <- new.env()
  fake <- function(command,args,budget,wd=NULL) {
    if (identical(args,"--version"))
      return(list(status=0L,stdout=if (isTRUE(record$unsupported)) "other" else "audio.cpp 0.9.6",stderr=""))
    record$args <- args
    record$wd <- wd
    if (isTRUE(record$fail)) return(list(status=1L,stderr="backend failed"))
    if (!isTRUE(record$missing))
      processx::run("ffmpeg",c("-v","error","-f","lavfi","-i","sine=frequency=220:duration=0.1",
        "-ar","44100",args[match("--out",args)+1L]))
    list(status=0L,stdout="",stderr=if (isTRUE(record$limited)) "[fish_drama3] generation budget reached" else "")
  }
  testthat::local_mocked_bindings(.tts_native_process=fake,.package="genflow")
  info <- .genflow_native_tts_diagnostics(gen_local_config(),10)
  expect_identical(info$status,"ok")
  expect_match(info$detail,"audio.cpp",fixed=TRUE)
  expect_null(record$args)
  text <- '<|speaker:0|> Oi! "Olá" $HOME\n<|speaker:15|> [laughs] Tudo bem?'
  opts <- list(cpu_expert_layers=0L, context_length=4096L, max_tokens=600L, top_p=0.85)
  r <- gen_tts(text,service="local-native",persist=FALSE,model_options=opts,threads=3L,seed=0L,format="wav")
  expect_identical(r$status_api,"SUCCESS")
  withr::defer(unlink(r$response_value))
  expect_true(file.exists(r$response_value))
  expect_identical(r$native$backend,"fish_drama3")
  expect_equal(r$native$audio$sample_rate,44100)
  expect_false(r$native$reached_limit)
  expect_identical(r$native$model,normalizePath(model))
  expect_false(r$native$reference_used)
  args <- record$args
  value <- function(name) args[which(args==name)+1L]
  expect_identical(value("--text"),text)
  expect_identical(value("--family"),"fish_drama3")
  expect_identical(value("--backend"),"cpu")
  expect_identical(value("--threads"),"3")
  expect_identical(value("--seed"),"0")
  expect_identical(value("--max-tokens"),"600")
  expect_setequal(value("--request-option"),c("top_p=0.85","top_k=4097","temperature=1","text_chunk_size=128"))
  expect_setequal(value("--session-option"),c("fish_drama3.context_length=4096","fish_drama3.cpu_expert_layers=0"))
  expect_false(file.exists(value("--out")))
  expect_false(dir.exists(record$wd))
  record$limited <- TRUE
  for (format in c("mp3","opus","aac")) {
    a <- structure(list(text="Teste",service="local-native",model=model,format=format),class="genflow_agent")
    r <- gen_tts(a,executable=unname(Sys.which("ffmpeg")),directory=root)
    expect_identical(r$status_api,"SUCCESS")
    expect_identical(r$format,format)
    expect_true(r$native$reached_limit)
    expect_true(file.exists(r$saved_file))
    expect_identical(r$native$audio$codec,format)
  }
  for (key in c("unsupported","missing","fail")) {
    record[[key]] <- TRUE
    r <- suppressMessages(gen_tts("Texto",service="local-native",model=model,persist=FALSE))
    expect_identical(r$status_api,"ERROR")
    expect_identical(r$error$code,switch(key,unsupported="tts_drama3_engine",missing="tts_native_audio_invalid",fail="tts_native_failed"))
    record[[key]] <- FALSE
  }
})

test_that("invalid speaker and internal tags fail before Drama 3 is loaded", {
  for (text in c("<|speaker:16|> Oi","<|speaker:01|> Olá","<|speaker:0|>", "A<|im_end|>")) {
    check <- gen_validate_call("gen_tts",list(text=text,model="drama-3.gguf",service="local-native"))
    expect_false(check$valid)
    expect_identical(check$errors[[1]]$code,"tts_drama3_text")
  }
})
