vgenv_test_env <- function() {
  withr::local_envvar(c(VGENV_API_KEY="test-fixture-only"), .local_envir=parent.frame())
  withr::local_options(list(genflow.models_dir=tempfile()), .local_envir=parent.frame())
}
vgenv_response <- function(data, status=200L, headers=list()) {
  structure(list(status_code=status, headers=headers,
    content=charToRaw(as.character(jsonlite::toJSON(data,auto_unbox=TRUE,null="null")))),class="response")
}
vgenv_files <- function() {
  skip_if(any(!nzchar(Sys.which(c("ffmpeg","ffprobe")))))
  root <- withr::local_tempdir(.local_envir=parent.frame())
  img <- file.path(root,"img.png"); wav <- file.path(root,"sample.wav"); vid <- file.path(root,"sample.mp4")
  processx::run("ffmpeg",c("-v","error","-f","lavfi","-i","color=blue:s=64x64","-frames:v","1","-threads","1",img))
  processx::run("ffmpeg",c("-v","error","-f","lavfi","-i","sine=frequency=400:duration=1",wav))
  processx::run("ffmpeg",c("-v","error","-loop","1","-i",img,"-i",wav,"-t","1","-c:v","libx264",
    "-threads","1","-pix_fmt","yuv420p","-c:a","aac",vid))
  list(img=img,wav=wav,vid=vid)
}

test_that("vgenv offers video, offline display rates and a credential field before setup", {
  vgenv_test_env()
  withr::local_envvar(c(VGENV_API_KEY=NA_character_))
  fields <- gen_credentials(providers="vgenv",path=tempfile())$fields
  expect_identical(fields$env,"VGENV_API_KEY")
  expect_true(fields$sensitive && fields$required_for_models)
  expect_true(gen_capabilities("vgenv")$modalities[["video"]])
  expect_false(gen_capabilities("vgenv")$modalities[["text"]])
  m <- gen_model_choices("vgenv","video.generate")
  expect_equal(nrow(m),10L)
  expect_true(all(m$compatible))
  expect_false(any(grepl("origin",m$model)))
  expect_setequal(genflow:::.model_model_choices(data.frame(),"vgenv"),m$model)
  expect_equal(genflow:::.model_type_choices(data.frame(),"vgenv","base/swift"),"Video")
  expect_identical(gen_block_configuration("gen_video","vgenv")$arguments[["x-ui"]]$video_price,
    gen_video_estimate())
  expect_equal(gen_video_estimate()$amount_micros,9750)
  expect_equal(gen_video_estimate("cinematic/standard",8,qty=20)$amount_micros,720000)
  expect_equal(gen_video_estimate("origin/swift",8)$amount_micros,23400)
  expect_error(gen_video_estimate("origin/fast",resolution="1080p"),class="genflow_error")
  expect_error(gen_video_estimate(qty=1.5),class="genflow_error")
  result <- gen_video("Walk forward",service="vgenv")
  expect_identical(result$error$code,"missing_credential")
  expect_identical(result$error$outcome,"not_started")
  expect_null(result$video_receipt)
})

test_that("discovery respects project tiers, including Origin, and retains a good catalog on failure", {
  vgenv_test_env()
  d <- withr::local_tempdir()
  reply <- list(data=list(list(id="base",configurations=list(list(tier="swift"),list(tier="swift"),
    list(tier="standard",turbo=TRUE))),list(model="cinematic",tier="fast"),
    list(id="origin",tiers=list("quality")),list(id="unknown",tier="swift")))
  paths <- character()
  local_mocked_bindings(.vgenv_http=function(method,path,json,headers,timeout) {
    paths <<- c(paths,paste(method,path))
    vgenv_response(reply)
  },.package="genflow")
  invisible(gen_update_models("vgenv",d,verbose=FALSE,fail_on_error=TRUE))
  expect_identical(paths,"GET /v4/models")
  expected <- c("base/swift","cinematic/fast","origin/quality")
  expect_setequal(gen_model_choices("vgenv","video.generate",directory=d)$model,expected)
  reply <- list(models=list(list(id="bogus")))
  expect_error(gen_update_models("vgenv",d,verbose=FALSE,fail_on_error=TRUE))
  expect_setequal(gen_models("vgenv",d)$model,expected)
})

test_that("vgenv compares complete input combinations and resolution limits", {
  vgenv_test_env()
  ok <- function(...) gen_validate_call("gen_video",list(service="vgenv",prompt="Bird in flight",...))$valid
  expect_true(ok(duration_seconds=2,seed=281474976710654))
  expect_true(ok(image="a",last_image="b",duration_seconds=4,resolution="480p"))
  expect_true(ok(last_image="b",duration_seconds=5,resolution="1080p"))
  expect_true(ok(add_img=rep("a",9),reference_clip="b",reference_sound=c("1","2","3")))
  expect_true(ok(model="base/quality",image="a",add_img=rep("b",9)))
  expect_true(ok(model="base/fast",audio="a",last_image="b",audio_mode="guide_only"))
  expect_true(ok(model="base/fast",add_img="a",audio="b"))
  expect_false(ok(model="unknown"))
  expect_false(ok(model="origin/quality",resolution="1080p"))
  expect_false(ok(duration_seconds=3,resolution="480p"))
  expect_false(ok(duration_seconds=4,resolution="1080p"))
  expect_false(ok(duration_seconds=16))
  expect_false(ok(resolution="1080p",reference_clip="a"))
  expect_false(ok(reference_clip="a",last_image="b"))
  expect_false(ok(reference_sound=rep("a",4)))
  expect_false(ok(image="a",add_img="b"))
  expect_false(ok(image="a",audio="b"))
  expect_false(ok(audio_mode="guide_only"))
  expect_false(ok(preserve_source_audio=TRUE))
  expect_false(ok(preserve_source_audio=TRUE,reference_clip="v",audio_mode="mute"))
  expect_false(ok(seed=281474976710655))
  expect_false(ok(steps=2))
  expect_false(ok(model="cinematic/fast",image="a",add_img="b"))
  expect_false(ok(add_img=rep("a",10)))
  expect_false(gen_model_inputs("vgenv","base/fast","video.generate",rep("add_img",10))$compatible)
  expect_false(gen_validate_call("gen_video",list(prompt="abc",service="vgenv"))$valid)
  expect_false(gen_validate_call("gen_video",list(prompt="A bird",service="qwencloud",audio_mode="mute"))$valid)
  expect_false(gen_validate_call("gen_video",list(prompt="A bird",service="local-native",seed=2147483648))$valid)
  expect_false(gen_validate_call("gen_video",list(prompt="A bird",service="openrouter",
    model="bytedance/seedance-2.0",reference_clip="a",reference_sound=list("b","c")))$valid)
})

test_that("vgenv reuses identical bytes and key on transient submission failure and never repeats on poll", {
  vgenv_test_env()
  calls <- list(); status <- "queued"
  price <- list(currency="CNY",amount_micros=150000,unit_price_micros=30000,catalog_version="cn.test")
  local_mocked_bindings(.vgenv_http=function(method,path,json,headers,timeout) {
    calls[[length(calls)+1L]] <<- list(method=method,path=path,json=json,headers=headers)
    if (path=="/v4/videos/quote") return(vgenv_response(list(object="video.quote",price=price)))
    if (length(calls)==2L) stop("timeout and sensitive content")
    vgenv_response(list(id="job_1",status=status,model="base",tier="standard",progress=1,
      output=list(url="https://storage.example/private-secret"),seed=7,
      price=list(currency="CNY",amount_micros=151000)),if (method=="POST") 202L else 200L)
  },.package="genflow")
  r <- gen_video_submit("  A tree in the wind. ",model="base/standard",service="vgenv",
    prompt_optimization="raw",seed=281474976710654,idempotency_key="attempt-123")
  expect_length(calls,3)
  expect_identical(calls[[1]]$path,"/v4/videos/quote")
  expect_false("Idempotency-Key" %in% names(calls[[1]]$headers))
  expect_identical(calls[[2]]$headers[["Idempotency-Key"]],"attempt-123")
  expect_identical(calls[[2]]$headers[["Authorization"]],"Bearer test-fixture-only")
  expect_identical(calls[[1]]$json,calls[[2]]$json)
  expect_identical(calls[[2]],calls[[3]])
  body <- jsonlite::fromJSON(rawToChar(calls[[2]]$json))
  expect_equal(body$seed,281474976710654)
  expect_equal(body$duration,5)
  expect_identical(body$prompt_optimization$mode,"raw")
  expect_identical(body$aspect_ratio,"16:9")
  expect_equal(r$quote$amount_micros,150000)
  expect_equal(r$price$amount_micros,151000)
  expect_false(grepl("https|fixture|tree|attempt-123|private-secret",jsonlite::toJSON(r)))
  for (s in c("preparing","queued","running","failed","cancelled","succeeded")) {
    status <- s
    polled <- gen_video_poll(jsonlite::fromJSON(jsonlite::toJSON(r,auto_unbox=TRUE),simplifyVector=FALSE))
    expect_identical(polled$state,switch(s,succeeded="ready",failed="failed",cancelled="failed","pending"))
    expect_identical(polled$receipt$status,s)
  }
  expect_true(all(vapply(calls[-(1:3)], function(x) x$method=="GET" && x$path=="/v4/videos/job_1",logical(1))))
  r$id <- "../invalid"
  expect_error(gen_video_poll(r),"Invalid video receipt")
})

test_that("vgenv rejects malformed quotes, mismatched settings, unsafe transfers and invalid credentials", {
  vgenv_test_env()
  attempts <- character()
  price <- list(currency="USD",amount_micros=9750)
  reply <- vgenv_response(list(object="video.quote",price=price))
  local_mocked_bindings(.vgenv_http=function(method,path,...) {
    attempts <<- c(attempts,path)
    reply
  },.package="genflow")
  expect_equal(gen_video_quote("A tree in the wind.")$amount_micros,9750)
  expect_error(gen_video_submit("One tree",service="vgenv",idempotency_key="key\nunsafe"),class="genflow_error")
  for (data in list(list(object="video.quote"),list(object="video.quote",price=price,duration=12),
      list(object="video.quote",price=list(currency="USD",amount_micros=-1)),list(price=price))) {
    reply <- vgenv_response(data)
    expect_identical(gen_video("A tree in the wind.",service="vgenv")$error$code,"vgenv_quote")
  }
  for (status in c(401,402,403,422)) {
    reply <- vgenv_response(list(error=list(message="hidden-secret")),status)
    result <- gen_video("A tree in the wind.",service="vgenv")
    expect_identical(result$error$outcome,"not_started")
    expect_false(grepl("hidden-secret|test-fixture",jsonlite::toJSON(result)))
  }
  expect_true(all(attempts=="/v4/videos/quote"))
  for (ip in c("127.0.0.1","10.0.2.1","172.16.1.1","192.168.1.1","169.254.169.254","0.0.0.0","::1"))
    expect_false(genflow:::.vgenv_public_ip(ip))
  for (url in c("http://bucket.example/a","https://localhost/a","https://127.0.0.1/a",
      "https://user@bucket.example/file","https://bucket.example:443/a"))
    expect_error(genflow:::.vgenv_signed(url,function() 5),class="genflow_error")
  expect_error(genflow:::.vgenv_signed("https://bucket.example/a",function() 5,"x",
    list(Authorization="unauthorized")),class="genflow_error")
})

test_that("ordered frame images, uploads, reference audio and guide audio stay on their own routes", {
  vgenv_test_env(); f <- vgenv_files()
  calls <- list(); puts <- list(); counter <- 0L
  local_mocked_bindings(.vgenv_request=function(method,path,body=NULL,timeout,stage=NULL,key=NULL) {
    calls[[length(calls)+1L]] <<- list(path=path,body=body)
    if (path=="/v1/assets/uploads") {
      counter <<- counter+1L
      return(list(asset=list(id=paste0("asset_",counter)),
        upload=list(url="https://storage.example/upload",headers=list("Content-Type"=body$contentType))))
    }
    if (endsWith(path,"/complete")) return(list(asset=list(id=paste0("asset_",counter),status="ready")))
    if (path=="/v4/videos/quote") return(list(object="video.quote",price=list(currency="USD",amount_micros=15000)))
    if (path=="/v4/videos") return(list(id="job_media",status="queued"))
    list(id="job_media",status="succeeded",output=list(url="https://storage.example/file"))
  },.vgenv_signed=function(url,budget,file=NULL,headers=list()) {
    if (is.null(file)) {
      path <- tempfile(fileext=".mp4"); file.copy(f$vid,path); return(path)
    }
    puts[[length(puts)+1L]] <<- list(file=file,headers=headers)
  },.package="genflow")
  submit <- function(...) gen_video_submit("More leaves in the wind",service="vgenv",model="base/fast",...)
  expect_error(submit(reference_clip=f$vid,reference_sound=c(f$wav,f$img)),class="genflow_error")
  expect_length(calls,0L)
  receipt <- submit(image=f$img,last_image=f$img,audio=f$wav,audio_mode="guide_only")
  expect_equal(counter,1L)
  body <- calls[[4]]$body
  expect_identical(body,calls[[3]]$body)
  expect_identical(vapply(body$frame_images,function(x) x$frame_type,""),c("first_frame","last_frame"))
  expect_match(body$frame_images[[1]]$image_url$url,"^data:image/png;base64,")
  expect_identical(body$audio_guide$asset_id,"asset_1")
  expect_identical(puts[[1]]$headers[["Content-Type"]],"audio/wav")
  expect_false(grepl("base64|asset_|storage|wav|mp4",jsonlite::toJSON(receipt)))
  video <- gen_video_collect(receipt,persist=FALSE,audio=f$wav)
  withr::defer(unlink(video$response_value))
  expect_identical(video$status_api,"SUCCESS")
  expect_true(video$video$has_audio)
  expect_null(video$video$original_audio_preserved)
  receipt <- submit(add_img=c(f$img,f$img),reference_clip=f$vid,reference_sound=rep(f$wav,3),preserve_source_audio=TRUE)
  body <- tail(calls,1)[[1]]$body
  expect_identical(body$reference_video$asset_id,"asset_2")
  expect_true(body$preserve_source_audio)
  expect_length(body$reference_images,2L)
  expect_identical(vapply(body$reference_audios,function(x) x$asset_id,""),paste0("asset_",3:5))
  expect_identical(puts[[2]]$headers[["Content-Type"]],"video/mp4")
  expect_equal(counter,5L)
  submit(last_image=f$img,resolution="1080p")
  body <- tail(calls,1)[[1]]$body
  expect_true(body$deoil)
  expect_identical(body$frame_images[[1]]$frame_type,"last_frame")
})

test_that("vgenv cancellation checks server state and observes races with starting jobs", {
  vgenv_test_env()
  r <- list(schema_version=1L,service="vgenv",model="base/swift",id="job_a")
  state <- "running"; deletes <- 0L; race <- FALSE
  local_mocked_bindings(.vgenv_http=function(method,path,...) {
    if (method=="DELETE") {
      deletes <<- deletes+1L
      if (race) {
        state <<- "running"
        return(vgenv_response(list(error=list(code="VIDEO_RUNNING")),409L))
      }
      state <<- "cancelled"
      return(vgenv_response(list(),204L))
    }
    vgenv_response(list(status=state,id="job_a"))
  },.package="genflow")
  expect_identical(gen_video_cancel(r)$receipt$status,"running")
  expect_equal(deletes,0L)
  state <- "queued"
  expect_identical(gen_video_cancel(r)$receipt$status,"cancelled")
  state <- "preparing"; race <- TRUE
  expect_identical(gen_video_cancel(r)$receipt$status,"running")
  expect_equal(deletes,2L)
})

test_that("vgenv direct, setup, agent and batch share the transport and resume without a new submission", {
  vgenv_test_env(); f <- vgenv_files(); d <- withr::local_tempdir()
  keys <- prompts <- character(); broken <- FALSE
  price <- list(currency="USD",amount_micros=9750L)
  local_mocked_bindings(.vgenv_request=function(method,path,body=NULL,timeout,stage=NULL,key=NULL) {
    if (path=="/v4/videos/quote") return(list(object="video.quote",price=price))
    if (path=="/v4/videos") {
      keys <<- c(keys,key); prompts <<- c(prompts,body$prompt)
      return(list(id=paste0("job_",length(keys)),status="queued",price=price))
    }
    if (broken) stop("connection lost")
    list(id=basename(path),status="succeeded",price=price,output=list(url="https://media.example/file"))
  },.vgenv_signed=function(url,budget) {
    path <- tempfile(fileext=".mp4"); file.copy(f$vid,path); path
  },.package="genflow")
  setup <- set_setup("vgenv_setup","vgenv","base/swift",type="Video",prompt_optimization="raw",save=FALSE,assign=FALSE)
  agent <- set_agent("vgenv_agent",setup=setup,content=list(instructions="A camera moves forward"),save=FALSE,assign=FALSE)
  result <- gen_video(agent,directory=d)
  expect_identical(result$status_api,"SUCCESS")
  expect_identical(result$usage$price,price)
  expect_identical(prompts,"A camera moves forward")
  expect_identical(gen_video("Leaves blowing",service="vgenv",directory=d)$status_api,"SUCCESS")
  batch <- function() gen_batch_agent(agent,qty=2,workers=1,directory=d,persist=FALSE,
    verbose=FALSE,always_fix_errors=TRUE)
  broken <- TRUE
  first <- suppressWarnings(batch())
  expect_length(unique(keys),4L)
  expect_identical(first[[1]]$video_receipt$id,"job_3")
  expect_identical(first[[2]]$video_receipt$id,"job_4")
  broken <- FALSE
  second <- suppressWarnings(batch())
  expect_equal(second$combined_stats$reused_indices,1:2)
  expect_identical(gen_video_poll(second[[1]]$video_receipt)$state,"ready")
  expect_length(keys,4L)
  success <- gen_batch_agent(agent,qty=2,workers=1,directory=d,persist=FALSE,
    verbose=FALSE,always_fix_errors=FALSE)
  withr::defer(unlink(c(success[[1]]$response_value,success[[2]]$response_value)))
  expect_identical(success[[1]]$status_api,"SUCCESS")
  expect_identical(success[[2]]$status_api,"SUCCESS")
  expect_length(unique(keys),6L)
})

test_that("HTTP requests separate the API bearer from both signed transfers and pin the address", {
  vgenv_test_env()
  calls <- list()
  local_mocked_bindings(nslookup=function(...) "8.8.8.8",.package="curl")
  local_mocked_bindings(request_perform=function(req,...) {
    calls[[length(calls)+1L]] <<- req
    if (is.function(req$options$readfunction)) req$options$readfunction(512L)
    vgenv_response(list(id="job_new"))
  },.package="httr")
  body <- list(model="base",tier="fast",duration=5L)
  result <- genflow:::.vgenv_request("POST","/v4/videos",body,stage="submit",key="key-1")
  expect_identical(result$id,"job_new")
  file <- withr::local_tempfile(fileext=".mp4")
  writeBin(as.raw(1:20),file)
  signed <- "https://media.example/video?sig=a%2Fb&expires=200"
  genflow:::.vgenv_signed(signed,function() 5,file,list("Content-Type"="video/mp4","x-amz-test"="expected"))
  genflow:::.vgenv_signed(signed,function() 5)
  expect_identical(vapply(calls,function(x) x$method,""),c("POST","PUT","GET"))
  expect_identical(calls[[1]]$url,"https://api.vgenv.com/v4/videos")
  expect_identical(calls[[1]]$headers[["Authorization"]],"Bearer test-fixture-only")
  expect_identical(calls[[1]]$headers[["Content-Type"]],"application/json")
  expect_identical(calls[[1]]$headers[["Idempotency-Key"]],"key-1")
  expect_identical(calls[[2]]$headers[["x-amz-test"]],"expected")
  for (request in calls[2:3]) {
    expect_identical(request$url,signed)
    expect_equal(request$options$followlocation,0)
    expect_identical(request$options$resolve,"media.example:443:8.8.8.8")
    expect_false(any(tolower(names(request$headers)) %in% c("authorization","idempotency-key")))
  }
})

test_that("ambiguous or conflicting vgenv creation fails closed, without implicit fresh submissions", {
  vgenv_test_env()
  count <- 0L; status <- 409L
  local_mocked_bindings(.vgenv_http=function(method,path,...) {
    if (path=="/v4/videos/quote")
      return(vgenv_response(list(object="video.quote",price=list(currency="USD",amount_micros=9750))))
    count <<- count+1L
    vgenv_response(list(message="private-error"),status,list("retry-after"="300"))
  },.package="genflow")
  for (s in c(409L,503L,202L)) {
    status <- s
    r <- gen_video("A bird flies",service="vgenv",timeout_api=20)
    expect_identical(r$status_api,"ERROR")
    expect_identical(r$error$outcome,"unknown")
    expect_null(r$video_receipt)
    expect_false(grepl("private-error",r$status_msg))
  }
  expect_equal(count,3L)
})
