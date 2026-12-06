test_that("3D model choices and view validation share the block's profiles", {
  profiles <- gen_3d_models("fal")
  expect_identical(gen_block_contracts("gen_3d")$studio$id,"model3d.generate")
  native <- gen_block_configuration("gen_3d","local-native","TRELLIS.2-4B")
  expect_true(native$valid)
  expect_equal(unlist(native$arguments$properties$resolution$enum),c(512L,1024L))
  expect_true(native$arguments$properties$rigging[["x-ui"]]$unsupported)
  mesh <- gen_block_configuration("gen_3d","fal",profiles[[1L]]$model,parameters=list(rigging=TRUE))
  expect_true(mesh$valid); expect_true(mesh$arguments$properties$resolution[["x-ui"]]$unsupported)
  expect_true(gen_validate_agent_definition(list(operation="model3d.generate",service="fal",model=profiles[[1L]]$model,parameters=list(rigging=TRUE)))$valid)
  draft <- gen_validate_agent_definition(list(operation="model3d.generate"),purpose="authoring")
  expect_true(draft$valid); expect_false(draft$ready)
  expect_setequal(vapply(draft$requirements,`[[`,"","path"),c("/service","/model"))
  expect_true(gen_validate_call("model3d.generate",list(mode="image",resolution=NULL))$valid)
  expect_equal(length(profiles),2L)
  choices <- gen_model_choices("fal","model3d.generate",c("image","back"),directory=tempdir())
  expect_setequal(choices$model,vapply(profiles,`[[`,"","model"))
  expect_true(all(choices$compatible))
  expect_true(gen_capabilities("local-native")$modalities[["model3d"]])
  expect_true(gen_validate_call("gen_3d",list(views=list(front="front.png",back="back.png")))$valid)
  expect_true(gen_validate_call("gen_3d",list(),bound="image")$valid)
  expect_false(gen_validate_call("gen_3d",list(image="front.png",views=list(front="other.png")))$valid)
  expect_false(gen_validate_call("gen_3d",list(image="front.png",service="comfyui",views=list(left="left.png")))$valid)
  expect_false(gen_3d(views=list(left="absent.png"))$status_api=="SUCCESS")
  expect_false(gen_validate_call("model3d.generate",list(mode="image",service="local-native",rigging=TRUE))$valid)
  expect_false(gen_validate_call("model3d.generate",list(mode="image",service="fal",model="unsupported"))$valid)
  expect_false(gen_validate_call("model3d.generate",list(mode="image",service="comfyui",view_assets=list(left="a")))$valid)
  withr::local_envvar(c(GENFLOW_TRELLIS_BIN="/missing-genflow-trellis"))
  image <- tempfile();file.create(image);on.exit(unlink(image))
  local <- gen_3d_preflight(image,service="local-native")
  expect_false(local$ready);expect_identical(local$error$code,"model3d_native_setup")
  expect_identical(.gen_provider_http_error(403L,list(detail="User is locked. Reason: Exhausted balance."),"submit")$code,"provider_credit_exhausted")
  expect_identical(.gen_provider_http_error(403L,list(),"submit")$code,"provider_forbidden")
  body <- list(nodes=list(list(id="b",type="model3d.generate",config=list(mode="image",asset_id="f",view_assets=list(back="b",right="r")))))
  refs <- gen_definition_references(body,"workflow")
  expect_setequal(vapply(refs,`[[`,"","key"),c("f","b","r"))
})

test_that("native reconstruction receives its full default or selected deadline", {
  cfg <- gen_block_configuration("gen_3d","local-native","TRELLIS.2-4B",parameters=list(timeout_api=1200))
  expect_true(cfg$valid)
  expect_equal(cfg$arguments$properties$timeout_api$default,600)
  expect_equal(gen_validate_call("gen_3d",list(image="ref.png"))$args$timeout_api,600)
  expect_equal(gen_validate_call("gen_3d",list(image="ref.png",service="fal"))$args$timeout_api,3600)
  expect_false(gen_validate_call("model3d.generate",list(mode="image",timeout_api=0))$valid)
  seen <- numeric()
  local_mocked_bindings(gen_model3d_local=function(image,directory,timeout,...) {
    seen <<- c(seen,timeout)
    list(status_api="ERROR",error=gen_diagnostic("model3d_native_setup"))
  })
  file <- withr::local_tempfile();file.create(file)
  gen_3d(file,directory=tempdir())
  gen_3d(file,directory=tempdir(),timeout_api=1200)
  expect_equal(seen,c(600,1200))
})

test_that("paid 3D adapters submit one request with the right views and collect the selected GLB", {
  views <- stats::setNames(lapply(c("red","green","blue","yellow"),function(col) {
    file <- tempfile(fileext=".png")
    grDevices::png(file,width=128,height=128); grid::grid.rect(gp=grid::gpar(fill=col));grDevices::dev.off()
    file
  }),c("front","left","back","right"))
  on.exit(unlink(unlist(views)),add=TRUE)
  calls <- list();downloaded <- NULL
  glb <- function() {
    data <- charToRaw('{"asset":{"version":"2.0"},"meshes":[{"primitives":[{"attributes":{"POSITION":0}}]}],"nodes":[{"mesh":0,"skin":0},{}],"skins":[{"joints":[1]}]}')
    data <- c(data,rep(as.raw(32),(-length(data))%%4L))
    path <- tempfile(fileext=".glb");file <- file(path,"wb");on.exit(close(file))
    writeBin(charToRaw("glTF"),file);writeBin(as.integer(c(2,20+length(data),length(data))),file,endian="little")
    writeBin(charToRaw("JSON"),file);writeBin(data,file);path
  }
  local_mocked_bindings(
    .gen_video_http=function(service,method,url,body=NULL,timeout=60,...) {
      if(method=="POST") {
        calls[[length(calls)+1L]] <<- list(url=url,body=body)
        return(list(request_id="test-id",response_url="https://queue.fal.run/meshy/v7.1/requests/test-id"))
      }
      if(endsWith(url,"/status")) return(list(status="COMPLETED"))
      list(model_glb=list(url="https://fal.media/base.glb"),rigged_character_glb=list(url="https://fal.media/rig.glb"))
    },
    .gen_video_download=function(url,service,timeout,extension) {downloaded <<- url;glb()}
  )
  p <- gen_3d_models("fal"); tmp <- withr::local_tempdir()
  rig <- gen_3d(views=views,service="fal",model=p[[1]]$model,rigging=TRUE,directory=tmp)
  expect_identical(rig$status_api,"SUCCESS",info=rig$status_msg)
  expect_true(file.exists(rig$response_value))
  expect_identical(downloaded,"https://fal.media/rig.glb")
  uri <- function(path)paste0("data:image/png;base64,",openssl::base64_encode(readBin(path,"raw",n=file.size(path))))
  expect_identical(calls[[1]]$body$image_urls,unname(lapply(views,uri)))
  expect_true(calls[[1]]$body$enable_rigging)
  r <- gen_3d_submit(image=views$front,views=views[c("right","back")],service="fal",model=p[[2]]$model)
  expect_identical(calls[[2]]$body$input_image_url,uri(views$front))
  expect_identical(calls[[2]]$body$right_image_url,uri(views$right))
  expect_identical(calls[[2]]$body$back_image_url,uri(views$back))
  expect_null(calls[[2]]$body$left_image_url)
  expect_equal(gen_3d_poll(r)$state,"ready")
  expect_equal(gen_3d_collect(r,directory=tmp)$status_api,"SUCCESS")
  expect_identical(downloaded,"https://fal.media/base.glb")
  expect_length(calls,2L)
  expect_error(gen_3d_collect(list(kind="other")))
})

test_that("a staged video preserves a character plate and the shot pose on a dual-route model", {
  stage <- gen_3d_schema("stage")$default
  shot <- list(id="still",title="Rabbit lies still",duration_ms=stage$duration_ms,stage=stage,
    opening_frame="Rabbit lying on its side, eyes shut",blocking=list(list(character_id="rabbit",position="on the ground",facing="left")))
  board <- list(format="genflow-storyboard",schema_version=2L,title="Rabbit",characters=list(list(id="rabbit",name="Rabbit",image_ref="rabbit-look")),
    profiles=list(video=list(service="openrouter",model="bytedance/seedance-2.0")),scenes=list(list(id="wood",title="Wood",shots=list(shot))))
  board$assets <- list(list(id="rabbit-look",kind="image",sha256=paste(rep("a",64),collapse="")))
  compile <- function(b) {
    res <- gen_compile_storyboard(b,check_capabilities=FALSE)
    expect_true(res$valid,info=jsonlite::toJSON(res$errors,auto_unbox=TRUE))
    res$document$root$body$nodes
  }
  nodes <- compile(board)
  video <- Filter(function(n)identical(n$config$content_type,"video"),nodes)[[1]]
  expect_named(video$inputs,"quadro")
  frame <- Filter(function(n)identical(n$id,video$inputs$quadro$node),nodes)[[1]]
  expect_match(jsonlite::toJSON(frame$config,auto_unbox=TRUE),"rabbit-look")
  expect_match(jsonlite::toJSON(frame$config,auto_unbox=TRUE),"eyes shut")
  expect_named(frame$inputs,"guide_frame")
  board$scenes[[1]]$shots[[1]]$image_ref <- "rabbit-look"
  video <- Filter(function(n)identical(n$config$content_type,"video"),compile(board))[[1]]
  expect_null(video$inputs$guide_clip)
  expect_match(jsonlite::toJSON(video$config,auto_unbox=TRUE),"rabbit-look")
})

test_that("a storyboard binds named 3D views and reuses a published model", {
  stage <- gen_3d_schema("stage")$default
  stage$instances <- list(list(id="actor",model="rabbit",keyframes=list(list(time_ms=0L,position_m=list(0,0,0),rotation_deg=list(0,0,0)))))
  ids <- c("front","left","back","right")
  board <- list(format="genflow-storyboard",schema_version=2L,title="Four views",
    assets=lapply(ids,function(id)list(id=id,kind="image",sha256=paste(rep("a",64),collapse=""))),
    characters=list(list(id="rabbit",name="Rabbit",model_views=as.list(stats::setNames(ids,ids)),model_rigging=TRUE)),
    profiles=list(model3d=list(service="fal",model="meshy/v7.1/multi-image-to-3d")),
    scenes=list(list(id="room",title="Room",shots=list(list(id="look",title="Look",visual_mode="image",duration_ms=stage$duration_ms,stage=stage)))))
  model <- function(b) {
    res <- gen_compile_storyboard(b,check_capabilities=FALSE)
    expect_true(res$valid,info=jsonlite::toJSON(res$errors,auto_unbox=TRUE))
    Filter(function(n)n$type=="model3d.generate",res$document$root$body$nodes)[[1]]
  }
  cfg <- model(board)$config
  expect_identical(cfg$asset_id,"front");expect_identical(cfg$view_assets,list(left="left",back="back",right="right"))
  expect_identical(cfg$model,board$profiles$model3d$model);expect_true(cfg$rigging)
  board$scenes[[1L]]$shots[[1L]]$visual_mode <- "video"
  board$profiles$video <- list(service="openrouter",model="bytedance/seedance-2.0")
  nodes <- gen_compile_storyboard(board,check_capabilities=FALSE)$document$root$body$nodes
  v <- Filter(function(n)identical(n$config$content_type,"video"),nodes)[[1L]]
  expect_named(v$inputs,"quadro")
  first <- Filter(function(n)identical(n$id,v$inputs$quadro$node),nodes)[[1L]]
  expect_true(any(vapply(first$config$additions,function(a) identical(a$value$asset,"front"),logical(1))))
  board$assets[[5L]] <- list(id="approved",kind="model3d",sha256=paste(rep("b",64),collapse=""))
  board$characters[[1]]$model_ref <- "approved"
  expect_identical(model(board)$config,list(mode="asset",asset_id="approved"))
})
