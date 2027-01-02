test_that("video controls survive the complete OpenRouter refresh and use the catalog spelling", {
  d <- withr::local_tempdir()
  withr::local_options(list(genflow.models_dir=d))
  id <- "google/veo-3.1"
  tier <- "4K"
  local_mocked_bindings(.gen_catalog_get=function(url,...) {
    row <- if (endsWith(url,"videos/models")) list(id=id,supported_resolutions=list("720p",tier),
      supported_aspect_ratios=list("16:9","9:16"),supported_sizes=list("1280x720","720x1280"),
      supported_durations=list(4,6,8),default_resolution="720p") else list(id="example/model")
    list(data=list(row))
  },.package="genflow")
  publish <- function() gen_update_models("openrouter",directory=d,verbose=FALSE,fail_on_error=TRUE)
  result <- publish()
  expect_equal(attr(result,"media_sizes")$openrouter$video$configured,1L)
  cfg <- function(...) gen_block_configuration("gen_video","openrouter",id,directory=d,parameters=list(...))
  ui <- cfg()$arguments[["x-ui"]]$media_size
  expect_equal(ui$resolutions,list("720p","4k"))
  expect_equal(ui$default_resolution,"720p")
  expect_length(ui$presets,2)
  expect_equal(ui$presets[[1]]$width,1280)
  expect_false(cfg(duration_seconds=5L)$valid)
  expect_true(cfg(duration_seconds=6L)$valid)
  old <- gen_model_routes("openrouter",id)
  body_sent <- NULL
  local_mocked_bindings(.gen_media_request=function(service,method,path,body,...) {
    body_sent <<- body; list(id="fixture")
  },.package="genflow")
  gen_video_submit("Lake",service="openrouter",model=id,resolution="4k",aspect_ratio="9:16")
  expect_identical(body_sent$resolution,"4K")
  expect_identical(body_sent$aspect_ratio,"9:16")
  tier <- "2K"
  publish()
  expect_false(cfg(resolution="4k")$valid)
  expect_true(cfg(resolution="2k")$valid)
  withr::local_options(list(genflow.model_routes=list(service="openrouter",model=id,routes=old)))
  expect_true(cfg(resolution="4k")$valid)
  expect_false(cfg(resolution="2k")$valid)
})

test_that("Replicate width and height constraints are refreshed and enforced before submission", {
  d <- withr::local_tempdir()
  withr::local_options(list(genflow.models_dir=d))
  withr::local_envvar(c(REPLICATE_API_TOKEN="fixture"))
  id <- "owner/draw"
  version <- strrep("a",64)
  limit <- 1536L
  fail <- FALSE
  model <- function() list(owner="owner",name="draw",latest_version=list(id=version,
    openapi_schema=list(components=list(schemas=list(
      Input=list(properties=list(prompt=list(type="string"),width=list(type="integer",minimum=256L,
        maximum=limit,multipleOf=64L,default=1024L),height=list(allOf=list(list(`$ref`="#/components/schemas/Height"))))),
      Height=list(type="integer",minimum=320L,maximum=1024L,multipleOf=32L,default=768L),
      Output=list(type="string",format="uri",contentMediaType="image/png"))))))
  posted <- list()
  local_mocked_bindings(.gen_catalog_get=function(url,...) {
    if (fail) stop("catalog unavailable")
    if (endsWith(url,id)) return(model())
    list(results=list(model()))
  },.gen_img_replicate_request=function(method,body=NULL,...) {
    posted[[length(posted)+1L]] <<- body$input
    list(status=201L,content=list(status="succeeded",output=list(paste0("data:image/png;base64,",openssl::base64_encode(.image_fixture())))))
  },.package="genflow")
  publish <- function() gen_update_models("replicate",d,verbose=FALSE,fail_on_error=TRUE)
  config <- function(...) gen_block_configuration("gen_img","replicate",id,parameters=list(...))
  expect_equal(attr(publish(),"media_sizes")$replicate$image$configured,1L)
  sizes <- config()$arguments[["x-ui"]]$media_size
  expect_equal(sizes$mode,"pixels")
  expect_equal(sizes$grid$width$step,64L)
  expect_equal(sizes$grid$height$minimum,320L)
  expect_true(all(vapply(sizes$presets,function(p) p$width%%64==0 && p$height%%32==0 && p$width<=limit && p$height<=1024,logical(1))))
  expect_false(config(y=777,h=512)$valid)
  expect_false(config(image_preset=list(width=1024,height=128))$valid)
  expect_false(config(image_preset=list(width=1024,height=768),replicate_input=list(width=512))$valid)
  gen_img("Lake",service="replicate",model=id,persist=FALSE)
  expect_equal(names(posted[[1]]),"prompt")
  gen_img("Lake",service="replicate",model=id,y=1280,h=704,persist=FALSE)
  expect_equal(posted[[2]]$width,1280L)
  expect_equal(posted[[2]]$height,704L)
  gen_img("Lake",service="replicate",model=id,image_preset=list(width=1024,height=768),persist=FALSE)
  expect_equal(posted[[3]]$height,768L)
  expect_error(gen_img("Lake",service="replicate",model=id,y=1280,h=721,persist=FALSE),class="genflow_validation_error")
  expect_length(posted,3)
  limit <- 1088L
  gen_refresh_model_schema("replicate",id,d)
  expect_false(config(y=1280,h=704)$valid)
  limit <- 1536L
  publish()
  expect_true(config(y=1280,h=704)$valid)
  fail <- TRUE
  expect_error(publish())
  expect_true(config(y=1280,h=704)$valid)
})

test_that("fal and Replicate video enumeration maps duration, ratio, and size to typed request keys", {
  d <- withr::local_tempdir()
  withr::local_options(list(genflow.models_dir=d))
  id <- "vendor/clip"
  for (s in c("fal","replicate")) {
    input <- list(properties=list(prompt=list(type="string"),
      aspect_ratio=list(anyOf=list(list(type="null"),list(`$ref`="#/components/schemas/Ratio"))),
      size=list(type="string",enum=list("540p","2K"),default="540p"),
      duration_seconds=list(type="string",enum=list("3","6")),token=list(enum=list("secret"))))
    output <- if (s=="fal") list(properties=list(video=list(type="object"))) else
      list(type="string",format="uri",contentMediaType="video/mp4")
    r <- .gen_schema_media(s,id,input,output,"text-to-video",revision="v1",
        schemas=list(Ratio=list(type="string",enum=list("5:2","16:9","invalid"))))
    .gen_catalog_write(list(.gen_catalog_row(s,id,"Video","",r)),s,d)
    cfg <- gen_block_configuration("gen_video",s,id)
    ui <- cfg$arguments[["x-ui"]]$media_size
    expect_equal(ui$ratios,list("5:2","16:9"))
    expect_equal(ui$resolutions,list("540p","2k"))
    expect_equal(ui$default_resolution,"540p")
    expect_false(gen_block_configuration("gen_video",s,id,parameters=list(duration_seconds=4L))$valid)
    sent <- NULL
    receipt <- .gen_video_submit("Lake",NULL,NULL,s,id,aspect_ratio="5:2",resolution="2k",duration_seconds=6L,
      request=function(service,method,url,body,...) {
        sent <<- if (s=="fal") body else body$input
        list(request_id="fixture",id="fixture")
      })
    expect_identical(sent$size,"2K")
    expect_null(sent$resolution)
    expect_identical(sent$duration_seconds,"6")
    expect_identical(sent$aspect_ratio,"5:2")
    expect_null(sent$token)
  }
})

test_that("fal image_size can combine a named menu and a nested pixel grid", {
  d <- withr::local_tempdir()
  withr::local_options(list(genflow.models_dir=d))
  id <- "fal-ai/illustration"
  p <- list(type="integer",minimum=256,maximum=1920,multipleOf=16)
  input <- list(properties=list(prompt=list(type="string"),image_size=list(anyOf=list(
    list(type="string",enum=list("square_hd","portrait_4_3")),
    list(`$ref`="#/components/schemas/ImageSize")))))
  output <- list(properties=list(images=list(type="array")))
  r <- .gen_schema_media("fal",id,input,output,"text-to-image",
    schemas=list(ImageSize=list(type="object",properties=list(width=p,height=p))))
  .gen_catalog_write(list(.gen_catalog_row("fal",id,"Image","",r)),"fal",d)
  ui <- gen_block_configuration("gen_img","fal",id)$arguments[["x-ui"]]$media_size
  expect_equal(ui$resolutions,list("square_hd","portrait_4_3"))
  expect_equal(ui$pixel_options$grid$height$step,16)
  expect_equal(.gen_image_wire_size("fal",id,list(resolution="square_hd")),list(image_size="square_hd"))
  expect_equal(.gen_image_wire_size("fal",id,list(width=1280L,height=720L)),
               list(image_size=list(width=1280L,height=720L)))
  expect_error(.gen_image_wire_size("fal",id,list(width=1280L,height=721L)),class="genflow_error")
})

test_that("exact OpenRouter sizes do not inject a ratio or an assumed resolution", {
  d <- withr::local_tempdir()
  withr::local_options(list(genflow.models_dir=d))
  id <- "google/veo-3.1"
  .gen_catalog_write(list(.gen_openrouter_row(list(id=id,output_modalities=list(list(type="video",
    supported_parameters=list(resolution=list(values=list("720p")),aspect_ratio=list(values=list("16:9")),
      size=list(values=list("1280x720","720x1280","bad")))))),"videos/models")),"openrouter",d)
  cfg <- function(...) gen_block_configuration("gen_video","openrouter",id,parameters=list(...))
  ui <- cfg()$arguments[["x-ui"]]$media_size
  expect_equal(ui$exact,list("1280x720","720x1280"))
  expect_equal(ui$resolutions,list("720p"))
  expect_false(cfg(resolution="1920x1080")$valid)
  expect_false(cfg(resolution="720x1280",aspect_ratio="16:9")$valid)
  sent <- NULL
  local_mocked_bindings(.gen_media_request=function(service,method,path,body,...) {
    sent <<- body; list(id="fixture")
  },.package="genflow")
  gen_video_submit("Lake",service="openrouter",model=id,resolution="720x1280")
  expect_identical(sent$size,"720x1280")
  expect_null(sent$resolution)
  expect_null(sent$aspect_ratio)
})

test_that("video width/height use only the grid advertised by the corresponding version", {
  d <- withr::local_tempdir()
  withr::local_options(list(genflow.models_dir=d))
  id <- "owner/clip"
  axis <- list(type="integer",minimum=256,maximum=1280,multipleOf=16)
  input <- list(properties=list(prompt=list(type="string"),width=axis,height=axis))
  routes <- .gen_schema_media("replicate",id,input,
    list(type="string",format="uri",contentMediaType="video/mp4"),revision="v1")
  .gen_catalog_write(list(.gen_catalog_row("replicate",id,"Video","",routes)),"replicate",d)
  cfg <- function(...) gen_block_configuration("gen_video","replicate",id,parameters=list(...))
  expect_equal(cfg()$arguments[["x-ui"]]$media_size$pixel_options$step,16)
  expect_false(cfg(resolution="1280x725")$valid)
  expect_false(cfg(resolution="1920x1080")$valid)
  sent <- NULL
  .gen_video_submit("Water",NULL,NULL,"replicate",id,resolution="1280x720",
    request=function(service,method,url,body,...) {sent <<- body$input; list(id="fixture")})
  expect_identical(sent,list(prompt="Water",width=1280L,height=720L))
})

test_that("invalid grids stop publication before the previous catalog is replaced", {
  d <- withr::local_tempdir()
  withr::local_options(list(genflow.models_dir=d))
  id <- "vendor/image"
  lo <- 256
  local_mocked_bindings(.gen_catalog_get=function(...) {
    axis <- list(type="integer",minimum=lo,maximum=16000,multipleOf=16)
    definitions <- list(Input=list(properties=list(prompt=list(type="string"),width=axis,height=axis)),
      Output=list(type="string",format="uri",contentMediaType="image/png"))
    list(results=list(list(owner="vendor",name="image",latest_version=list(id="v1",
      openapi_schema=list(components=list(schemas=definitions))))))
  },.package="genflow")
  publish <- function() gen_update_models("replicate",d,verbose=FALSE,fail_on_error=TRUE)
  publish()
  path <- file.path(d,"replicate.csv")
  old <- readLines(path)
  lo <- 10000
  expect_error(publish())
  expect_identical(readLines(path),old)
  expect_equal(gen_model_routes("replicate",id)[[1]]$limits$pixel_grid$width$minimum,256)
})

test_that("menus retain model-specific dimensions and never depend on the current working catalog", {
  sizes <- function(id,...) gen_block_configuration("gen_video","local-native",id,parameters=list(...))$arguments[["x-ui"]]$media_size
  for (id in names(.gen_native_video_profiles)) {
    ui <- sizes(id)
    expect_identical(ui$kind,"video")
    expect_equal(length(ui$presets),length(ui$ratios)*length(ui$resolutions))
    for(p in ui$presets) {
      native <- .gen_native_video_size(p$aspect_ratio,p$resolution,NULL,.gen_native_video_profiles[[id]])
      expect_equal(c(p$width,p$height),native)
    }
  }
})

test_that("integer controls preserve their types, steps, and custom ratio requirements", {
  d <- withr::local_tempdir()
  withr::local_options(list(genflow.models_dir=d))
  axis <- list(type="integer",enum=list(512,768,1024))
  props <- list(prompt=list(type="string"),width=axis,height=axis,
    aspect_ratio=list(type="string",enum=list("16:9","1:1","custom")),
    megapixels=list(type="number",enum=list(0.5,1,2),default=1))
  routes <- .gen_schema_media("replicate","owner/draw",list(properties=props),
    list(type="string",format="uri",contentMediaType="image/png"),revision="v1")
  .gen_catalog_write(list(.gen_catalog_row("replicate","owner/draw","Image","",routes)),"replicate",d)
  send <- function(...) .gen_image_wire_size("replicate","owner/draw",list(...))
  expect_equal(send(resolution="0.5"),list(megapixels=0.5))
  expect_equal(send(width=768,height=512),list(width=768L,height=512L,aspect_ratio="custom"))
  expect_error(send(width=784,height=512),class="genflow_error")
  expect_false(gen_block_configuration("gen_img","replicate","owner/draw",parameters=list(y=512L))$valid)
  limits <- .gen_discover_video_size(list(),list(resolution=list(type="integer",enum=list(480,720)),
     duration=list(type="integer",minimum=4,maximum=10,multipleOf=2)),NULL)
  expect_identical(.gen_video_wire_size(limits,"720"),list(resolution=720))
  expect_equal(limits$durations,as.list(c(4,6,8,10)))
})
