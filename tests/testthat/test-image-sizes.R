test_that("Klein presets are portable atomic dimensions and stay inside the pinned profile", {
  service <- "local-native"
  model <- "flux-3-image-klein-q8_0"
  dir <- withr::local_tempdir()
  withr::local_options(list(genflow.models_dir=dir))
  pc <- paste0("pc:12345678-1234-1234-1234-123456789abc:",model)
  sizes <- function(model,...) gen_block_configuration("gen_img",service,model,... )$arguments[["x-ui"]]$image_size
  controls <- sizes(model)
  expect_identical(controls,sizes(pc))
  expect_equal(controls$step,16)
  expect_equal(controls$reference,list("1K","2K","4K"))
  expect_length(Filter(function(p) p$resolution %in% controls$reference,controls$presets),23L)
  check <- function(...) gen_validate_call("gen_img",list(service=service,model=model,prompt="Lake",...))
  for (p in controls$presets) {
    call <- check(image_preset=p[c("aspect_ratio","resolution")])
    expect_true(call$valid)
    expect_equal(c(call$args$y,call$args$h),c(p$width,p$height))
    expect_null(call$args$image_preset)
  }
  wide <- list(aspect_ratio="16:9",resolution="1K")
  expect_equal(gen_image_dimensions(service,model,wide),list(y=1360L,h=768L))
  expect_false(check(image_preset=wide,h=720L)$valid)
  expect_false(check(image_preset=list(aspect_ratio="16:9",resolution="8K"))$valid)
  expect_false(check(image_preset=list(aspect_ratio="16:9",resolution="1K",width=5L))$valid)
  expect_false(check(image_preset="1K")$valid)
  old <- check(y=1456L,h=928L)
  expect_equal(c(old$args$y,old$args$h),c(1456,928))
  expect_null(old$args$image_preset)
  gen_save_parameter_schema(service,list(type="object",additionalProperties=FALSE,
    properties=list(y=list(type="integer",maximum=1400L))),model=model,block="gen_img",directory=dir)
  narrowed <- sizes(model,resolve=TRUE)
  expect_true(all(vapply(narrowed$presets,function(p)p$width<=1400L,logical(1))))
  expect_lt(length(narrowed$presets),length(controls$presets))
})

test_that("automatic Klein framing resolves the first decoded reference once before dispatch", {
  skip_if(!all(nzchar(Sys.which(c("ffmpeg","ffprobe")))))
  preset <- list(aspect_ratio="auto",resolution="1K")
  service <- "local-native"; model <- "flux-3-image-klein-q8_0"
  expect_equal(gen_image_dimensions(service,model,preset,list(width=512,height=320)),list(y=1296L,h=816L))
  expect_error(gen_image_dimensions(service,model,preset,list(width=0,height=12)),class="genflow_error")
  expect_false(gen_validate_call("gen_img",list(service=service,prompt="lake",image_preset=preset))$valid)
  expect_true(gen_validate_call("gen_img",list(service=service,prompt="lake",image_preset=preset),bound="add_img")$valid)
  ref <- withr::local_tempfile(fileext=".png")
  writeBin(.image_fixture(),ref)
  received <- NULL
  local_mocked_bindings(.gen_img_native=function(y,h,references,...) {
    received <<- list(y=y,h=h,count=length(references))
    ref
  },.package="genflow")
  result <- gen_img("Lake",service=service,image_preset=preset,add_img=ref,persist=FALSE)
  expect_equal(result$status_api,"SUCCESS")
  expect_equal(received,list(y=1184L,h=880L,count=1L))
})

test_that("service-specific fixed sizes, rounding, and free pixel sizes use the adapter rules", {
  sizes <- function(s,m,...) gen_block_configuration("gen_img",s,m,parameters=list(...))$arguments[["x-ui"]]$image_size
  qwen <- sizes("qwencloud","qwen-image-max",y=1280L,h=720L)
  expect_equal(qwen$mode,"fixed")
  expect_length(qwen$presets,5L)
  expect_equal(qwen$effective,list(width=1664L,height=928L))
  expect_equal(sizes("qwencloud","qwen-image-2.0-pro",y=1920L,h=1080L)$effective,list(width=1920L,height=1088L))
  expect_equal(sizes("hf","black-forest-labs/FLUX.1-schnell")$step,8L)
  expect_equal(sizes("openai","dall-e-3",y=1920,h=1080)$effective,list(width=1792L,height=1024L))
  expect_equal(sizes("gemini","gemini-3.1-flash-image")$legacy_ratio,"16:9")
  expect_true(all(vapply(sizes("openai","gpt-image-2")$presets,
    function(p) .gen_openai_image_size_ok(p$width,p$height),logical(1))))
})

test_that("OpenRouter sends explicit catalog enums and preserves historical requests", {
  skip_if(!all(nzchar(Sys.which(c("ffmpeg","ffprobe")))))
  d <- withr::local_tempdir(); model <- "example/klein"
  parameters <- list(aspect_ratio=list(type="enum",values=list("16:9","9:16","auto")),
                     resolution=list(type="enum",values=list("768","1K","1.5K","4K")))
  .gen_catalog_write(list(.gen_openrouter_row(list(id=model,supported_parameters=parameters),"images/models")),"openrouter",d)
  preset <- list(aspect_ratio="9:16",resolution="1.5K")
  cfg <- gen_block_configuration("gen_img","openrouter",model,parameters=list(image_preset=preset),directory=d)
  expect_true(cfg$valid)
  expect_equal(cfg$arguments[["x-ui"]]$image_size$resolutions,parameters$resolution$values)
  withr::local_options(list(genflow.models_dir=d))
  calls <- list()
  local_mocked_bindings(.gen_media_request=function(service,method,path,body,...) {
    calls[[length(calls)+1L]] <<- body
    list(data=list(list(b64_json=openssl::base64_encode(.image_fixture()))))
  },.package="genflow")
  generate <- function(...) gen_img("Lake",service="openrouter",model=model,persist=FALSE,...)
  result <- generate(image_preset=preset)
  expect_equal(result$status_api,"SUCCESS")
  expect_equal(result$image$sent_size,preset)
  expect_equal(calls[[1]]$resolution,"1.5K")
  expect_equal(calls[[1]]$aspect_ratio,"9:16")
  expect_equal(generate(y=1280,h=720)$status_api,"SUCCESS")
  expect_null(calls[[2]]$resolution)
  expect_equal(calls[[2]]$aspect_ratio,"16:9")
  expect_error(generate(image_preset=list(resolution="2K")),class="genflow_validation_error")
  expect_length(calls,2L)
})

test_that("fal and Replicate only forward documented size choices from their own schemas", {
  d <- withr::local_tempdir()
  withr::local_options(list(genflow.models_dir=d))
  withr::local_envvar(c(FAL_API_KEY="fixture",REPLICATE_API_TOKEN="fixture"))
  ref <- paste0("data:image/png;base64,",openssl::base64_encode(.image_fixture()))
  id <- "example/paint"
  props <- list(prompt=list(type="string"),aspect_ratio=list(type="string",enum=list("1:1","3:2")),
    resolution=list(allOf=list(list(`$ref`="#/components/schemas/Tier"))),extra=list(type="string",enum=list("foo")))
  schemas <- list(Tier=list(type="string",enum=list("1K","2K")))
  for (s in c("fal","replicate")) {
    output <- if (s=="fal") list(properties=list(images=list(type="array"))) else list(type="string",format="uri",contentMediaType="image/png")
    routes <- .gen_schema_media(s,id,list(properties=props,required=list("prompt")),output,"text-to-image",schemas=schemas)
    expect_setequal(names(routes[[1]]$limits$parameters),c("aspect_ratio","resolution"))
    .gen_catalog_write(list(.gen_catalog_row(s,id,"Image","",routes)),s,d)
  }
  fal <- replicate <- NULL
  local_mocked_bindings(.gen_img_fal_request=function(method,body=NULL,...) {
    if (method=="POST") { fal <<- body; return(list(status=202L,content=list(status="COMPLETED",status_url="https://queue.fal.run/status",response_url="https://queue.fal.run/result"))) }
    if (method=="RESULT") return(list(status=200L,content=list(images=list(list(url=ref)))))
    stop("unexpected FAL call")
  },.gen_img_replicate_request=function(method,body=NULL,...) {
    replicate <<- body$input
    list(status=201L,content=list(status="succeeded",output=list(ref)))
  },.package="genflow")
  selection <- list(aspect_ratio="3:2",resolution="2K")
  generate <- function(s,...) gen_img("Lake",service=s,model=id,persist=FALSE,image_preset=selection,...)
  expect_equal(generate("fal")$status_api,"SUCCESS")
  expect_equal(generate("replicate")$status_api,"SUCCESS")
  expect_equal(fal[names(selection)],selection)
  expect_equal(replicate[names(selection)],selection)
  expect_null(fal$image_size)
  expect_error(generate("replicate",replicate_input=list(resolution="1K")),class="genflow_validation_error")
})
