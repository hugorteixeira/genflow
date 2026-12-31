test_that("Studio and direct calls share a closed OpenAI image profile", {
  withr::local_options(list(genflow.models_dir=withr::local_tempdir()))
  model <- "gpt-image-2.6-sunburst"
  preview <- gen_block_configuration("gen_img","openai",model,resolve=FALSE)
  expect_null(preview$parameter_schema)
  expect_true("xhigh" %in% preview$arguments$properties$model_options$properties$quality$enum)
  expect_true(preview$arguments$properties$steps[["x-ui"]]$unsupported)
  expect_true(preview$arguments$properties$temp[["x-ui"]]$unsupported)
  cfg <- gen_block_configuration("gen_img","openai",model,resolve=TRUE)
  expect_true(cfg$valid)
  opts <- cfg$arguments$properties$model_options
  expect_false(isTRUE(opts[["x-ui"]]$disabled))
  expect_equal(unlist(opts$properties$quality$enum),c("auto","low","medium","high","xhigh","max"))
  expect_equal(unlist(opts$properties$complexity$enum),c("low","medium","high"))
  expect_equal(gen_capabilities("openai",model)$model_options$gen_img,"openai_image")
  saved <- jsonlite::fromJSON(jsonlite::toJSON(cfg$parameter_schema,auto_unbox=TRUE),simplifyVector=FALSE)
  args <- list(service="openai",model=model,prompt="A test",parameter_schema=saved,
               model_options=list(quality="xhigh",complexity="high"),y=2048L,h=1152L)
  valid <- function(...) gen_validate_call("gen_img",utils::modifyList(args,list(...)))$valid
  expect_true(valid())
  expect_true(valid(y=3840L,h=2160L))
  expect_true(valid(y=2160L,h=3840L))
  expect_false(valid(y=1920L,h=1080L))
  expect_false(valid(y=3840L,h=2176L))
  expect_false(valid(y=3840L,h=1024L))
  expect_false(valid(y=768L,h=768L))
  expect_false(valid(model_options=list(size="2048x1152")))
  expect_false(valid(model_options=list(quality="unsafe")))
  expect_false(valid(model_options=list(background="transparent",output_format="jpeg")))
  expect_false(valid(model_options=list(output_compression=65L)))
  expect_true(valid(model_options=list(output_format="webp",output_compression=65L)))
  expect_false(valid(model="gpt-image-2.6-sunburst-future"))
  expect_null(gen_resolve_parameter_schema("openai","gpt-image-2.6-sunburst-future","gen_img"))
  expect_false(gen_block_configuration("gen_img","openai","gpt-image-2",
               parameters=list(model_options=list(quality="max")),resolve=TRUE)$valid)
})

test_that("OpenAI generation and reference edits send exact size and model options", {
  withr::local_options(list(genflow.models_dir=withr::local_tempdir()))
  withr::local_envvar(c(OPENAI_API_KEY="test-only"))
  ref <- withr::local_tempfile(fileext=".png")
  writeBin(.image_fixture(),ref)
  sent <- list()
  local_mocked_bindings(.gen_img_openai_request=function(method,url,api_key,body,timeout_secs) {
    sent[[length(sent)+1L]] <<- list(url=url,body=body)
    list(status=200L,text=jsonlite::toJSON(list(data=list(list(b64_json=openssl::base64_encode(.image_fixture())))),auto_unbox=TRUE))
  },.package="genflow")
  generate <- function(y,h,reference=NULL) gen_img("A test",service="openai",model="gpt-image-2.6-sunburst",
    model_options=list(quality="xhigh",complexity="high",output_format="png"),y=y,h=h,
    add_img=reference,persist=FALSE,directory=withr::local_tempdir())
  expect_equal(generate(2048L,1152L)$status_api,"SUCCESS")
  expect_equal(generate(3840L,2160L,ref)$status_api,"SUCCESS")
  expect_error(generate(1920L,1080L),class="genflow_validation_error")
  expect_length(sent,2)
  expect_true(endsWith(sent[[1]]$url,"/generations"))
  expect_true(endsWith(sent[[2]]$url,"/edits"))
  expect_equal(sent[[1]]$body$size,"2048x1152")
  expect_equal(sent[[2]]$body$size,"3840x2160")
  for(req in sent) {
    expect_equal(req$body$quality,"xhigh")
    expect_equal(req$body$complexity,"high")
    expect_equal(req$body$output_format,"png")
  }
})
