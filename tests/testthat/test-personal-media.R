test_that("portable image and video destinations preserve their native profiles", {
  address <- "pc:12345678-1234-1234-1234-123456789abc:"
  flux <- paste0(address,"flux-3-image-klein-q8_0")
  pika <- paste0(address,"pika-h3-flex-ref2va-q4_k_m")
  native <- "local-native"
  img <- gen_block_configuration("gen_img",native,flux,resolve=TRUE,directory=withr::local_tempdir())
  expect_true(img$valid)
  expect_equal(img$arguments$properties$model_options$properties$seed$default,-1)
  for (model in c(flux,pika)) {
    op <- if (model==flux) "image.generate" else "video.generate"
    report <- gen_validate_agent_definition(list(operation=op,service=native,model=model))
    expect_true(report$valid)
    expect_equal(report$body$model,model)
    expect_false(gen_validate_call(if (model==flux) "gen_img" else "gen_video",
      list(prompt="Sea",model=model,service=native,image="start.png"))$valid)
  }
  expect_false(gen_validate_call("gen_img",list(prompt="Sea",model=flux,service=native))$valid)
  ai <- function(model,...) list(service=native,model=model,parameters=list(...),content=list(list(text="Sea")))
  piece <- function(type,model,role=NULL,...) {
    args <- list(content_type=type,source="ai",ai=ai(model,...))
    if (!is.null(role)) args$additions <- list(list(role=role,value=list(input="ref")))
    gen_validate_call("content",args)
  }
  expect_true(piece("image",flux,"reference_image",h=512L)$valid)
  expect_false(piece("image",flux,h=513L)$valid)
  expect_false(piece("image",sub(":12345678",":bad",flux))$valid)
  expect_false(piece("image",pika)$valid)
  expect_true(piece("video",pika,"video_image",resolution="480p")$valid)
  expect_false(piece("video",pika,"video_image",resolution="720p")$valid)
  expect_false(piece("video",pika)$valid)
  expect_equal(gen_block_configuration("gen_video",native,pika)$arguments$properties$steps$default,6L)
})

test_that("H3 video pieces accept the first visual reference as the scene on host and Worker", {
  address <- "pc:12345678-1234-1234-1234-123456789abc:"
  models <- c("pika-h3-flex-ref2va-q4_k_m", "minimax-h3-ref2va-pruned-q4_k_m",
              "hyperflow-h3-flash-ref2va-q4_k_m")
  ref <- list(role="reference_image",value=list(input="flux"))
  extra <- list(role="reference_image",value=list(asset="character"))
  frame <- list(role="video_image",value=list(input="frame"))
  text <- list(role="context_text",value=list(text="Soft light"))
  piece <- function(model, additions, service="local-native") {
    gen_validate_call("content",list(content_type="video",source="ai",additions=additions,
      ai=list(service=service,model=model,content=list(list(text="A sailboat moves.")))))
  }
  for (model in c(models, paste0(address,models))) {
    single <- piece(model,list(ref))
    expect_true(single$valid)
    expect_identical(single$args$ai$model,model)
    expect_identical(single$args$additions,list(list(role="video_image",value=ref$value)))
    more <- piece(model,list(text,ref,extra))
    expect_true(more$valid)
    expect_identical(more$args$additions,c(list(text),single$args$additions,list(extra)))
    expect_identical(piece(model,list(extra))$args$additions[[1]]$value,extra$value)
    explicit <- piece(model,list(ref,frame,extra))
    expect_true(explicit$valid)
    expect_identical(explicit$args$additions,list(ref,frame,extra))
    absent <- piece(model,list(text))
    expect_false(absent$valid)
    expect_equal(absent$errors[[1]]$message_key,"video_scene_image_required")
    expect_equal(absent$errors[[1]]$path,"/args/additions")
    expect_false(piece(model,list(ref,frame,frame))$valid)
    expect_false(piece(model,list(ref,list(role="video_audio",value=list(input="sound"))))$valid)
  }
  expect_true(piece(models[1],rep(list(ref),9L))$valid)
  expect_false(piece(models[1],rep(list(ref),10L))$valid)
  choices <- gen_model_choices("local-native","video.generate","add_img",directory=withr::local_tempdir())
  expect_true(all(choices$compatible[match(models,choices$model)]))
  expect_false(any(choices$needs_inputs[match(models,choices$model)]))
  for (model in c("wan2.2-ti2v-5b-q8_0","hunyuanvideo1.5-i2v-480p-cfg-q4_k_m",paste0("pc:bad:",models[1]))) {
    wrong <- piece(model,list(ref))
    expect_false(wrong$valid)
    expect_identical(wrong$args$additions,list(ref))
  }
  expect_identical(piece(models[1],list(ref),"fal")$args$additions,list(ref))
})

test_that("media discovery checks all files and limits backend selection to local devices", {
  dir <- withr::local_tempdir()
  withr::local_envvar(c(GENFLOW_SDCPP_BACKEND="vulkan0", GENFLOW_SDCPP_BIN=unname(Sys.which("Rscript")), GENFLOW_SDCPP_MAX_VRAM="10",
    GENFLOW_SDCPP_IMAGE_MODELS_DIR=dir, GENFLOW_SDCPP_MODELS_DIR=dir))
  for (path in c("unet/flux-3-image-klein-Q8_0.gguf","text_encoders/Qwen3-VL-4B-Instruct-Q4_K_M.gguf",
                 "VAE/Flux/flux2-vae.safetensors","Wan2.2-TI2V-5B-Q8_0.gguf","umt5-xxl-encoder-Q8_0.gguf")) {
    dir.create(dirname(file.path(dir,path)),recursive=TRUE,showWarnings=FALSE)
    writeLines("weights",file.path(dir,path))
  }
  for (backend in c("cpu","cuda0","vulkan0","metal0")) {
    Sys.setenv(GENFLOW_SDCPP_BACKEND=backend)
    expect_identical(gen_native_media()$models$operation,"image.generate")
  }
  writeLines("vae", file.path(dir,"wan2.2_vae.safetensors"))
  expect_equal(gen_native_media()$models$operation,c("image.generate","video.generate"))
  Sys.setenv(GENFLOW_SDCPP_BACKEND="cpu,vae=rpc")
  expect_equal(nrow(gen_native_media()$models),0L)
})
