test_that("pi-H3 supports only the distillation schedules and independent FL2VA endpoints", {
  ids <- c("pi-h3-1.5-fl2va-q4_k_m", "pi-h3-1.5-dwd-fl2va-q4_k_m")
  for (model in ids) {
    cfg <- gen_block_configuration("gen_video", "local-native", model)
    expect_true(cfg$valid)
    props <- cfg$arguments$properties
    expect_identical(props$steps$enum, list(NULL, 2L, 4L))
    expect_equal(props$steps$default, 2)
    expect_identical(props$resolution$default, "480p")
    expect_false(props$image[["x-ui"]]$first_reference_as_scene)
    expect_false(isTRUE(props$last_image[["x-ui"]]$disabled))
    expect_match(props$resolution[["x-ui"]]$enum_labels[["480p"]],"864 × 480")
    check <- function(...) gen_validate_call("gen_video", c(list(prompt="Rain", service="local-native", model=model),list(...)))$valid
    expect_true(check())
    expect_true(check(image="one.png", steps=2L))
    expect_true(check(last_image="two.png", steps=4L))
    expect_true(check(image="one.png", last_image="two.png", duration_seconds=2L))
    expect_false(check(steps=3L))
    expect_false(check(steps=6L))
    expect_false(check(add_img="three.png"))
    expect_false(check(resolution="360p"))
    expect_false(check(negative_prompt="blur"))
    for (id in c(model, paste0("pc:12345678-1234-1234-1234-123456789abc:",model))) {
      piece <- function(...) gen_validate_call("content",list(content_type="video",source="ai",additions=list(...),
        ai=list(service="local-native",model=id,content=list(list(text="It rains.")))))
      last <- list(role="video_last_image",value=list(input="end"))
      first <- list(role="video_image",value=list(input="opening"))
      expect_true(piece(last)$valid)
      expect_true(piece(last,first)$valid)
      expect_false(piece(last,last)$valid)
      expect_false(piece(list(role="reference_image", value=list(input="ref")))$valid)
      expect_true(gen_model_inputs("local-native",id,"video.generate",c("image","last_image"))$compatible)
      for (key in c("image", "last_image")) {
        decision <- gen_model_inputs("local-native",id,"video.generate",key)
        expect_true(decision$compatible)
        expect_match(decision$blocked[[key]],"quadro inicial e um quadro final")
        expect_false(gen_model_inputs("local-native",id,"video.generate",rep(key,2L))$compatible)
      }
    }
  }
  expect_false(gen_validate_call("gen_video",list(prompt="Rain",service="local-native",
    model="wan2.2-ti2v-5b-q8_0",last_image="bad.png"))$valid)
})

test_that("pi-H3 graph keeps the selected adapter, prompt, sampler and decoder together", {
  dir <- withr::local_tempdir()
  withr::local_envvar(c(GENFLOW_SDCPP_MODELS_DIR=dir,GENFLOW_SDCPP_BIN=Sys.which("Rscript"),
    GENFLOW_SDCPP_DWD_BIN=file.path(dir,"missing")))
  for (id in c("pi-h3-1.5-fl2va-q4_k_m", "pi-h3-1.5-dwd-fl2va-q4_k_m")) {
    runtime <- genflow:::.gen_native_video_runtime(id)
    if (runtime$profile$dwd) expect_match(runtime$problem,"sd-cli-pih3-dwd")
    for (steps in c(2L,4L)) {
      work <- tempfile(tmpdir=dir)
      dir.create(work)
      file.create(file.path(work,"last.png"))
      prompt <- "Rain \"a\"\n} fn main() {"
      args <- genflow:::.gen_pih3_args(work,runtime,runtime$files,prompt,42L,c(864L,480L),124L,steps)
      expect_false(any(grepl("Rain", args)))
      script <- readLines(file.path(work,"pi.dgl"))
      var <- function(name) jsonlite::fromJSON(sub("^[^=]*= ", "", grep(paste0("^    ",name," = "),script,value=TRUE)))
      expect_identical(var("prompt"),prompt)
      expect_equal(var("schedule"), if (steps==2L) c(1,1/3,0) else c(1,5/7,3/7,1/7,0))
      expect_match(var("adapter_path"),paste0(steps,"step",if (runtime$profile$dwd) "_dwd","_adapter.safetensors"))
      expect_length(var("first_paths"),0L)
      expect_identical(var("last_paths"),"last.png")
      expect_identical(any(grepl("vae_decode(refiner, joint.features)",script,fixed=TRUE)),runtime$profile$dwd)
      expect_identical(any(grepl("result = joint.latents",script,fixed=TRUE)),runtime$profile$dwd)
      expect_equal(sum(grepl("= (pi_h3::sample_dwd|sample)\\(", script)),1L)
      expect_identical(any(grepl("dit_to_vae_latents",script)),!runtime$profile$dwd)
      expect_true(any(grepl("audio_vae_decode(",script,fixed=TRUE)))
      expect_true(any(grepl("audio = waveform",script,fixed=TRUE)))
      expect_equal(sum(grepl("video::save(",script,fixed=TRUE)),1)
      expect_true(any(grepl("weights_override = adapter_path",script)))
      expect_true(any(grepl("apply_lora",script)))
    }
  }
})

test_that("final-frame-only video keeps the last internal frame and never falls back to the standard CLI", {
  skip_on_os("windows")
  skip_if(!all(nzchar(Sys.which(c("ffmpeg","ffprobe")))))
  dir <- withr::local_tempdir()
  id <- "pi-h3-1.5-dwd-fl2va-q4_k_m"
  end <- file.path(dir, "end frame.png")
  processx::run("ffmpeg",c("-v","error","-f","lavfi","-i","color=red:s=320x180",
    "-frames:v","1","-threads","1",end))
  bin <- file.path(dir,"sd-cli-pih3-dwd")
  withr::local_envvar(c(GENFLOW_SDCPP_MODELS_DIR=dir, GENFLOW_SDCPP_BIN=file.path(dir,"no-cli"),
    GENFLOW_SDCPP_DWD_BIN=bin))
  weights <- c(genflow:::.gen_native_video_profiles[[id]]$weights, genflow:::.gen_pih3_adapter(c(2,4),TRUE))
  for (name in weights) writeLines("fake",file.path(dir,name))
  writeLines(c("#!/bin/sh","set -eu",
    "if [ \"$3\" = --list-builtins ]; then echo 'pi_h3::sample_dwd'; exit 0; fi",
    "test -f last.png && test ! -f first.png || exit 10",
    "grep -q '2step_dwd_adapter' pi.dgl",
    "grep -Fq 'vae_decode(refiner, joint.features)' pi.dgl",
    "grep -Fq 'audio = waveform' pi.dgl",
    "ffmpeg -nostdin -v error -f lavfi -i color=black:s=864x480:r=24 -f lavfi -i anoisesrc=duration=2.34:seed=15:r=32000 -ac 2 -c:a pcm_f32le -vf \"drawbox=c=white:t=fill:enable='eq(n,55)'\" -frames:v 56 -threads 1 video.avi"),bin)
  Sys.chmod(bin,"0755")
  clip <- gen_video("Rain",service="local-native",model=id,last_image=end,duration_seconds=2L,persist=FALSE)
  expect_identical(clip$status_api, "SUCCESS", info=clip$status_msg)
  expect_equal(clip$video$frames,49)
  expect_equal(clip$video$render_frames,56)
  expect_equal(clip$video$steps,2)
  expect_true(clip$video$has_audio)
  audio <- processx::run("ffprobe", c("-v","error","-select_streams","a:0","-show_entries",
    "stream=codec_name,channels,duration","-of","json",clip$response_value))
  track <- jsonlite::fromJSON(audio$stdout,simplifyVector=FALSE)$streams[[1L]]
  expect_identical(track$codec_name,"aac")
  expect_equal(track$channels,2L)
  expect_lt(abs(as.numeric(track$duration) - 49/24), 0.05)
  pixel <- file.path(dir,"pixels.gray")
  processx::run("ffmpeg",c("-v","error","-i",clip$response_value,"-vf","scale=1:1",
    "-pix_fmt","gray","-f","rawvideo","-threads","1",pixel))
  levels <- as.integer(readBin(pixel,"raw",n=100L))
  expect_lt(max(levels[1:48]),10)
  expect_gt(levels[49L],245)
  blocked <- gen_video("<lora:custom:1>",service="local-native",model=id,persist=FALSE)
  expect_identical(blocked$error$code,"video_native_setup")
  # A video-only engine must be identified before a sampling pass is launched.
  writeLines(c("#!/bin/sh", "test \"$3\" = --list-builtins || exit 11", "echo 'sample'"),bin)
  old <- gen_video("Rain",service="local-native",model=id,persist=FALSE)
  expect_identical(old$error$code, "video_native_setup")
  expect_match(old$error$params$reason, "install-wan-vulkan.sh pih3-dwd", fixed=TRUE)
})

test_that("Vulkan DWD limits are process-local and device loss is actionable", {
  skip_on_os("windows")
  skip_if(!all(nzchar(Sys.which(c("ffmpeg","ffprobe")))))
  dir <- withr::local_tempdir()
  id <- "pi-h3-1.5-dwd-fl2va-q4_k_m"
  bin <- file.path(dir, "sd-cli-pih3-dwd")
  withr::local_envvar(c(GENFLOW_SDCPP_MODELS_DIR=dir, GENFLOW_SDCPP_DWD_BIN=bin,
    GENFLOW_SDCPP_BACKEND="vulkan0", GENFLOW_SDCPP_MAX_VRAM=NA, GGML_VK_MAX_NODES_PER_SUBMIT=NA,
    OBSERVED=file.path(dir,"observed")))
  weights <- c(genflow:::.gen_native_video_profiles[[id]]$weights, genflow:::.gen_pih3_adapter(c(2,4),TRUE))
  for (name in weights) writeLines("fake",file.path(dir,name))
  writeLines(c("#!/bin/sh", "set -eu",
    "if [ \"$3\" = --list-builtins ]; then echo 'pi_h3::sample_dwd'; exit 0; fi",
    "while [ \"$1\" != --max-vram ]; do shift; done",
    "echo \"$2 ${GGML_VK_MAX_NODES_PER_SUBMIT-unset}\" >> \"$OBSERVED\"",
    "echo 'vk::DeviceLostError' >&2", "exit 1"),bin)
  Sys.chmod(bin,"0755")
  run <- function(steps) gen_video("Fog", service="local-native", model=id, steps=steps, persist=FALSE)
  expect_identical(run(4L)$error$code, "video_native_device_lost")
  expect_identical(Sys.getenv("GGML_VK_MAX_NODES_PER_SUBMIT"), "")
  expect_identical(run(2L)$error$code, "video_native_device_lost")
  withr::local_envvar(c(GENFLOW_SDCPP_BACKEND="cpu"))
  expect_identical(run(4L)$error$code, "video_native_device_lost")
  withr::local_envvar(c(GENFLOW_SDCPP_BACKEND="vulkan0", GENFLOW_SDCPP_MAX_VRAM="6", GGML_VK_MAX_NODES_PER_SUBMIT="2"))
  expect_identical(run(4L)$error$code, "video_native_device_lost")
  expect_identical(readLines(Sys.getenv("OBSERVED")), c("7 4","7 4","10 unset","6 2"))
})
