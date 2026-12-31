test_that("Modal Wan is an image to video route with explicit supported choices", {
  withr::local_options(list(genflow.models_dir = tempfile()))
  base <- list(prompt = "A person walks.", service = "modal", image = "x.png")
  checked <- gen_validate_call("gen_video", base)
  expect_true(checked$valid)
  expect_identical(checked$args$model, "wan2.2-i2v-a14b-lightx2v-720p")
  expect_true(gen_capabilities("modal")$modalities[["video"]])
  expect_identical(gen_model_choices("modal", "video.generate", "image")$model, checked$args$model)
  expect_true(gen_validate_call("gen_video", c(base, list(duration_seconds = 5L,
     resolution = "720p", aspect_ratio = "16:9")))$valid)
  for (bad in list(list(model = "other"), list(audio = "a.wav"), list(steps = 30L),
                   list(resolution = "480p"), list(aspect_ratio = "9:16"), list(duration_seconds = 3L))) {
    expect_false(gen_validate_call("gen_video", c(base, bad))$valid, info = names(bad))
  }
  expect_false(gen_validate_call("gen_video", base[1:2])$valid)
  expect_error(gen_video_poll(list(schema_version = 1L, id = "wrong", service = "modal",
                                   model = checked$args$model)), "Invalid video receipt")
})

test_that("Modal polling and download preserve the call id, without resubmission", {
  skip_if(!nzchar(Sys.which("ffmpeg")) || !nzchar(Sys.which("ffprobe")))
  withr::local_options(list(genflow.models_dir = tempfile()))
  d <- withr::local_tempdir()
  image <- file.path(d, "frame.png")
  processx::run("ffmpeg", c("-v", "error", "-f", "lavfi", "-i", "color=blue:s=64x64",
                             "-frames:v", "1", "-threads", "1", image))
  calls <- character()
  call_id <- "fc-aaaaaaaaaaaaaaaaaaaaaa"
  testthat::local_mocked_bindings(.gen_modal_call = function(action, args, timeout) {
    calls <<- c(calls, action)
    if (action == "submit") {
      expect_identical(readLines(args[2], warn = FALSE), "A person walks.")
      return(list(id = call_id))
    }
    expect_identical(args[1], call_id)
    if (action == "poll") return(list(state = if (length(calls) == 2L) "pending" else "ready"))
    processx::run("ffmpeg", c("-v", "error", "-f", "lavfi", "-i", "color=blue:s=1280x720:r=16",
      "-frames:v", "81", "-threads", "1", "-c:v", "libx264", "-preset", "ultrafast", args[2]))
    list(stats = list(wall_seconds = 20))
  }, .package = "genflow")
  receipt <- gen_video_submit("A person walks.", image, service = "modal")
  expect_identical(names(receipt), c("schema_version", "service", "model", "id"))
  expect_identical(gen_video_poll(receipt)$state, "pending")
  ready <- gen_video_poll(receipt)
  expect_identical(ready$state, "ready")
  result <- gen_video_collect(ready$receipt, directory = d)
  expect_identical(result$status_api, "SUCCESS")
  expect_identical(result$usage$compute$wall_seconds, 20)
  expect_identical(result$video_receipt$id, call_id)
  expect_identical(calls, c("submit", "poll", "poll", "collect"))
})
