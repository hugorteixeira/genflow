test_that("the picker, selected model and validator agree for all native video profiles", {
  dir <- withr::local_tempdir()
  native <- "local-native"
  pc <- "pc:12345678-1234-1234-1234-123456789abc:"
  video <- "video.generate"
  role <- c(image = "video_image", add_img = "reference_image")
  rows <- gen_model_choices(native, video, directory = dir)
  ids <- rows$model[rows$type == "Video"]
  expect_true(length(ids) >= 6L)
  for (inputs in list(character(), "image", "add_img", c("image", "add_img"),
                      rep("add_img", 9L), c("image", rep("add_img", 9L)), rep("add_img", 10L))) {
    rows <- gen_model_choices(native, video, inputs, dir)
    additions <- lapply(seq_along(inputs), function(i)
      list(role = role[[inputs[i]]], value = list(input = paste0("slot", i))))
    for (model in ids) {
      row <- rows[rows$model == model, ]
      check <- gen_model_inputs(native, model, video, inputs, directory = dir)
      expect_identical(check$compatible, row$compatible)
      expect_identical(check$needs_inputs, row$needs_inputs)
      for (id in c(model, paste0(pc, model))) {
        expect_identical(gen_model_inputs(native, id, video, inputs, directory = dir), check)
        piece <- list(content_type = "video", source = "ai", additions = additions,
                      ai = list(service = native, model = id, content = list(list(text = "Sea"))))
        verified <- gen_validate_call("content", piece)
        expect_identical(verified$valid, check$status == "ready", info = id)
        if (check$status == "ready" && length(inputs) == 9L) {
          expect_match(check$blocked$image, "9")
          expect_match(check$blocked$add_img, "9")
        }
        if (identical(check$message_key, "model_image_count")) {
          expect_identical(verified$errors[[1]]$message, check$reason)
          expect_identical(verified$errors[[1]]$path, "/args/additions")
        }
      }
    }
  }
  model <- "pika-h3-flex-ref2va-q4_k_m"
  empty <- gen_model_inputs(native, model, video, empty_inputs = "add_img", directory = dir)
  expect_identical(empty$status, "missing")
  expect_identical(empty$message_key, "model_input_empty")
  rows <- gen_model_choices(native, video, empty_inputs = "add_img", directory = dir)
  expect_true(rows$needs_inputs[rows$model == model])
})

test_that("separate video endpoints cannot be composed by unioning their roles", {
  service <- "openrouter"
  model <- "bytedance/seedance-2.0"
  check <- function(inputs) gen_model_inputs(service, model, "video.generate", inputs)
  expect_identical(check("image")$status, "ready")
  expect_identical(check("reference_clip")$status, "ready")
  expect_match(check("image")$blocked$reference_clip, "quadro e clipe")
  expect_match(check("reference_clip")$blocked$image, "quadro e clipe")
  expect_null(check("reference_clip")$blocked$reference_sound)
  expect_identical(check("reference_sound")$status, "missing")
  conflict <- check(c("image", "reference_clip"))
  expect_identical(conflict$status, "incompatible")
  result <- gen_validate_call("gen_video", list(service = service, model = model, prompt = "Sea",
                                                reference_clip = "clip.mp4", image = "frame.png"))
  expect_false(result$valid)
  expect_identical(result$errors[[1L]]$message, conflict$reason)
  expect_identical(result$errors[[1L]]$message_key, "model_input_conflict")
  kling <- gen_model_inputs("fal", "kling/v4/video-to-video/edit", "video.generate")
  expect_identical(kling$reason, "Requer vídeo para editar ou clipe.")
  expect_null(kling$blocked$source_video)
  expect_null(kling$blocked$reference_clip)
})

test_that("specific requirements survive diagnostic normalization and never echo arbitrary input", {
  avatar <- "fal-ai/kling-video/ai-avatar/v2/standard"
  check <- gen_model_inputs("fal", avatar, "video.generate", "image")
  expect_identical(check$status, "missing")
  expect_identical(check$missing, list("audio"))
  piece <- list(content_type = "video", source = "ai", additions = list(
    list(role = "video_image", value = list(input = "in"))),
    ai = list(service = "fal", model = avatar, content = list(list(text = "Sea"))))
  errors <- gen_validate_call("content", piece)$errors
  expect_length(errors, 1L)
  expect_identical(errors[[1L]]$code, "unsupported_model_inputs")
  expect_identical(errors[[1L]]$path, "/args/additions")
  expect_identical(gen_diagnostic(errors[[1L]])$message, "Requer fala.")
  expect_identical(gen_model_inputs("fal", avatar, "video.generate", c("image", "audio"))$status, "ready")
  arbitrary <- gen_model_match("fal", avatar, "video.generate", "untrusted-file-name")
  expect_false(grepl("untrusted-file-name", arbitrary$reason, fixed = TRUE))
})

test_that("image generation, speech aliases and unconfirmed LLMs use the same input status", {
  root <- withr::local_tempdir()
  write.csv(data.frame(service = "llamacpp", model = "legacy", type = "Vision"),
            file.path(root, "llamacpp.csv"), row.names = FALSE)
  check <- gen_model_inputs("llamacpp", "legacy", "text.generate", "add_img", directory = root)
  expect_identical(check$status, "unverified")
  expect_true(is.na(check$compatible))
  check <- gen_model_inputs("fal", "fal-ai/flux-2/edit", "image.generate", rep("add_img", 4L))
  expect_identical(check$status, "ready")
  expect_match(check$blocked$add_img, "4")
  expect_identical(gen_model_inputs("fal", "fal-ai/flux-2/edit", "image.generate",
    rep("add_img", 5L))$status, "incompatible")
  address <- "pc:12345678-1234-1234-1234-123456789abc:mimi"
  expect_identical(gen_model_inputs("local-native", address, "audio.speak")$status, "ready")
  expect_identical(gen_model_inputs("local-native", address, "audio.speak", "reference_audio")$status, "incompatible")
  expect_identical(gen_model_inputs("local-native", "alias", "audio.transcribe", worker = TRUE)$status, "missing")
  expect_identical(gen_model_inputs("local-native", "alias", "audio.transcribe", "audio", worker = TRUE)$status, "ready")
})
