test_that("local FFmpeg jobs use the remaining shared deadline without the image cap", {
  now <- 100
  budget <- .gen_video_budget(3600,function() now)
  observed <- numeric()
  local_mocked_bindings(run=function(command,args,timeout,...) {
    observed <<- c(observed,timeout)
    list(status=0L,timeout=FALSE)
  },.package="processx")
  .gen_video_ffmpeg("part",budget)
  now <- 452
  .gen_video_ffmpeg("final",budget)
  expect_equal(observed,c(3600,3248))
  now <- 3700
  error <- tryCatch(budget(),error=identity)
  expect_identical(error$diagnostic$code,"video_deadline")
  expect_identical(error$diagnostic$outcome,"failed")
})

test_that("video process timeouts survive an empty stderr without disclosing paths", {
  result <- list(status=-9L,timeout=TRUE,stderr="")
  local_mocked_bindings(run=function(...) result,.package="processx")
  check <- function() tryCatch(suppressMessages(.gen_video_ffmpeg("input",function() 779)),error=identity)$diagnostic
  value <- check()
  expect_equal(value$code,"video_process_timeout")
  expect_true(value$params$timeout)
  expect_equal(value$params$status,-9L)
  expect_match(value$message,"779")
  expect_true(gen_validate_schema(value,gen_error_catalog()$schema)$valid)
  result <- list(status=1L,timeout=FALSE,stderr="private-filename.wav failed")
  value <- check()
  expect_equal(value$code,"video_process_failed")
  expect_false(value$params$timeout)
  expect_equal(value$outcome,"failed")
  expect_true(nzchar(value$reference))
  expect_false(grepl("private-filename",jsonlite::toJSON(value,auto_unbox=TRUE)))
})
