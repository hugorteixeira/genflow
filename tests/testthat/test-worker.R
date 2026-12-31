test_that("worker credentials stay on the selected origin", {
  expect_identical(.worker_origin("https://studio.example.org/"), "https://studio.example.org")
  expect_identical(.worker_origin("http://127.0.0.1:8100"), "http://127.0.0.1:8100")
  for (x in c("http://example.org", "https://name@example.org", "https://example.org/path",
              "https://example.org?key", "file:///tmp/config")) expect_error(.worker_origin(x))
  withr::local_options(list(genflow.worker_file = tempfile()))
  expect_error(gen_worker_targets(), "gen_worker_connect")
})

test_that("a missing remote model never falls through to a different target or vendor", {
  calls <- list()
  testthat::local_mocked_bindings(.worker_call = function(path, body = list(), ...) {
    calls[[length(calls)+1L]] <<- c(list(path = path),body)
    if (path == "user/view") {
      return(list(defaults = list(image.generate = "gpu1"), devices = list(
        list(id = "gpu1", data = list(list(id = "model1", operation = "image.generate"))),
        list(id = "gpu2", data = list(list(id = "model2", operation = "audio.transcribe"))))))
    }
    list(id = "job1")
  })
  expect_length(gen_worker_targets("image.generate"), 1L)
  expect_error(gen_worker_submit("image.generate", "model1", "gpu2", text="tree"), "does not offer")
  expect_error(gen_worker_submit("image.generate", "model1", "modal", text="tree"), "does not offer")
  expect_true(all(vapply(calls, function(x) x$path == "user/view", logical(1))))
  id <- gen_worker_submit("image.generate", "model1", text="tree", anonymous=TRUE)
  expect_identical(id, "job1")
  last <- calls[[length(calls)]]
  expect_identical(last$target, "gpu1")
  expect_true(last$anonymous)
  expect_identical(last$path, "user/submit")
  expect_error(gen_worker_decide(id,"redirect"))
})
