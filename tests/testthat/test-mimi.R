test_that("Mimi fixes its recipe for local, explicit and paired voices only", {
  base <- list(text = "Oi!", service = "local-native")
  for (model in c("mimi-5", "/data/mimi-5-epocas-q8_0.gguf",
                  "C:/models/mimi-5-epocas-q8_0.gguf",
                  "pc:144f4d2b-9064-46a7-8827-9f50dadbcb24:mimi-5")) {
    args <- c(base, list(model=model))
    check <- function(...) gen_validate_call("gen_tts", utils::modifyList(args,list(...)))
    x <- check()
    expect_true(x$valid)
    expect_equal(x$args$seed,20261109L)
    expect_equal(x$args$steps,10L)
    expect_equal(x$args$model_options$cfg,2)
    expect_true(check(seed=20261109L,steps=10L,model_options=list(cfg=2))$valid)
    expect_false(check(instructions="devagar")$valid)
    expect_false(check(text=" (calm) Olá")$valid)
    expect_false(check(reference_audio="another.wav")$valid)
    expect_false(check(reference_consent=FALSE)$valid)
    expect_false(check(seed=0L)$valid)
    expect_false(check(steps=5L)$valid)
    expect_false(check(model_options=list(cfg=3))$valid)
    expect_false(check(speed=1.1)$valid)
    ui <- gen_block_configuration("gen_tts","local-native",model)$arguments
    expect_identical(ui[["x-ui"]]$voice_profile, "mimi-5")
    expect_true(ui$properties$seed[["x-ui"]]$disabled)
    expect_true(ui$properties$instructions[["x-ui"]]$disabled)
  }
  expect_true(gen_validate_call("gen_tts",c(base,list(model="voxcpm2",seed=42L,instructions="calm")))$valid)
  for (key in c("instructions","reference_audio"))
    expect_false(gen_model_inputs("local-native","mimi-5","audio.speak",key,worker=TRUE)$compatible)
})

test_that("Mimi never proceeds with incomplete or substituted files", {
  dir <- tempfile()
  dir.create(dir)
  path <- file.path(dir,"mimi-5-epocas-q8_0.gguf")
  writeBin(as.raw(1),path)
  expect_error(.gen_mimi_reference(path))
  writeBin(as.raw(1),file.path(dir,"mimi-5-epocas.wav"))
  expect_error(.gen_mimi_reference(path))
})
