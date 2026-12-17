test_that("provider tasks and modalities translate without using the model name", {
  expect_setequal(.gen_task_tags(c("text_to_image", "text-to-video", "text-to-3d", "text-classification")),
                  c("image.generate", "video.generate", "model3d.generate", "classification"))
  expect_identical(.gen_gemini_tags(list(supportedGenerationMethods = "createDecision")), "decision")
  expect_length(.gen_gemini_tags(list(supportedGenerationMethods = "generateContent")), 0L)
  expect_setequal(.gen_gemini_tags(list(supportedGenerationMethods = "generateContent",
    inputModalities = c("TEXT", "IMAGE"), outputModalities = "IMAGE", thinking = TRUE)),
    c("image.generate", "image.edit", "reasoning"))
  meta <- list(input_modalities = list("image"), output_modalities = list("image"))
  expect_setequal(.gen_discovered_features(meta, "local"), c("image.generate", "image.edit", "nonchat"))
  for (service in c("together", "llamacpp", "qwencloud")) {
    f <- .gen_discovered_features(list(task="decision", output_modalities="text"), service)
    expect_setequal(f, c("decision", "nonchat"))
  }
  for (service in c("qwencloud","gemini")) {
    id <- if (service == "gemini") "gemini-decision-1" else "decision-model"
    r <- gen_capabilities(service, id, directory=withr::local_tempdir())$model_record
    expect_true("decision" %in% r$tags)
    expect_false("reasoning" %in% r$tags)
    expect_length(r$operations, 0L)
  }
})

test_that("discovery retains distinct features of every endpoint for the same request ID", {
  root <- withr::local_tempdir()
  row <- list(id="test/a", supported_tasks=list("generate","extend","edit"),
              input_modalities=list(list(type="image")), output_modalities=list(list(type="video")))
  .gen_catalog_write(list(.gen_openrouter_row(row,"videos/models"),
    .gen_openrouter_row(list(id=row$id, supported_parameters=list(output_format=list(values="svg"))),
                         "images/models")), "openrouter",root)
  m <- gen_models("openrouter",root,TRUE)
  expect_equal(nrow(m),1L)
  expect_setequal(m$tags[[1]], c("video.generate","video.edit","video.extend","image.generate"))
  expect_length(m$operations[[1]],0L)
  expect_false(gen_model_match("openrouter",row$id,"image.generate",directory=root)$compatible)
  expect_false(gen_model_match("openrouter",row$id,"video.generate",directory=root)$compatible)
  suppressMessages(capture.output(v <- gen_show_models(type="video.extend", directory=root)))
  expect_identical(v$model, row$id)
  expect_identical(.gen_openrouter_tags(list(upscale_factor=list(2L)), "videos/models"), "video.upscale")
})

test_that("catalog schema evidence never enables an unqualified request", {
  root <- withr::local_tempdir()
  input <- list(properties=list(image=list(type="string"),extra=list(type="number")),
                required=list("image","extra"))
  output <- list(type="array",items=list(type="string",format="uri"))
  example <- list("https://example.invalid/preview.png?secret=do-not-store")
  routes <- .gen_schema_media("replicate","provider/opaque",input,output,example=example)
  row <- .gen_catalog_row("replicate","provider/opaque","Unknown","",routes)
  expect_false(grepl("do-not-store",row$routes))
  .gen_catalog_write(list(row),"replicate",root)
  x <- gen_capabilities("replicate","provider/opaque",directory=root)$model_record
  expect_identical(x$tags,"image.edit")
  expect_identical(unname(x$tag_sources),"replicate.openapi")
  expect_length(x$operations,0L)
  expect_false(gen_model_match("replicate",x$model,"image.generate","add_img",directory=root)$compatible)
  expect_length(.gen_schema_tags(input,output,NULL,NULL),0L)
  expect_length(.gen_schema_tags(input,output,c(example,"https://example.invalid/sound.wav"),NULL),0L)
  expect_identical(.gen_schema_tags(input,output,NULL,"text-to-video"),"video.generate")
  expect_identical(.gen_schema_tags(input,output,NULL,"image-to-3d"),"model3d.generate")
  expect_identical(.gen_schema_tags(input,output,NULL,"speech-to-text"),"audio.transcribe")
  it <- list(type="array",items=list(type="string"),"x-cog-array-type"="iterator")
  chat <- list(properties=list(prompt=list(),max_tokens=list(),images=list()))
  expect_setequal(.gen_schema_tags(chat,it,NULL,NULL),c("text.generate","vision"))
})

test_that("a fresh decision model is indexed by method and cannot become a text choice", {
  root <- withr::local_tempdir()
  withr::local_envvar(c(GOOGLE_API_KEY="fixture"))
  testthat::local_mocked_bindings(GET=function(...)list(), status_code=function(...)200L,
    content=function(...) list(models=list(list(name="models/example-7",
      supportedGenerationMethods=list("createDecision")))),.package="httr")
  gen_update_models("gemini",root,verbose=FALSE,fail_on_error=TRUE)
  x <- gen_models("gemini",root,TRUE)
  expect_identical(x$tags[[1]],"decision")
  expect_identical(x$type,"Decision")
  expect_identical(gen_capabilities("gemini","example-7",directory=root)$model_record$tags, x$tags[[1]])
  expect_false(gen_model_match("gemini","example-7","text.generate",directory=root)$compatible)
})

test_that("compatible catalogs preserve mixed modalities and ignore unsupported features", {
  root <- withr::local_tempdir()
  models <- list(list(id="provider,a",type="image"),list(id="b",type="video"),
    list(id="c",task="text-classification",output_modalities=list("text")),
    list(id="d",input_modalities=list("text","image"),output_modalities=list("text"),
         capabilities=list(internal_id=TRUE,tools=TRUE)),
    list(id="e",capabilities=list(decision=TRUE)),list(id="f",type="rerank"))
  payload <- NULL
  testthat::local_mocked_bindings(GET=function(...) structure(list(url="http://localhost/v1/models",
    headers=list("content-type"="application/json"), status_code=200L,
    content=charToRaw(jsonlite::toJSON(payload,auto_unbox=TRUE))),class="response"),.package="httr")
  for (envelope in list(models,list(data=models),list(models=models))) {
    payload <- envelope
    .update_models_openai_compat(root, FALSE, "together", "Together", "fixture", "http://localhost")
    m <- gen_models("together",root,TRUE)
    expect_identical(m$model[[1]],"provider,a")
    expect_identical(unclass(m$tags),list("image.generate","video.generate","classification",
      c("text.generate","vision","tools"),"decision","rerank"))
    expect_identical(m$model[lengths(m$operations)>0],"d")
  }
})
