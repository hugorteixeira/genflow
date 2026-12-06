decoupage_example <- function() jsonlite::read_json(system.file("storyboard","v2","example.json",package="genflow",mustWork=TRUE))

test_that("the direction, scene, review and repair contracts describe exactly what the model sees", {
  x <- decoupage_example()
  s <- x$screenplay; d <- x$direction; sc <- x$scenes[[1L]]
  for (stage in c("direction","scene","review","repair")) {
    schema <- gen_decoupage_schema(stage)
    expect_true(gen_check_schema(schema)$valid)
    prompt <- gen_decoupage_prompt(s,stage,d,sc$id,sc,findings=x$review$findings)
    sections <- strsplit(prompt,"\nOUTPUT JSON SCHEMA\n",fixed=TRUE)[[1L]]
    actual <- strsplit(sections[[2L]],"\nEXAMPLE OUTPUT",fixed=TRUE)[[1L]][[1L]]
    expect_equal(jsonlite::parse_json(actual),schema)
    expect_match(prompt,"AUTHOR DATA",fixed=TRUE)
    result <- switch(stage,direction=d,review=x$review,sc)
    check <- gen_validate_decoupage_stage(result,s,stage,d,sc$id,sc)
    expect_true(check$valid,info=as.character(jsonlite::toJSON(check$errors,auto_unbox=TRUE)))
  }
  prompt <- gen_decoupage_prompt(s,"scene",d,"platform",previous_scene=sc)
  data <- gen_parse_json(strsplit(prompt,"\nAUTHOR DATA\n",fixed=TRUE)[[1L]][[2L]])
  expect_equal(data$previous_scene$exit_state,sc$exit_state)
  expect_identical(data$source_scene$id,"platform")
  expect_null(data$screenplay)
  other <- d; other$characters[[1L]]$image_ref <- "unknown"
  expect_false(gen_validate_decoupage_stage(other,s,"direction")$valid)
  expect_true(gen_validate_decoupage_stage(other,s,"direction",production=list(assets=list(
    list(id="unknown",kind="image",sha256=strrep("b",64L)))))$valid)
  other <- d; other$characters[[1L]]$model_views <- list(back="rear")
  invalid <- gen_validate_decoupage_stage(other,s,"direction")
  expect_true(any(vapply(invalid$errors,function(e)identical(e$path,"/characters/0/model_views/back"),logical(1))))
  expect_true(gen_validate_decoupage_stage(other,s,"direction",production=list(assets=list(
    list(id="rear",kind="image",sha256=strrep("b",64L)))))$valid)
})

test_that("an assembled film keeps dialogue, source identities, sound perspective and reveal timing", {
  x <- decoupage_example()
  s <- x$screenplay; d <- x$direction; scenes <- x$scenes
  board <- gen_assemble_storyboard(s,d,scenes)
  check <- function(b) gen_validate_decoupage(b,s)$valid
  expect_true(check(board))
  expect_false(gen_validate_decoupage(board,within(s,{title <- "Other version"}))$valid)
  bad <- board; bad$schema_version <- 1L; expect_false(gen_compile_storyboard(bad)$valid)
  bad <- board; bad$scenes <- rev(bad$scenes); expect_false(check(bad))
  bad <- board; bad$scenes[[1]]$id <- "unknown"; expect_false(check(bad))
  bad <- x$review; bad$findings[[1]]$shot_id <- NULL
  expect_true(gen_validate_decoupage_stage(bad,s,"review",d,"hall",list(raw_scene_output="{"))$valid)
  bad <- board; bad$scenes[[1]]$audio_cues$dialogue[[1]]$text <- "Go."; expect_false(check(bad))
  bad <- board; bad$scenes[[1]]$audio_cues$dialogue[[1]]$speaker_id <- "conductor"; expect_false(check(bad))
  bad <- board; bad$scenes[[1]]$shots[[1]]$audio_cues$dialogue <- bad$scenes[[1]]$audio_cues$dialogue; expect_false(check(bad))
  bad <- board; bad$scenes[[1]]$audio_cues$effects <- NULL; expect_false(check(bad))
  bad <- board; bad$scenes[[1]]$shots[[1]]$source_refs[[1]]$element_id <- "whistle"; expect_false(check(bad))
  bad <- board; bad$scenes[[1]]$shots[[1]]$blocking[[1]]$character_id <- "conductor"; expect_false(check(bad))
  bad <- board; bad$scenes[[2]]$shots[[1]]$blocking <- bad$scenes[[2]]$shots[[1]]$performances <- list()
  expect_false(gen_validate_decoupage_stage(bad$scenes[[2]],s,"scene",d,"platform")$valid)
  bad <- board; bad$scenes[[1]]$shots[[1]]$visual_mode <- "image"; expect_false(check(bad))
  bad <- board; bad$scenes[[1]]$shots[[1]]$performances[[1]]$end_ms <- 9000; expect_false(check(bad))
  compiled <- gen_compile_storyboard(board,check_capabilities=FALSE)
  expect_true(compiled$valid); expect_false(compiled$ready)
  nodes <- compiled$document$root$body$nodes
  first <- Filter(function(n)startsWith(n$id,"quadro_"),nodes)[[1L]]
  video <- Filter(function(n)startsWith(n$id,"visual_"),nodes)[[1L]]
  first_text <- first$config$ai$content[[1L]]$text
  video_text <- video$config$ai$content[[1L]]$text
  expect_false(grepl(scenes[[1]]$shots[[1]]$closing_frame,first_text,fixed=TRUE))
  expect_false(grepl("conductor",tolower(first_text),fixed=TRUE))
  expect_match(video_text,scenes[[1]]$shots[[1]]$closing_frame,fixed=TRUE)
  expect_equal(video$inputs$quadro$node,first$id)
  archived <- compiled$document
  archived$root$body$storyboard$schema_version <- 1L
  expect_false(gen_validate_structure(archived,purpose="authoring",check_capabilities=FALSE)$valid)
  expect_true(gen_check_schema(gen_storyboard_schema())$valid)
  expect_length(Filter(function(n)startsWith(n$id,"location_reference_"),nodes),1L)
})

test_that("distributed scene workflows consume the same project reference once", {
  x <- decoupage_example()
  shot <- x$scenes[[1]]$shots[[1]]
  board <- list(format="genflow-storyboard",schema_version=2L,title="Long series",characters=x$direction$characters,locations=x$direction$locations,
    scenes=lapply(seq_len(20L),function(i) {
      list(id=paste0("scene",i),title="Station",location_ref="gate",
        shots=lapply(seq_len(3L),function(j) {p <- shot; p$id <- paste0("shot",j); p}))
    }))
  draft <- gen_compile_storyboard(board,check_capabilities=FALSE)
  expect_true(draft$valid)
  expect_false(draft$ready)
  expect_length(draft$document$resources,0L)
  board$profiles <- list(image=list(service="fixture",model="image"),video=list(service="fixture",model="video"))
  r <- gen_compile_storyboard(board,check_capabilities=FALSE)
  expect_true(r$valid,info=as.character(jsonlite::toJSON(utils::head(r$errors,2L),auto_unbox=TRUE)))
  expect_length(r$document$resources,20L)
  root <- r$document$root$body$nodes
  calls <- Filter(function(n)n$type=="subworkflow",root)
  expect_length(calls,20L)
  expect_equal(names(calls[[1]]$inputs),names(calls[[20]]$inputs))
  expect_true(all(vapply(r$document$resources,function(w) any(vapply(w$body$nodes,function(n)n$type=="input",logical(1))),logical(1))))
})

