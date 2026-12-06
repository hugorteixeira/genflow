storyboard_fixture <- function() {
  shot <- function(id) list(id=id,title=id,duration_ms=4000L)
  list(format="genflow-storyboard",schema_version=2L,title="Demo",subtitles=TRUE,
    characters=list(list(id="ana",name="Ana",voice="Voz calma")),
    scenes=list(list(id="ponte",title="A travessia",shots=list(shot("margem"),shot("ponte")),
      audio_cues=list(dialogue=list(list(id="oi",speaker_id="ana",text="Chegamos.",delivery="Aliviada",
        start_ms=3500L,end_ms=4700L)),
      music=list(list(id="cordas",name="Cordas",direction="Viola suave",start_ms=2800L,
        end_ms=7300L,volume_pct=25L,trim_ms=1000L,fade_in_ms=1700L,fade_out_ms=200L))))))
}

test_that("native music and repeated effects derive source lengths from cue timing", {
  s <- storyboard_fixture()
  s$profiles <- list(music = list(service = "local-native", model = "stable-audio-3-medium"),
    sfx = list(service = "local-native", model = "moss-soundeffect-v2.0"))
  s$scenes[[1]]$audio_cues$music[[1]] <- list(id = "m", name = "Intro", direction = "Flauta",
    start_ms = 200L, end_ms = 800L)
  s$scenes[[1]]$audio_cues$effects <- list(list(id = "asas", name = "Asas", direction = "Bird wings",
    occurrences = list(list(id = "a", start_ms = 0L, end_ms = 300L),
      list(id = "b", start_ms = 4100L, end_ms = 5250L, trim_ms = 80L))))
  result <- gen_compile_storyboard(s)
  expect_true(result$valid)
  ai <- function(kind) Filter(function(n) identical(n$config$content_type, kind),
    result$document$root$body$nodes)[[1L]]$config$ai
  expect_equal(ai("music")$parameters$duration_seconds, 3)
  expect_equal(ai("sfx")$parameters$duration_seconds, 1.3)
  expect_identical(ai("sfx")$model, "moss-soundeffect-v2.0")
  expect_equal(gen_storyboard_source(result$document), s)
})

test_that("the portable storyboard builds one voice and one score across cuts", {
  s <- storyboard_fixture()
  r <- gen_compile_storyboard(s)
  expect_true(r$valid)
  expect_false(r$ready)
  b <- r$document
  nodes <- b$root$body$nodes
  expect_false(any(vapply(nodes,function(x)!is.null(x$position),logical(1))))
  expect_length(Filter(function(x) identical(x$config$content_type,"voice"),nodes),1L)
  sc <- Filter(function(n)n$type=="scene",nodes)[[1]]
  tracks <- function(plan,role) Filter(function(t) t$role==role,sc$config$document$parts[[plan]]$elements)[[1]]
  a <- tracks(1,"music"); z <- tracks(2,"music")
  expect_equal(c(a$start_ms,a$duration_ms,a$in_ms,z$start_ms,z$duration_ms,z$in_ms),c(2800,1200,1000,0,3300,2200))
  expect_equal(z$audio_fades$in_offset_ms,1200)
  expect_equal(sc$inputs[[a$input]],sc$inputs[[z$input]])
  expect_equal(c(tracks(2,"voice")$in_ms,tracks(2,"voice")$duration_ms),c(500,700))
  expect_equal(tracks(2,"caption")$text,"Chegamos.")
  expect_equal(gen_storyboard_source(b),s)
  json <- as.character(jsonlite::toJSON(s,auto_unbox=TRUE))
  expect_true(gen_validate_structure(json,purpose="authoring")$valid)
  m <- gen_materialize_structure(json,purpose="authoring")
  expect_true(m$valid)
  expect_equal(vapply(m$document$root$body$nodes,`[[`,character(1),"id"),vapply(nodes,`[[`,character(1),"id"))
  expect_equal(gen_compile_storyboard(s)$document,b)
})

test_that("source records manual editorial changes without canvas placement", {
  authored <- storyboard_fixture()
  authored$assets <- list(list(id="tomada",kind="video",sha256=strrep("a",64)))
  authored$scenes[[1]]$shots[[1]]$approved_asset <- "tomada"
  b <- gen_compile_storyboard(authored)$document
  b$root$body <- gen_remap_definition(b$root$body,"workflow",list(),list(tomada="id-local"))
  b$assets[[1]]$key <- "id-local"
  idx <- which(vapply(b$root$body$nodes,function(n)n$type=="scene",logical(1)))
  b$root$body$nodes[[idx]]$position <- list(x=1987,y=123)
  track <- b$root$body$nodes[[idx]]$config$document$parts[[1]]$elements[[1]]
  expect_identical(track$asset_id,"id-local")
  expect_false(track$linked)
  b$root$body$nodes[[idx]]$config$document$parts[[1]]$elements[[1]]$start_ms <- 125L
  s <- gen_storyboard_source(b)
  expect_length(s$edits$changes,1L)
  expect_false(grepl("id-local|1987",jsonlite::toJSON(s,auto_unbox=TRUE)))
  rebuilt <- gen_compile_storyboard(s)
  expect_true(rebuilt$valid)
  expect_equal(rebuilt$document$root$body$nodes[[idx]]$config$document$parts[[1]]$elements[[1]]$start_ms,125L)
  expect_equal(gen_storyboard_source(rebuilt$document),s)
})

test_that("invalid directions and references report their authored paths", {
  s <- storyboard_fixture()
  s$scenes[[1]]$audio_cues$dialogue[[1]]$speaker_id <- "outro"
  expect_match(gen_compile_storyboard(s)$errors[[1]]$path,"/scenes/0/audio_cues/dialogue/0/speaker_id")
  s <- storyboard_fixture(); s$scenes[[1]]$audio_cues$music[[1]]$end_ms <- 8500L
  expect_match(gen_compile_storyboard(s)$errors[[1]]$path,"/scenes/0/audio_cues/music/0/end_ms")
  s <- storyboard_fixture(); s$scenes[[1]]$shots[[1]]$image_ref <- "desconhecido"
  expect_match(gen_compile_storyboard(s)$errors[[1]]$path,"/scenes/0/shots/0/image_ref")
  s <- storyboard_fixture(); s$scenes[[1]]$shots[[2]]$id <- "margem"
  expect_match(gen_compile_storyboard(s)$errors[[1]]$path,"/scenes/0/shots/1/id")
})

test_that("episodes exceeding the canvas limit compile into ordered scene workflows", {
  s <- storyboard_fixture()
  s$profiles <- list(video=list(service="replicate",model="google/veo-3.1-fast"),
    voice=list(service="openai",model="gpt-4o-mini-tts"),music=list(service="elevenlabs",model="music_v2_5"))
  s$scenes <- lapply(seq_len(18L),function(i) { sc<-s$scenes[[1]]; sc$id<-paste0("s",i); sc })
  # 18 x (two pictures, a voice, a score and a scene) plus two = 92.
  s$scenes <- c(s$scenes,lapply(19:21,function(i) { sc<-s$scenes[[1]]; sc$id<-paste0("s",i); sc }))
  b <- gen_compile_storyboard(s,check_capabilities=FALSE)
  expect_true(b$valid)
  expect_length(b$document$resources,21)
  expect_length(b$document$root$body$nodes,23)
  expect_equal(gen_storyboard_source(b$document),s)
})
