storyboard_fixture <- function() {
  shot <- function(id) list(id=id,titulo=id,duracao_ms=4000L)
  list(format="genflow-storyboard",schema_version=1L,titulo="Demo",legendas=TRUE,
    elenco=list(list(id="ana",nome="Ana",voz="Voz calma")),
    cenas=list(list(id="ponte",titulo="A travessia",planos=list(shot("margem"),shot("ponte")),
      falas=list(list(id="oi",quem="ana",texto="Chegamos.",interpretacao="Aliviada",
        inicio_ms=3500L,fim_ms=4700L)),
      musicas=list(list(id="cordas",nome="Cordas",direcao="Viola suave",inicio_ms=2800L,
        fim_ms=7300L,volume_pct=25L,recorte_ms=1000L,fade_in_ms=1700L,fade_out_ms=200L)))))
}

test_that("native music and repeated effects derive source lengths from cue timing", {
  s <- storyboard_fixture()
  s$perfis <- list(musica = list(servico = "local-native", modelo = "stable-audio-3-medium"),
    efeito = list(servico = "local-native", modelo = "moss-soundeffect-v2.0"))
  s$cenas[[1]]$musicas[[1]] <- list(id = "m", nome = "Intro", direcao = "Flauta",
    inicio_ms = 200L, fim_ms = 800L)
  s$cenas[[1]]$efeitos <- list(list(id = "asas", nome = "Asas", direcao = "Bird wings",
    entradas = list(list(id = "a", inicio_ms = 0L, fim_ms = 300L),
      list(id = "b", inicio_ms = 4100L, fim_ms = 5250L, recorte_ms = 80L))))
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
  authored$arquivos <- list(list(id="tomada",tipo="video",sha256=strrep("a",64)))
  authored$cenas[[1]]$planos[[1]]$arquivo_aprovado <- "tomada"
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
  expect_length(s$edicoes$alteracoes,1L)
  expect_false(grepl("id-local|1987",jsonlite::toJSON(s,auto_unbox=TRUE)))
  rebuilt <- gen_compile_storyboard(s)
  expect_true(rebuilt$valid)
  expect_equal(rebuilt$document$root$body$nodes[[idx]]$config$document$parts[[1]]$elements[[1]]$start_ms,125L)
  expect_equal(gen_storyboard_source(rebuilt$document),s)
})

test_that("invalid directions and references report their authored paths", {
  s <- storyboard_fixture()
  s$cenas[[1]]$falas[[1]]$quem <- "outro"
  expect_match(gen_compile_storyboard(s)$errors[[1]]$path,"/cenas/0/falas/0/quem")
  s <- storyboard_fixture(); s$cenas[[1]]$musicas[[1]]$fim_ms <- 8500L
  expect_match(gen_compile_storyboard(s)$errors[[1]]$path,"/cenas/0/musicas/0/fim_ms")
  s <- storyboard_fixture(); s$cenas[[1]]$planos[[1]]$imagem_ref <- "desconhecido"
  expect_match(gen_compile_storyboard(s)$errors[[1]]$path,"/cenas/0/planos/0/imagem_ref")
  s <- storyboard_fixture(); s$cenas[[1]]$planos[[2]]$id <- "margem"
  expect_match(gen_compile_storyboard(s)$errors[[1]]$path,"/cenas/0/planos/1/id")
})

test_that("episodes exceeding the canvas limit compile into ordered scene workflows", {
  s <- storyboard_fixture()
  s$perfis <- list(video=list(servico="replicate",modelo="google/veo-3.1-fast"),
    voz=list(servico="openai",modelo="gpt-4o-mini-tts"),musica=list(servico="elevenlabs",modelo="music_v2_5"))
  s$cenas <- lapply(seq_len(18L),function(i) { sc<-s$cenas[[1]]; sc$id<-paste0("s",i); sc })
  # 18 x (two pictures, a voice, a score and a scene) plus two = 92.
  s$cenas <- c(s$cenas,lapply(19:21,function(i) { sc<-s$cenas[[1]]; sc$id<-paste0("s",i); sc }))
  b <- gen_compile_storyboard(s,check_capabilities=FALSE)
  expect_true(b$valid)
  expect_length(b$document$resources,21)
  expect_length(b$document$root$body$nodes,23)
  expect_equal(gen_storyboard_source(b$document),s)
})
