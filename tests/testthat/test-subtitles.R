test_that("typed subtitle tracks resolve text and preserve exact versioned scene ports", {
  cues <- list(list(id="a",input="tico",speaker="Tico",start_ms=20L,end_ms=500L),
               list(id="b",plan="p",text="Outra fala",start_ms=0L,end_ms=200L))
  expect_true(gen_block_ports("subtitles",list(cues=cues),list(tico="asset:text"))$valid)
  expect_false(gen_block_ports("subtitles",list(cues=cues),list(tico="asset:audio"))$valid)
  expect_false(gen_block_ports("subtitles",list(cues=cues),list())$valid)
  expect_equal(gen_subtitle_track(cues,inputs=list(tico="Olá"))$cues[[1]]$text,"Olá")
  expect_null(gen_subtitle_track(cues,inputs=list(tico="Olá"))$cues[[1]]$input)
  expect_error(gen_subtitle_track(cues),"entrada")
  expect_false(gen_validate_call("subtitles",list(cues=c(cues,cues)))$valid)
  bad <- cues;bad[[1]]$text<-"duas origens";bad[[2]]$end_ms<-0L
  expect_false(gen_validate_call("subtitles",list(cues=bad))$valid)
  expect_equal(gen_block_contracts("scene")$version,2L)
  expect_true(gen_block_ports("scene",inputs=list(subtitles="asset:text"),version=1L)$valid)
  expect_false(gen_block_ports("scene",inputs=list(subtitles="asset:json"),version=1L)$valid)
  expect_true(gen_block_ports("scene",inputs=list(subtitles="asset:json"),version=2L)$valid)
  expect_false(gen_block_ports("scene",inputs=list(subtitles="asset:text"),version=2L)$valid)
})
test_that("storyboard compiles shared and shot-relative speech once into a portable track",{
  speech <- list(id="one",speaker_id="cat",text="Olá",start_ms=100L,end_ms=1800L)
  short <- speech;short$end_ms<-500L
  p<-list(id="a",title="A",visual_mode="none",duration_ms=1000L)
  q<-p;q$id<-"b";q$audio_cues$dialogue<-list(short)
  scene<-list(id="s",title="Cena",shots=list(p,q),audio_cues=list(dialogue=list(speech)),subtitle_track=structure(list(),names=character()))
  story<-list(format="genflow-storyboard",schema_version=2L,title="Teste",characters=list(list(id="cat",name="Mimi")),scenes=list(scene))
  compiled<-gen_compile_storyboard(story)
  expect_true(compiled$valid)
  nodes<-compiled$document$root$body$nodes
  track<-Filter(function(n)n$type=="subtitles",nodes)[[1]]
  expect_length(track$config$cues,2L);expect_length(track$inputs,2L)
  expect_equal(sort(unlist(lapply(track$config$cues,`[[`,"plan"))),"b")
  sc<-Filter(function(n)n$type=="scene",nodes)[[1]]
  expect_equal(sc$inputs$subtitles$node,track$id)
  expect_equal(sc$contract_version,2L)
  expect_equal(sc$config$document$parts[[1]]$elements[[1]]$speech_id,sc$config$document$parts[[2]]$elements[[2]]$speech_id)
  expect_true(gen_compile_storyboard(gen_storyboard_source(compiled$document))$valid)
  story$scenes[[1]]$subtitle_track <- NULL;story$subtitle_track <- list(style=list(opacity=55L))
  inherited <- gen_compile_storyboard(story)
  expect_equal(Filter(function(n)n$type=="subtitles",inherited$document$root$body$nodes)[[1]]$config$style$opacity,55L)
  story$scenes[[1]]$subtitle_track <- list(cues=list(list(id="a",voice="one",text="Olá",start_ms=150L,end_ms=350L)))
  linked <- gen_compile_storyboard(story)
  expect_true(linked$valid)
  expect_equal(Filter(function(n)n$type=="subtitles",linked$document$root$body$nodes)[[1]]$config$cues[[1]]$voice_start_ms,50L)
})
