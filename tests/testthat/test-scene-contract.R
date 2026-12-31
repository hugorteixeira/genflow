test_that("scene ports, recipes and per-occurrence asset references travel together", {
  layer <- list(id="picture",name="Frame",role="image",asset_id="file",input="picture",source="picture",
    linked=TRUE,edited=list(),start_ms=0L,duration_ms=1200L,in_ms=0L,x=50L,y=50L,width=100L,volume=100L)
  part <- list(id="shot",name="Shot",minimum_ms=0L,ignored=list(),edited=list(),elements=list(layer))
  doc <- list(format="genflow-composition",schema_version=1L,layout="timed",canvas=list(width=640L,height=360L),
    ignored=list(),parts=list(part))
  expect_true(gen_validate_call("scene",list(document=doc))$valid)
  for (motion in c("pan_left", "pan_right", "pull_out", "push_in")) {
    moving <- doc
    moving$parts[[1]]$elements[[1]]$image_motion <- motion
    expect_true(gen_validate_call("scene", list(document=moving))$valid)
  }
  moving$parts[[1]]$elements[[1]]$role <- "voice"
  expect_false(gen_validate_call("scene", list(document=moving))$valid)
  moving$parts[[1]]$elements[[1]]$role <- "image"
  moving$parts[[1]]$elements[[1]]$image_motion <- "other"
  expect_false(gen_validate_call("scene", list(document=moving))$valid)
  expect_true(gen_validate_call("video.render", list(normalize_audio=TRUE))$valid)
  expect_false(gen_validate_call("video.render", list(normalize_audio="true"))$valid)
  expect_equal(gen_block_ports("scene",list(document=doc),list(picture="asset:image",voice="asset:audio"))$ports$asset,"asset:json")
  expect_false(gen_block_ports("scene",list(document=doc),list(picture="asset:json"))$valid)
  expect_false(gen_block_ports("scene",inputs=list(vote="round:image"))$valid)
  expect_false(gen_block_ports("scene",list(document=list(parts=list(2))))$valid)
  bad <- doc; bad$parts[[1]]$elements[[1]]$speed_percent <- 0
  expect_false(gen_validate_call("scene",list(document=bad))$valid)
  expect_true(gen_validate_call("subworkflow",list(workflow_id="group"),1L)$valid)
  expect_false(gen_block_ports("subworkflow",list(workflow_id="group",scene_edit=doc),exports=list(cenas="asset:json"))$valid)
  body <- list(nodes=list(list(id="a",type="output",config=list()),list(id="b",type="scene",config=list(document=doc)),
    list(id="c",type="subworkflow",config=list(workflow_id="group",scene_edit=doc))))
  mapped <- gen_remap_definition(body,"workflow",list(group="group2"),list(file="file2"))
  expect_equal(vapply(mapped$nodes,`[[`,character(1),"id"),c("a","b","c"))
  expect_equal(mapped$nodes[[2]]$config$document$parts[[1]]$elements[[1]]$asset_id,"file2")
  expect_equal(mapped$nodes[[3]]$config$scene_edit$parts[[1]]$elements[[1]]$asset_id,"file2")
  expect_equal(mapped$nodes[[3]]$config$workflow_id,"group2")

  scene_music <- list(id="bgm",name="Musica",role="music",asset_id="file",input="bgm",source="bgm",
    linked=TRUE,edited=list(),start_ms=0L,duration_ms=2000L,in_ms=0L,x=50L,y=50L,width=100L,volume=50L)
  with_scene_tracks <- c(doc,list(elements=list(scene_music)))
  expect_true(gen_validate_call("scene",list(document=with_scene_tracks))$valid)
  expect_true(gen_block_ports("scene",list(document=with_scene_tracks),list(picture="asset:image",bgm="asset:audio"))$valid)
  expect_false(gen_block_ports("scene",list(document=with_scene_tracks),list(picture="asset:image",bgm="asset:image"))$valid)
  bad_scene_tracks <- with_scene_tracks; bad_scene_tracks$elements[[1]]$volume <- 200L
  expect_false(gen_validate_call("scene",list(document=bad_scene_tracks))$valid)
  mapped2 <- gen_remap_definition(list(nodes=list(list(id="s",type="scene",config=list(document=with_scene_tracks)))),"workflow",list(),list(file="file9"))
  expect_equal(mapped2$nodes[[1]]$config$document$elements[[1]]$asset_id,"file9")
})
