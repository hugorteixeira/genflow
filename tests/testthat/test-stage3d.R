test_that("stage documents use stable slots, absolute keys and renderable geometry", {
  geometry <- gen_3d_schema("geometry")$default
  expect_true(gen_validate_3d(geometry,"geometry")$valid)
  geometry$parts[[1]]$parent <- geometry$parts[[1]]$id
  expect_false(gen_validate_3d(geometry,"geometry")$valid)
  stage <- gen_3d_schema("stage")$default
  expect_true(gen_validate_3d(stage)$valid)
  stage$camera[[2]] <- stage$camera[[1]]
  expect_false(gen_validate_3d(stage)$valid)
  stage$camera[[2]]$time_ms <- stage$duration_ms
  stage$camera[[2]]$target_m <- stage$camera[[2]]$position_m
  expect_false(gen_validate_3d(stage)$valid)
  stage$camera <- stage$camera[1L]
  stage$width <- 637L
  expect_false(gen_validate_3d(stage)$valid)
})

test_that("two edits of one shared 3D character compile to independent film guides", {
  stage <- gen_3d_schema("stage")$default
  stage$instances <- list(list(id="performer",model="ana",height_m=1.6,
    keyframes=list(list(time_ms=0L,position_m=list(0,0,0),rotation_deg=list(0,0,0)))))
  shot <- function(id)list(id=id,title=id,duration_ms=stage$duration_ms,visual_mode="image",stage=stage)
  s <- list(format="genflow-storyboard",schema_version=2L,title="Film",
    characters=list(list(id="ana",name="Ana",geometry=gen_3d_schema("geometry")$default)),
    scenes=list(list(id="room",title="Room",shots=list(shot("wide"),shot("close")))))
  compiled <- gen_compile_storyboard(s,check_capabilities=FALSE)
  expect_true(compiled$valid,info=jsonlite::toJSON(compiled$errors,auto_unbox=TRUE))
  if(!compiled$valid)return()
  nodes <- compiled$document$root$body$nodes
  by_type <- function(type) Filter(function(n)n$type==type,nodes)
  stages <- by_type("stage3d.edit")
  expect_length(by_type("model3d.generate"),1L)
  expect_length(stages,2L)
  expect_identical(stages[[1]]$inputs$ana,stages[[2]]$inputs$ana)
  for(n in stages)expect_true(any(vapply(nodes,function(v)identical(v$inputs$guide_frame$node,n$id),logical(1))))
  scene <- by_type("scene")[[1L]]
  expect_false(any(vapply(scene$inputs,function(ref)ref$node %in% vapply(stages,`[[`,character(1),"id"),logical(1))))
})

test_that("a visual model consumes only the guide supported by its advertised video route", {
  shot <- list(id="wide",title="Wide",duration_ms=3000L,stage=gen_3d_schema("stage")$default)
  s <- list(format="genflow-storyboard",schema_version=2L,title="Routes",
    profiles=list(video=list(service="openrouter",model="bytedance/seedance-2.0")),
    scenes=list(list(id="room",title="Room",shots=list(shot))))
  visual <- function(board) {
    b <- gen_compile_storyboard(board,check_capabilities=FALSE)
    expect_true(b$valid,info=jsonlite::toJSON(b$errors,auto_unbox=TRUE))
    Filter(function(n)identical(n$config$content_type,"video"),b$document$root$body$nodes)[[1L]]
  }
  expect_equal(visual(s)$inputs$guide_clip$port,"clip")
  s$profiles$video$model <- "google/veo-3.1"
  expect_equal(visual(s)$inputs$quadro$port,"asset")
  s$profiles$video <- list(service="fal",model="fal-ai/kling-video/ai-avatar/v2/standard")
  v <- visual(s)
  expect_null(v$config$ai$model)
  expect_match(v$notes,"insumos adicionais")
})
