test_that('video contracts expose real typed inputs and reject unqualified endpoints', {
  c <- gen_block_contracts('gen_video')
  expect_identical(c$studio$execution,'remote')
  expect_true(gen_capabilities('fal')$modalities[['video']])
  expect_true(gen_capabilities('replicate')$modalities[['video']])
  expect_false(gen_capabilities('openai')$modalities[['video']])
  expect_false(gen_validate_call('gen_video',list(prompt='Move',image='x',audio='y',service='fal',model='unknown'))$valid)
  expect_true(gen_validate_call('gen_video',list(prompt='Move',image='x',audio='y'))$valid)
  expect_true('ai' %in% gen_block_contracts('content')$pieces$video$sources)
})
video_files <- function() {
  withr::local_options(list(genflow.models_dir=tempfile()),.local_envir=parent.frame())
  d <- tempfile();dir.create(d)
  image <- file.path(d,'scene.png'); audio <- file.path(d,'voice.wav'); video <- file.path(d,'clip.mp4')
  processx::run('ffmpeg',c('-v','error','-f','lavfi','-i','color=blue:s=64x64','-frames:v','1','-threads','1',image))
  processx::run('ffmpeg',c('-v','error','-f','lavfi','-i','sine=frequency=400:duration=1',audio))
  processx::run('ffmpeg',c('-v','error','-loop','1','-i',image,'-i',audio,'-t','1','-c:v','libx264','-threads','1','-pix_fmt','yuv420p','-c:a','aac',video))
  list(image=image,audio=audio,video=video)
}
test_that("retimed plan and scene audio retain their scheduled start after trimming", {
  f <- video_files()
  tone <- function(id, role, start) list(id=id, role=role, name=id, asset_id="tone",
    start_ms=start, duration_ms=400L, in_ms=450L, speed_percent=92L, volume=80L,
    audio_fades=list(in_ms=12L, out_ms=24L), x=50L, y=50L, width=100L,
    linked=FALSE, edited=list())
  scene <- list(format="genflow-composition", schema_version=1L, layout="timed",
    canvas=list(width=320L, height=180L), ignored=list(),
    parts=list(list(id="p", name="Cut", minimum_ms=2400L, ignored=list(), edited=list(),
                    elements=list(tone("second_take","voice",750L)))),
    elements=list(tone("bed","music",1600L)))
  result <- gen_video_render(scene, assets=list(tone=f$audio), fps=25L, quality="draft",
                             persist=FALSE, directory=withr::local_tempdir())
  pcm <- withr::local_tempfile()
  processx::run("ffmpeg",c("-v","error","-y","-i",result$response_value,"-vn",
                           "-ar","8000","-ac","1","-f","s16le",pcm))
  samples <- readBin(pcm, "integer", n=8L*2400L, size=2L, endian="little")
  rms <- function(from, to) sqrt(mean(as.numeric(samples[(from*8+1):(to*8)])^2))
  expect_lt(rms(0,600), 10)
  expect_gt(rms(800,1050), 100)
  expect_lt(rms(1250,1500), 10)
  expect_gt(rms(1650,1900), 100)
  expect_lt(rms(2100,2300), 10)
})

test_that('Fal submits exact local media once and separates polling and collection', {
  f <- video_files();calls <- list()
  http <- function(service,method,url,body=NULL,timeout=60,...) {
    calls[[length(calls)+1L]] <<- list(method=method,url=url,body=body)
    if(method=='POST') return(list(request_id='task-1'))
    if(endsWith(url,'/status')) return(list(status='COMPLETED'))
    list(video=list(url='https://v3.fal.media/clip.mp4'))
  }
  r <- genflow:::.gen_video_submit('Mimi fala',f$image,f$audio,'fal','fal-ai/kling-video/ai-avatar/v2/standard',request=http)
  expect_match(calls[[1]]$body$image_url,'^data:image/png;base64,')
  expect_identical(openssl::base64_decode(sub('^data:[^,]+,','',calls[[1]]$body$audio_url)),readBin(f$audio,'raw',file.info(f$audio)$size))
  expect_false(any(grepl('data:|token|Key ',unlist(r))))
  expect_identical(genflow:::.gen_video_poll(r,request=http)$state,'ready')
  download <- function(...) {p<-tempfile(fileext='.mp4');file.copy(f$video,p);p}
  out <- genflow:::.gen_video_collect(r,persist=FALSE,request=http,download=download)
  expect_identical(out$status_api,'SUCCESS');expect_true(out$video$has_audio)
  expect_equal(sum(vapply(calls,function(x)x$method=='POST',logical(1))),1)
  expect_error(genflow:::.gen_video_collect(r,persist=FALSE,request=http,download=function(...)stop('network')),'network')
  expect_equal(sum(vapply(calls,function(x)x$method=='POST',logical(1))),1)
})
test_that('Replicate uploads media then uses the official prediction lifecycle', {
  f<-video_files();calls<-list()
  http<-function(service,method,url,body=NULL,timeout=60,file=NULL,mime=NULL) {
    calls[[length(calls)+1L]] <<- list(method=method,url=url,body=body,file=file,mime=mime)
    if(endsWith(url,'/files')) return(list(urls=list(get=paste0('https://api.replicate.com/v1/files/',length(calls)))))
    if(method=='POST') return(list(id='abc123'))
    list(status='processing')
  }
  r<-genflow:::.gen_video_submit('Mimi fala',f$image,f$audio,'replicate','wan-video/wan-2.2-s2v',request=http)
  expect_identical(calls[[1]]$file,f$image);expect_identical(calls[[2]]$file,f$audio)
  expect_identical(calls[[3]]$body$input$audio,'https://api.replicate.com/v1/files/2')
  expect_identical(calls[[3]]$url,'https://api.replicate.com/v1/models/wan-video/wan-2.2-s2v/predictions')
  expect_identical(genflow:::.gen_video_poll(r,request=http)$state,'pending')
  expect_identical(calls[[4]]$url,'https://api.replicate.com/v1/predictions/abc123')
  expect_error(genflow:::.gen_video_poll(modifyList(r,list(id='../other')),request=http),'Invalid')
  expect_error(genflow:::.gen_video_download('https://localhost/private','fal',1),'outside')
})
test_that('local narrated clips and ordered assembly produce decodable media', {
  f<-video_files()
  composed<-gen_video_compose(f$image,f$audio,width=640L,persist=FALSE)
  expect_identical(composed$status_api,'SUCCESS')
  expect_equal(composed$video$duration_seconds,1,tolerance=.1)
  joined<-gen_video_join(c(composed$response_value,f$video),width=640L,persist=FALSE)
  expect_true(joined$video$has_audio)
  expect_equal(joined$video$duration_seconds,2,tolerance=.15)
  expect_identical(joined$video$width,640L)
  expect_true(gen_block_ports('video.compose',inputs=list(image='asset:image',audio='asset:audio'))$valid)
  expect_false(gen_block_ports('video.join',inputs=list(list='list:audio'))$valid)
  expect_error(gen_video_join(character()),'one to 100')
})
test_that('collection verifies and restores the exact original audio input', {
  f<-video_files()
  receipt <- genflow:::.gen_video_submit("Move", f$image, f$audio, "fal",
    "fal-ai/kling-video/ai-avatar/v2/standard", request = function(...) list(request_id = "same-task"))
  request <- function(...) list(video = list(url = "https://fal.media/clip.mp4"))
  download <- function(...) {p <- tempfile(fileext = ".mp4"); file.copy(f$video, p); p}
  collect <- function(r) genflow:::.gen_video_collect(r, persist = FALSE, request = request,
    download = download, audio = f$audio)

  restored <- jsonlite::fromJSON(jsonlite::toJSON(receipt, auto_unbox = TRUE), simplifyVector = FALSE)
  expect_identical(restored$audio_sha256, receipt$audio_sha256)
  legacy <- receipt
  class(legacy$audio_sha256) <- c("hash", "sha256")
  path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(legacy, path)
  for (r in list(restored, readRDS(path))) {
    result <- collect(r)
    expect_true(result$video$original_audio_preserved)
    expect_equal(result$video$duration_seconds, 1, tolerance = .1)
    expect_identical(result$video_receipt$audio_sha256, receipt$audio_sha256)
    r$audio_sha256[] <- strrep("0", 64L)
    expect_error(collect(r), "does not match")
  }
  receipt$audio_sha256 <- NULL
  expect_error(collect(receipt), "does not match")
})
test_that('direct, agent and batch calls share the video transport', {
  f<-video_files(); submitted<-list()
  testthat::local_mocked_bindings(
    gen_video_submit=function(prompt,image,audio,service,model,add,timeout,...) {submitted[[length(submitted)+1L]]<<-list(prompt=prompt,image=image,audio=audio);list(id='one')},
    gen_video_poll=function(...)list(state='ready',receipt=list(id='one')),
    gen_video_collect=function(...)list(status_api='SUCCESS',inference_status='SUCCESS',response_value=f$video),.package='genflow')
  cfg<-list(type='Video',service='fal',model='fal-ai/kling-video/ai-avatar/v2/standard',prompt='Move gently',image=f$image,audio=f$audio)
  expect_identical(do.call(gen_video,cfg[setdiff(names(cfg),'type')])$status_api,'SUCCESS')
  expect_identical(gen_video(structure(cfg,class='genflow_agent'))$status_api,'SUCCESS')
  batch<-genflow:::.execute_agent_task(1,NULL,NULL,NULL,NULL,NULL,NULL,'video','numeric',list(instructions='replace',add='replace'),agent=cfg,persist=FALSE)
  expect_null(batch$diagnostic);expect_identical(batch$response$status_api,'SUCCESS')
  expect_length(submitted,3);expect_true(all(vapply(submitted,function(x)identical(x$audio,f$audio),logical(1))))
})
test_that('qualified video choices and defaults come from the contract', {
  contract<-gen_block_contracts('gen_video')
  local <- vapply(contract$studio$models, function(x) x$service == "local-native", logical(1))
  expect_setequal(vapply(contract$studio$models[local], function(x) x$model, character(1)),
                  names(genflow:::.gen_native_video_profiles))
  expect_length(contract$studio$models[!local], 4)
  call<-gen_validate_call('gen_video',list(prompt='Move',image='scene.png',audio='voice.wav',service='replicate'))
  expect_true(call$valid);expect_identical(call$args$model,'wan-video/wan-2.2-s2v')
  d<-tempfile();dir.create(d)
  write.csv(data.frame(service='fal',model='fal-ai/kling-video/ai-avatar/v2/standard',type='Image'),file.path(d,'fal.csv'),row.names=FALSE)
  expect_identical(gen_models('fal',d)$type,'Video')
})
test_that('joining normalizes mixed clips while preserving their order', {
  f<-video_files();red<-tempfile(fileext='.png')
  processx::run('ffmpeg',c('-v','error','-f','lavfi','-i','color=red:s=80x64','-frames:v','1','-threads','1',red))
  second<-gen_video_compose(red,f$audio,width=640L,persist=FALSE)
  result<-gen_video_join(c(f$video,second$response_value),width=640L,persist=FALSE)
  pixel<-function(t) {
    p<-tempfile();on.exit(unlink(p))
    processx::run('ffmpeg',c('-v','error','-ss',as.character(t),'-i',result$response_value,'-frames:v','1','-vf','scale=1:1','-pix_fmt','rgb24','-f','rawvideo','-threads','1',p))
    as.integer(readBin(p,'raw',3))
  }
  first<-pixel(.25);last<-pixel(1.25)
  expect_gt(first[3],first[1]);expect_gt(last[1],last[3])
})
test_that('failed video publication retains successful media and its receipt', {
  f<-video_files();receipt<-list(schema_version=1L,id='paid-task',service='fal',model='fal-ai/kling-video/ai-avatar/v2/standard',audio_seconds=1)
  download<-function(...) {p<-tempfile(fileext='.mp4');file.copy(f$video,p);p}
  testthat::local_mocked_bindings(.genflow_copy_artifact=function(...)stop('disk unavailable'),.package='genflow')
  result<-genflow:::.gen_video_collect(receipt,request=function(...)list(video=list(url='https://fal.media/clip.mp4')),download=download)
  expect_identical(result$status_api,'ERROR');expect_identical(result$inference_status,'SUCCESS')
  expect_identical(result$persistence$status,'failed');expect_true(file.exists(result$response_value));expect_identical(result$video_receipt$id,'paid-task')
})

test_that('video.render contract and gen_video_render support multi-scene compositions, subtitles, fades and formats', {
  expect_true(gen_block_ports('video.render', inputs = list(scenes = 'asset:json'))$valid)
  expect_true(gen_block_ports('video.render', inputs = list(scenes = 'list:json'))$valid)
  expect_identical(gen_block_ports('video.render', inputs = list(scenes = 'list:json'))$ports$asset, 'asset:video')
  expect_false(gen_block_ports('video.render', inputs = list(scenes = 'list:video'))$valid)
  expect_false(gen_block_ports('video.render', inputs = list(list = 'list:json'))$valid)
  expect_true(gen_validate_call('video.render', list(format = 'mkv', resolution = '720p', fps = 30L, quality = 'draft', burn_subtitles = FALSE))$valid)
  expect_false(gen_validate_call('video.render', list(format = 'avi'))$valid)

  f <- video_files()
  red <- tempfile(fileext = '.png'); on.exit(unlink(red), add = TRUE)
  processx::run('ffmpeg', c('-v', 'error', '-f', 'lavfi', '-i', 'color=red:s=64x64', '-frames:v', '1', '-threads', '1', red))

  scene1 <- list(
    format = 'genflow-composition', schema_version = 1L, layout = 'timed',
    canvas = list(width = 320L, height = 180L), ignored = list(),
    subtitles = gen_subtitle_track(list(
      list(id = 'c1', speaker = 'Narradora', voice = 'voz1', voice_start_ms = 0L, start_ms = 0L, end_ms = 900L, text = 'Olá, jardim encantado!')
    )),
    parts = list(
      list(id = 'p1', name = 'Plano 1', minimum_ms = 0L, ignored = list(), edited = list(), elements = list(
        list(id = 'img1', role = 'image', name = 'Azul', asset_id = 'img_blue', start_ms = 0L, duration_ms = 1000L, in_ms = 0L, volume = 0L, x = 50L, y = 50L, width = 100L, linked = FALSE, edited = list()),
        list(id = 'v1', role = 'voice', name = 'Voz', asset_id = 'aud1', speech_id = 'voz1', start_ms = 50L, duration_ms = 900L, in_ms = 0L, volume = 100L, x = 50L, y = 50L, width = 100L, speed_percent = 100L, audio_fades = list(in_ms = 200L, out_ms = 200L), linked = FALSE, edited = list()),
        list(id = 't1', role = 'title', name = 'Título', text = 'Episódio 1', start_ms = 0L, duration_ms = 800L, in_ms = 0L, volume = 100L, x = 50L, y = 20L, width = 80L, linked = FALSE, edited = list())
      ))
    )
  )
  scene2 <- list(
    format = 'genflow-composition', schema_version = 1L, layout = 'timed',
    canvas = list(width = 320L, height = 180L), ignored = list(),
    parts = list(
      list(id = 'p2', name = 'Plano 2', minimum_ms = 0L, ignored = list(), edited = list(), elements = list(
        list(id = 'img2', role = 'image', name = 'Vermelho', asset_id = 'img_red', start_ms = 0L, duration_ms = 800L, in_ms = 0L, volume = 0L, x = 50L, y = 50L, width = 100L, linked = FALSE, edited = list()),
        list(id = 'm2', role = 'music', name = 'Música', asset_id = 'aud1', start_ms = 0L, duration_ms = 800L, in_ms = 100L, volume = 30L, x = 50L, y = 50L, width = 100L, speed_percent = 125L, audio_fades = list(in_ms = 400L, out_ms = 400L, in_offset_ms = 100L, out_offset_ms = 50L), linked = FALSE, edited = list())
      ))
    )
  )
  assets <- list(img_blue = f$image, img_red = red, aud1 = f$audio)

  # Mix one scene-level track, followed by a scene using the plan directly.
  # Both must survive early cleanup of the merged scene's scratch files.
  moving <- scene1
  moving$parts[[1]]$elements[[1]]$image_motion <- 'push_in'
  moving$elements <- list(scene2$parts[[1]]$elements[[2]])
  mp4 <- gen_video_render(list(moving, scene2), assets = assets, format = 'mp4', resolution = 'scene',
    fps = 24L, quality = 'draft', burn_subtitles = TRUE, normalize_audio = TRUE, persist = FALSE)
  expect_identical(mp4$status_api, 'SUCCESS')
  expect_true(mp4$video$has_audio)
  expect_identical(mp4$video$width, 320L)
  expect_identical(mp4$video$height, 180L)
  expect_equal(mp4$video$duration_seconds, 1.8, tolerance = 0.2)
  expect_true(endsWith(mp4$response_value, '.mp4'))

  mkv <- gen_video_render(scene2, assets = assets, format = 'mkv', resolution = 'vertical_720p', fps = 25L, quality = 'draft', burn_subtitles = FALSE, persist = FALSE)
  expect_identical(mkv$status_api, 'SUCCESS')
  expect_identical(mkv$video$width, 720L)
  expect_identical(mkv$video$height, 1280L)
  expect_true(endsWith(mkv$response_value, '.mkv'))

  webm <- gen_video_render(scene2, assets = assets, format = 'webm', resolution = '480p', fps = 24L, quality = 'draft', burn_subtitles = FALSE, persist = FALSE)
  expect_identical(webm$status_api, 'SUCCESS')
  expect_identical(webm$video$width, 854L)
  expect_identical(webm$video$height, 480L)
  expect_true(endsWith(webm$response_value, '.webm'))

  mov <- gen_video_render(scene2, assets = assets, format = 'mov', resolution = 'scene', fps = 24L, quality = 'draft', burn_subtitles = FALSE, persist = FALSE)
  expect_identical(mov$status_api, 'SUCCESS')
  expect_true(endsWith(mov$response_value, '.mov'))

  scene_with_tracks <- list(
    format = 'genflow-composition', schema_version = 1L, layout = 'timed',
    canvas = list(width = 320L, height = 180L), ignored = list(),
    subtitles = gen_subtitle_track(list(
      list(id = 'c_scene', speaker = 'Narradora', voice = 'scene_voice', voice_start_ms = 0L, start_ms = 100L, end_ms = 1100L, text = 'Fala contínua da cena!')
    )),
    elements = list(
      list(id = 'sm', role = 'music', name = 'Trilha cena', asset_id = 'aud1', start_ms = 0L, duration_ms = 1400L, in_ms = 0L, volume = 40L, x = 50L, y = 50L, width = 100L, audio_fades = list(in_ms = 200L, out_ms = 200L), linked = FALSE, edited = list()),
      list(id = 'sv', role = 'voice', name = 'Voz cena', asset_id = 'aud1', speech_id = 'scene_voice', start_ms = 100L, duration_ms = 1000L, in_ms = 0L, volume = 100L, x = 50L, y = 50L, width = 100L, linked = FALSE, edited = list()),
      list(id = 'so', role = 'image', name = 'Logo', asset_id = 'img_red', start_ms = 0L, duration_ms = 1200L, in_ms = 0L, volume = 0L, x = 85L, y = 15L, width = 20L, linked = FALSE, edited = list()),
      list(id = 'st', role = 'title', name = 'Banner', text = 'Cena 1', start_ms = 0L, duration_ms = 1200L, in_ms = 0L, volume = 100L, x = 50L, y = 12L, width = 70L, linked = FALSE, edited = list())
    ),
    parts = list(
      list(id = 'pa', name = 'Plano A', minimum_ms = 0L, ignored = list(), edited = list(), elements = list(
        list(id = 'ia', role = 'image', name = 'Azul', asset_id = 'img_blue', start_ms = 0L, duration_ms = 600L, in_ms = 0L, volume = 0L, x = 50L, y = 50L, width = 100L, linked = FALSE, edited = list())
      )),
      list(id = 'pb', name = 'Plano B', minimum_ms = 0L, ignored = list(), edited = list(), elements = list(
        list(id = 'ib', role = 'image', name = 'Vermelho', asset_id = 'img_red', start_ms = 0L, duration_ms = 600L, in_ms = 0L, volume = 0L, x = 50L, y = 50L, width = 100L, linked = FALSE, edited = list())
      ))
    )
  )
  rendered_scene <- gen_video_render(scene_with_tracks, assets = assets, format = 'mp4', resolution = 'scene', fps = 24L, quality = 'draft', burn_subtitles = TRUE, persist = FALSE)
  expect_identical(rendered_scene$status_api, 'SUCCESS')
  expect_true(rendered_scene$video$has_audio)
  expect_equal(rendered_scene$video$duration_seconds, 1.2, tolerance = 0.2)

  # Disabled elements are omitted from FFmpeg render, text overlays and voice-linked subtitles without breaking timing
  scene_disabled <- scene_with_tracks
  scene_disabled$elements <- list(
    list(id = 'sm_off', role = 'music', name = 'Trilha desativada', asset_id = NULL, disabled = TRUE, start_ms = 0L, duration_ms = 1200L, in_ms = 0L, volume = 100L, x = 50L, y = 50L, width = 100L, linked = FALSE, edited = list()),
    list(id = 'sv_off', role = 'voice', name = 'Voz desativada', asset_id = 'aud1', speech_id = 'scene_voice', disabled = TRUE, start_ms = 100L, duration_ms = 1000L, in_ms = 0L, volume = 100L, x = 50L, y = 50L, width = 100L, linked = FALSE, edited = list()),
    list(id = 'st_off', role = 'title', name = 'Banner desativado', text = 'Oculto', disabled = TRUE, start_ms = 0L, duration_ms = 1200L, in_ms = 0L, volume = 100L, x = 50L, y = 12L, width = 70L, linked = FALSE, edited = list())
  )
  scene_disabled$parts[[1L]]$elements[[2L]] <- list(id = 'missing_off', role = 'image', name = 'Pendente desativada', asset_id = NULL, disabled = TRUE, start_ms = 0L, duration_ms = 600L, in_ms = 0L, volume = 0L, x = 50L, y = 50L, width = 100L, linked = FALSE, edited = list())
  expect_null(genflow:::.gen_render_ass_build(list(scene_disabled), 320L, 180L, burn_subtitles = TRUE))
  rendered_disabled <- gen_video_render(scene_disabled, assets = assets, format = 'mp4', resolution = 'scene', fps = 24L, quality = 'draft', burn_subtitles = TRUE, persist = FALSE)
  expect_identical(rendered_disabled$status_api, 'SUCCESS')
  expect_equal(rendered_disabled$video$duration_seconds, 1.2, tolerance = 0.2)
})

test_that('Gemini Omni 1.2 Flash and FAL reference-to-video combine a 3D guide clip with multiple reference images', {
  f <- video_files()
  img2 <- tempfile(fileext = '.png'); on.exit(unlink(img2), add = TRUE)
  processx::run('ffmpeg', c('-v', 'error', '-f', 'lavfi', '-i', 'color=red:s=64x64', '-frames:v', '1', '-threads', '1', img2))

  # 1) Direct Gemini Interactions API
  gem_calls <- list()
  testthat::local_mocked_bindings(.gen_media_request = function(service, method, path, body = NULL, timeout = 60, ...) {
    gem_calls[[length(gem_calls) + 1L]] <<- list(service = service, method = method, path = path, body = body)
    list(steps = list(list(type = 'model_output', content = list(list(type = 'video', uri = 'files/vid-omni-1')))))
  }, .package = 'genflow')
  rec_gem <- gen_video_submit('Seguir o guia 3D', image = f$image, add_img = c(img2), reference_clip = f$video,
    duration_seconds = 5L, aspect_ratio = '16:9', resolution = '720p', service = 'gemini', model = 'gemini-omni-1.2-flash')
  expect_identical(rec_gem$id, 'vid-omni-1')
  b <- gem_calls[[1L]]$body
  expect_identical(vapply(b$input, `[[`, character(1), 'type'), c('text', 'video', 'image', 'image'))
  expect_identical(b$response_format, list(type = 'video', delivery = 'uri', aspect_ratio = '16:9', duration = '5s', resolution = '720p'))

  # 2) FAL google/gemini-omni-flash/v1.2/reference-to-video
  fal_calls <- list()
  http <- function(service, method, url, body = NULL, timeout = 60, ...) {
    fal_calls[[length(fal_calls) + 1L]] <<- list(url = url, body = body)
    list(request_id = 'fal-omni-1')
  }
  rec_fal <- genflow:::.gen_video_submit('Seguir o guia 3D', image = NULL, audio = NULL, service = 'fal',
    model = 'google/gemini-omni-flash/v1.2/reference-to-video', request = http,
    reference_clip = f$video, add_img = c(f$image, img2), duration_seconds = 4L, aspect_ratio = '16:9', resolution = '360p')
  expect_identical(rec_fal$id, 'fal-omni-1')
  fb <- fal_calls[[1L]]$body
  expect_length(fb$reference_video_urls, 1L)
  expect_length(fb$image_urls, 2L)
  expect_identical(fb$duration, 4L)
  expect_identical(fb$aspect_ratio, '16:9')
  expect_identical(fb$resolution, '360p')

  # 3) FAL kling/v4/video-to-video/edit rejects undersized videos cleanly in preflight
  expect_error(
    genflow:::.gen_video_submit('Editar com guia', image = f$image, audio = NULL, service = 'fal',
      model = 'kling/v4/video-to-video/edit', request = http, source_video = f$video, add_img = c(img2)),
    'shorter than the minimum|smaller than the minimum'
  )

  # 4) Block configuration exposes only supported media roles and options for gemini-omni-1.2-flash
  cfg <- gen_block_configuration('gen_video', 'gemini', 'gemini-omni-1.2-flash')
  expect_true(cfg$valid)
  expect_false(isTRUE(cfg$arguments$properties$reference_clip[['x-ui']]$disabled))
  expect_false(isTRUE(cfg$arguments$properties$add_img[['x-ui']]$disabled))
  expect_true(isTRUE(cfg$arguments$properties$audio[['x-ui']]$disabled))
  expect_true(isTRUE(cfg$arguments$properties$reference_sound[['x-ui']]$disabled))
  expect_true('360p' %in% unlist(cfg$arguments$properties$resolution$enum))
  expect_identical(cfg$arguments$properties$duration_seconds$minimum, 3L)
  expect_identical(cfg$arguments$properties$duration_seconds$maximum, 15L)

  # 5) Gemini file receipts accept :download?alt=media, /download/v1beta/files/, outputs[], and reject foreign origins
  for (reply in list(
    list(output_video = list(uri = 'https://generativelanguage.googleapis.com/v1beta/files/vid_dl_1:download?alt=media')),
    list(outputs = list(list(type = 'video', file_uri = 'https://generativelanguage.googleapis.com/download/v1beta/files/vid_dl_2:download?alt=media'))),
    list(output_video = list(download_uri = 'files/vid_dl_3'))
  )) {
    testthat::local_mocked_bindings(.gen_media_request = function(...) reply, .package = 'genflow')
    rec_var <- gen_video_submit('Seguir o guia 3D', reference_clip = f$video, service = 'gemini', model = 'gemini-omni-1.2-flash')
    expect_match(rec_var$id, '^vid_dl_[123]$')
  }
  testthat::local_mocked_bindings(.gen_media_request = function(...) list(output_video = list(uri = 'https://evil.example/v1beta/files/vid_bad')), .package = 'genflow')
  expect_error(gen_video_submit('Seguir o guia 3D', reference_clip = f$video, service = 'gemini', model = 'gemini-omni-1.2-flash'), 'Invalid Gemini file receipt')
})
