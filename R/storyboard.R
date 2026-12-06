#' Canonical audiovisual storyboard, version 2
#'
#' The schema describes an episode using a cast, ordered scenes and shots,
#' camera and acting cues, speech, score, effects, titles and approved takes.
#' Shot events use milliseconds from the shot start. Music and effects use
#' milliseconds from the scene start, as does speech declared on a scene.
#' A line spanning cuts is synthesized once. Asset keys resolve by kind and SHA-256.
#' @return `gen_storyboard_schema()` returns a portable JSON Schema.
#' @export
gen_storyboard_schema <- function() {
  object <- function(properties, required=names(properties))
    list(type="object", properties=properties, required=as.list(required), additionalProperties=FALSE)
  array <- function(items, min=0L, max=1000L) list(type="array", items=items, minItems=min, maxItems=max)
  integer <- function(min=0L,max=2147483647L) list(type="integer",minimum=min,maximum=max)
  enum <- function(...) list(type="string",enum=list(...))
  text <- list(type="string",pattern="\\S",maxLength=10000L)
  title <- list(type="string",pattern="\\S",maxLength=180L)
  id <- list(type="string",pattern="^[a-zA-Z][a-zA-Z0-9_-]{0,47}$")
  source_id <- list(type="string",pattern="^[a-z][a-z0-9_]*$")
  hash <- list(type="string",pattern="^[a-f0-9]{64}$")
  ref <- object(list(scene_id=source_id,element_id=source_id))
  refs <- array(ref,1)
  time <- list(start_ms=integer(),end_ms=integer(1L))
  mix <- list(volume_pct=integer(0,100),trim_ms=integer(),fade_in_ms=integer(),fade_out_ms=integer())
  profile <- object(list(service=title,model=text,parameters=list(type="object")),c("service","model"))
  character <- object(list(id=id,name=title,source_character_id=source_id,appearance=text,relative_scale=text,
    personality=text,wardrobe=text,screen_presence=enum("on_screen","voice_only"),height_cm=list(type="number",exclusiveMinimum=0),voice=text,voice_profile=profile,image_ref=id,voice_ref=id,generate_reference=list(type="boolean")),c("id","name"))
  location <- object(list(id=id,name=title,description=text,geography=text,image_ref=id,generate_reference=list(type="boolean")),c("id","name","description","geography"))
  model_contract <- gen_block_contracts("model3d.generate")
  sides <- unlist(model_contract$reconstruction$views,use.names=FALSE)
  model_fields <- list(model_ref=id,model_views=object(stats::setNames(rep(list(id),length(sides)),sides),character()),
    geometry=gen_3d_schema("geometry"))
  character$properties <- c(character$properties,model_fields)
  character$properties$model_rigging <- list(type="boolean")
  location$properties <- c(location$properties,model_fields)
  prop <- object(c(list(id=id,name=title,description=text,image_ref=id),model_fields),c("id","name"))
  asset <- object(list(id=id,kind=enum("image","video","audio","text","json","pdf","model3d"),sha256=hash))
  camera <- object(list(position=text,framing=text,angle=text,focus=text,movements=array(object(c(time,list(action=text))))),c("position","framing"))
  actor <- object(c(time,list(character_id=id,gesture=text,expression=text,mode=enum("pose","movement"))),
                  c("start_ms","end_ms","character_id","gesture","expression"))
  blocking <- object(list(character_id=id,position=text,facing=text),c("character_id","position"))
  speech <- object(c(list(id=id,speaker_id=id,text=text,delivery=text,placement=enum("on_screen","off_screen","voice_over"),approved_asset=id,source_refs=refs),time,mix),
                   c("id","speaker_id","text","start_ms","end_ms"))
  caption <- object(c(list(id=id,text=text,kind=enum("title","caption","text"),source_refs=refs),time),c("id","text","start_ms","end_ms"))
  shot <- object(list(id=id,title=title,duration_ms=integer(1L),source_refs=refs,purpose=text,
    visual_mode=enum("video","image","none"),opening_frame=text,closing_frame=text,description=text,blocking=array(blocking),
    stage=gen_3d_schema("stage"),camera=camera,performances=array(actor),cut=text,lighting=text,production_notes=text,
    audio_cues=object(list(dialogue=array(speech)),character()),titles=array(caption),approved_asset=id,image_ref=id),
    c("id","title","duration_ms"))
  music <- object(c(list(id=id,name=title,direction=text,approved_asset=id,source_refs=refs),time,mix),
                  c("id","name","direction","start_ms","end_ms"))
  occurrence <- object(c(list(id=id),time,mix),c("id","start_ms","end_ms"))
  effect <- object(list(id=id,name=title,direction=text,approved_asset=id,occurrences=array(occurrence,1),source_refs=refs),
                   c("id","name","direction","occurrences"))
  subtitle <- gen_block_contracts("subtitles",1L)$arguments$properties
  track <- object(list(style=subtitle$style,characters=array(object(list(character_id=id,color=subtitle$cues$items$properties$color))),
                       cues=subtitle$cues),character())
  scene <- object(list(id=id,title=title,source_scene_id=source_id,purpose=text,location_ref=id,setting=text,lighting=text,
    entry_state=text,exit_state=text,shots=array(shot,1),subtitle_track=track,
    audio_cues=object(list(dialogue=array(speech),music=array(music),effects=array(effect)),character())),c("id","title","shots"))
  profiles <- object(stats::setNames(rep(list(profile),5L),c("image","video","voice","music","sfx")),character())
  profiles$properties$model3d <- object(model_contract$arguments$properties[c("service","model","resolution")],c("service","model"))
  rule <- object(list(character_id=id,at=ref))
  segment <- list(type=list("string","object"),minLength=1L,properties=list(id=text),
    required=list("id"),additionalProperties=FALSE)
  change <- object(list(path=array(segment,1L,48L),remove=list(type="boolean",enum=list(TRUE)),value=TRUE),"path")
  change$allOf <- list(list('if'=list(properties=list(remove=TRUE),required=list("remove")),
    `then`=list(properties=list(value=FALSE)),`else`=list(properties=list(value=TRUE),required=list("value"))))
  object(list(format=enum("genflow-storyboard"),schema_version=list(type="integer",enum=list(2L)),title=title,
    source_screenplay=object(list(id=source_id,sha256=hash)),style=text,continuity_rules=array(text),reveals=array(rule),
    canvas=object(list(width=integer(1,16384),height=integer(1,16384))),subtitles=list(type="boolean"),
    subtitle_track=object(track$properties[c("style","characters")],character()),characters=array(character),
    locations=array(location),props=array(prop),profiles=profiles,assets=array(asset),scenes=array(scene,1,1000),
    edits=object(list(changes=array(change,0L,8192L)))),c("format","schema_version","title","scenes"))
}


.gen_sb_object <- function(x=list()) {
  if (is.null(x)) x <- list()
  if (!length(x)) names(x) <- character()
  x
}
.gen_sb_key <- function(...) {
  # Length-prefix components before hashing: underscores/dashes in author IDs
  # cannot introduce collisions. Labels and editorial order do not change IDs.
  x <- c(...)
  digest <- as.character(openssl::sha256(charToRaw(paste0(nchar(x,type="bytes"),":",x,collapse=""))))
  paste0(substr(paste(x,collapse="_"),1L,30L),"_",substr(digest,1L,16L))
}
.gen_sb_node <- function(id,type,label,config,inputs=list(),owner=NULL,version=1L) {
  n <- list(id=id,type=type,contract_version=version,label=label,config=.gen_sb_object(config),inputs=.gen_sb_object(inputs))
  if (!is.null(owner)) n$ui <- list(plan_owner=owner)
  n
}
.gen_sb_ref <- function(node,port="asset") list(node=node,port=port)
.gen_sb_index <- function(x) stats::setNames(x %||% list(),vapply(x,`[[`,character(1),"id"))
.gen_sb_issue <- function(path,reason) .gen_issue("invalid_storyboard",path,params=list(reason=reason))

.gen_sb_expand <- function(s) {
  fail <- function(path, message) .gen_validation_stop(list(.gen_sb_issue(path,message)))
  unique_ids <- function(items,path) {
    i <- anyDuplicated(vapply(items,`[[`,character(1),"id"))
    if (i) fail(paste0(path,"/",i-1L,"/id"),"O identificador deve ser único nesta lista.")
    .gen_sb_index(items)
  }
  events <- function(items,path,f) {
    for (i in seq_along(items)) f(items[[i]],paste0(path,"/",i-1L))
  }
  clock <- function(e,limit,path) {
    if (e$start_ms>=e$end_ms || e$end_ms>limit)
      fail(paste0(path,"/end_ms"),"O intervalo deve terminar depois do início e dentro da duração.")
    if (max(e$fade_in_ms %||% 0,e$fade_out_ms %||% 0)>e$end_ms-e$start_ms)
      fail(path,"O fade excede a duração da faixa.")
  }
  cast <- unique_ids(s$characters,"/characters")
  assets <- unique_ids(s$assets,"/assets")
  take <- function(key,kind,path) {
    if (!is.null(key) && !identical(assets[[key]]$kind,kind))
      fail(path,paste("Informe um arquivo declarado do tipo",kind))
    key
  }
  actor <- function(id,path,field="character_id") {
    if (is.null(cast[[id]])) fail(paste0(path,"/",field),"O personagem precisa estar declarado no elenco.")
    cast[[id]]
  }
  events(s$characters,"/characters",function(a,p) {
    take(a$image_ref,"image",paste0(p,"/image_ref")); take(a$voice_ref,"audio",paste0(p,"/voice_ref"))
  })
  locations <- unique_ids(s$locations,"/locations")
  events(s$locations,"/locations",function(location,path)
    take(location$image_ref,"image",paste0(path,"/image_ref")))
  add <- function(role, value, field="text") list(role=role,value=stats::setNames(list(value),field))
  generator <- function(id,type,label,prompt,profile,additions=list(),parameters=list(),owner=NULL) {
    recipe <- gen_block_contracts("content")$pieces[[type]]
    parameters <- utils::modifyList(parameters, profile$parameters %||% list())
    ai <- list(contract_version=recipe$function_version,parameters=.gen_sb_object(parameters),content=list(list(text=prompt)))
    if (!is.null(profile)) { ai$service <- profile$service; ai$model <- profile$model }
    conf <- list(content_type=type,source="ai",ai=ai)
    if (length(additions)) conf$additions <- additions
    .gen_sb_node(id,"content",label,conf,owner=owner)
  }
  # Shared character sheets and location plates are ordinary producer pieces.
  # For distributed episodes their outputs enter each scene via typed inputs.
  size <- function(a) {
    if (!is.null(a$height_cm)) paste("Height in reference pose:",a$height_cm,"cm.")
    else a$relative_scale
  }
  shared <- list()
  appearance_ref <- function(item) item$image_ref %||% item$model_views$front
  for (a in cast) if (isTRUE(a$generate_reference) && is.null(appearance_ref(a))) {
    key <- .gen_sb_key("character_reference",a$id)
    shared[[key]] <- generator(key,"image",paste("Referência de",a$name),
      paste(c(s$style,a$name,a$appearance,size(a),a$wardrobe,"Show this subject alone in a neutral reference pose."),collapse="\n"),s$profiles$image)
  }
  for (l in locations) if (isTRUE(l$generate_reference) && is.null(appearance_ref(l))) {
    key <- .gen_sb_key("location_reference",l$id)
    shared[[key]] <- generator(key,"image",paste("Referência de",l$name),
      paste(c(s$style,l$description,l$geography,"Empty location reference. Preserve spatial relationships."),collapse="\n"),s$profiles$image)
  }
  library3d <- c(unname(cast),unname(locations),s$props)
  for (group in c("characters","locations","props")) events(s[[group]],paste0("/",group),function(item,path) {
    for (side in names(item$model_views)) take(item$model_views[[side]],"image",paste0(path,"/model_views/",side))
  })
  if (!is.null(s$profiles$model3d)) {
    profile <- s$profiles$model3d
    tryCatch(.gen_3d_profile(profile$service,profile$model,profile$resolution,profile$rigging %||% FALSE),
      error=function(e) fail("/profiles/model3d",conditionMessage(e)))
  }
  shared_model <- function(slot,path) {
    key <- .gen_sb_key("model3d",slot)
    if (!is.null(shared[[key]])) return(key)
    items <- Filter(function(x)identical(x$id,slot),library3d)
    if (length(items)!=1L) {
      fail(path,paste("O modelo do palco precisa identificar um personagem, cenário ou objeto único:",slot))
      return(key)
    }
    item <- items[[1L]]; wires <- list()
    cfg <- if (!is.null(item$model_ref)) {
      list(mode="asset",asset_id=take(item$model_ref,"model3d",path))
    } else if (!is.null(item$geometry)) {
      list(mode="geometry",geometry=item$geometry)
    } else if (!is.null(item$model_views$front %||% item$image_ref)) {
      list(mode="image",asset_id=take(item$model_views$front %||% item$image_ref,"image",path))
    } else {
      plate <- .gen_sb_key(if (!is.null(cast[[slot]])) "character_reference" else if (!is.null(locations[[slot]])) "location_reference" else "prop_reference",slot)
      if (is.null(shared[[plate]])) shared[[plate]] <<- generator(plate,"image",paste("Referência de",item$name),
        paste(c(s$style,item$name,item$appearance,item$description,item$geography,item$wardrobe,"Isolated visual reference for 3D reconstruction."),collapse="\n"),s$profiles$image)
      wires$image <- .gen_sb_ref(plate)
      list(mode="image")
    }
    if (cfg$mode=="image") {
      sides <- item$model_views[setdiff(names(item$model_views),"front")]
      if (length(sides)) cfg$view_assets <- sides
      cfg <- c(cfg,s$profiles$model3d)
      if (isTRUE(item$model_rigging)) cfg$rigging <- TRUE
    }
    shared[[key]] <<- .gen_sb_node(key,"model3d.generate",paste("Modelo 3D ·",item$name),cfg,wires)
    key
  }
  layer <- function(slot,name,role,start,duration,source_offset=0,volume=100,asset=NULL,offset=0,tail=0,cue=list()) {
    e <- list(id=slot,name=name,role=role,input=slot,source=slot,linked=is.null(asset),start_ms=start,
              duration_ms=duration,in_ms=source_offset,volume=volume,x=50L,y=50L,width=100L,
              edited=as.list(c("start_ms","duration_ms","in_ms","volume")))
    if (!is.null(asset)) e$asset_id <- asset
    fade <- list(in_ms=0L,out_ms=0L)
    for (edge in c("in","out")) {
      span <- cue[[paste0("fade_",edge,"_ms")]] %||% 0L
      shift <- if (edge=="in") offset else tail
      if (shift<span) {
        fade[[paste0(edge,"_ms")]] <- span
        if (shift>0) fade[[paste0(edge,"_offset_ms")]] <- shift
      }
    }
    if (fade$in_ms+fade$out_ms>0) e$audio_fades <- fade
    e
  }
  text_layer <- function(id,text,role,start,end) {
    e <- layer(id,if(role=="title") "Título" else "Legenda",role,start,end-start)
    e$input <- e$source <- NULL; e$linked <- FALSE; e$text <- text
    e$width <- 90L; e$y <- if (role=="title") 20L else 86L
    e
  }
  producers <- list(); sequence <- list(); groups <- list()
  profiles <- s$profiles
  unique_ids(s$scenes,"/scenes")
  events(s$scenes,"/scenes",function(scene,scpath) {
    location <- if (!is.null(scene$location_ref)) locations[[scene$location_ref]]
    if (!is.null(scene$location_ref) && is.null(location)) fail(paste0(scpath,"/location_ref"),"Cenário desconhecido.")
    scene_id <- .gen_sb_key("cena",scene$id)
    nodes <- list(); inputs <- list(); parts <- list()
    # A scene can inherit the episode style and palette while declaring its own cues.
    track <- scene$subtitle_track %||% s$subtitle_track
    if (!is.null(scene$subtitle_track) && !is.null(s$subtitle_track)) {
      track$style <- utils::modifyList(s$subtitle_track$style %||% list(),track$style %||% list())
      track$characters <- c(s$subtitle_track$characters,track$characters)
    }
    managed <- !is.null(track)
    cues <- list(); texts <- list(); colors <- list(); voices <- list()
    for (entry in track$characters) {
      actor(entry$character_id,scpath); colors[[entry$character_id]] <- entry$color
    }
    subtitle <- function(f,who,key,plan=NULL) {
      if (!managed) return()
      voices[[key]] <<- list(id=f$id,plan=plan,start=(if (is.null(plan)) 0 else begin[[plan]])+f$start_ms,
                            end=(if (is.null(plan)) 0 else begin[[plan]])+f$end_ms,trim=f$trim_ms %||% 0L)
      if (!is.null(track$cues)) return()
      text_id <- gsub("-","_",.gen_sb_key("texto",key),fixed=TRUE)
      nodes[[text_id]] <<- .gen_sb_node(text_id,"content",paste("Fala de",who$name),list(content_type="text",source="inline",text=f$text))
      texts[[text_id]] <<- .gen_sb_ref(text_id)
      cue <- list(id=key,speaker=who$name,input=text_id,start_ms=f$start_ms,end_ms=f$end_ms,voice=key,voice_start_ms=f$trim_ms %||% 0L)
      if (!is.null(plan)) cue$plan <- plan
      if (!is.null(colors[[f$speaker_id]])) cue$color <- colors[[f$speaker_id]]
      cues[[length(cues)+1L]] <<- cue
    }
    shots <- unique_ids(scene$shots,paste0(scpath,"/shots"))
    end <- cumsum(vapply(shots,function(p) as.double(p$duration_ms),numeric(1)))
    if (max(end)>.Machine$integer.max) fail(scpath,"Duração da cena acima do limite em milissegundos.")
    begin <- end-vapply(shots,`[[`,numeric(1),"duration_ms")
    voice_node <- function(key,f,who,owner=NULL) {
      direction <- paste(c(who$voice,f$delivery),collapse=" ")
      additions <- if (nzchar(direction)) list(add("voice_instructions",direction)) else list()
      if (!is.null(who$voice_ref)) additions <- c(additions,list(add("reference_audio",who$voice_ref,"asset")))
      generator(key,"voice",who$name,f$text,who$voice_profile %||% profiles$voice,additions,owner=owner)
    }
    unique_ids(scene$audio_cues$dialogue,paste0(scpath,"/audio_cues/dialogue"))
    events(scene$audio_cues$dialogue,paste0(scpath,"/audio_cues/dialogue"),function(f,at) {
      clock(f,max(end),at); actor(f$speaker_id,at,"speaker_id")
    })
    events(shots,paste0(scpath,"/shots"),function(p,path) {
      own <- list(scene=scene_id,plan=p$id)
      elements <- list(); captions <- list()
      kind <- p$visual_mode %||% "video"
      direction <- c(s$style,location$description,location$geography,scene$setting,scene$lighting,p$lighting,
                     p$camera$position,p$camera$framing,p$camera$angle,p$camera$focus)
      frame <- c(direction,p$opening_frame %||% p$description)
      motion <- c(direction,p$opening_frame,p$description)
      prompt_title <- if (is.null(p$opening_frame)) p$title
      if (identical(kind,"image") && length(p$camera$movements))
        fail(paste0(path,"/camera/movements"),"Use vídeo para executar um movimento de câmera.")
      line <- function(e,what) paste0(e$start_ms,"–",e$end_ms," ms. ",what)
      events(p$camera$movements,paste0(path,"/camera/movements"),function(m,at) {
        clock(m,p$duration_ms,at); motion <<- c(motion,line(m,m$action))
      })
      refs <- appearance_ref(location)
      visible <- unique(vapply(c(p$blocking,p$performances),function(a) a$character_id,character(1)))
      opening_actors <- c(p$blocking,Filter(function(a)a$start_ms==0L,p$performances))
      opening_cast <- unique(vapply(opening_actors,function(a)a$character_id,character(1)))
      # Stage-only shots can still have approved character plates. Explicit shot
      # performances determine who appears in the opening frame when present.
      if (!length(visible) && length(p$stage$instances)) {
        slots <- vapply(p$stage$instances,`[[`,character(1),"model")
        opening_cast <- intersect(slots,names(cast))
        for (item in Filter(function(x) x$id %in% slots,library3d))
          refs <- union(refs,take(appearance_ref(item),"image",paste0(path,"/stage/instances")))
      }
      shared_ids <- c(if (!is.null(location)) .gen_sb_key("location_reference",location$id),
        vapply(opening_cast,function(id) .gen_sb_key("character_reference",id),character(1)))
      shared_ids <- intersect(shared_ids,names(shared))
      bindings <- stats::setNames(lapply(shared_ids,.gen_sb_ref),shared_ids)
      reference_inputs <- lapply(shared_ids,function(key) add("reference_image",key,"input"))
      events(p$blocking,paste0(path,"/blocking"),function(b,at) {
        who <- actor(b$character_id,at)
        place <- paste(c(who$name,who$appearance,size(who),who$wardrobe,b$position,b$facing),collapse=" ")
        frame <<- c(frame,place); motion <<- c(motion,place); refs <<- union(refs,appearance_ref(who))
      })
      events(p$performances,paste0(path,"/performances"),function(a,at) {
        clock(a,p$duration_ms,at); who <- actor(a$character_id,at)
        if (identical(kind,"image") && identical(a$mode,"movement"))
          fail(paste0(at,"/mode"),"Uma imagem fixa exige uma pose. Use vídeo para mostrar a ação no tempo.")
        person <- paste(c(who$name,who$appearance,size(who),who$wardrobe),collapse=" ")
        action <- paste(who$name,a$gesture,a$expression)
        if (a$start_ms==0L) frame <<- c(frame,person,if (!identical(a$mode,"movement")) action)
        motion <<- c(motion,person,line(a,action))
        if (a$start_ms==0L) refs <<- union(refs,appearance_ref(who))
      })
      if (!is.null(p$closing_frame)) motion <- c(motion,paste("End frame:",p$closing_frame))
      prompt <- if (kind=="image") frame else motion
      unique_ids(p$audio_cues$dialogue,paste0(path,"/audio_cues/dialogue"))
      events(p$audio_cues$dialogue,paste0(path,"/audio_cues/dialogue"),function(f,at) {
        clock(f,p$duration_ms,at); who <- actor(f$speaker_id,at,"speaker_id")
        key <- .gen_sb_key("voz",scene$id,p$id,f$id)
        nodes[[key]] <<- voice_node(key,f,who,own)
        inputs[[key]] <<- .gen_sb_ref(key)
        elements[[key]] <<- layer(key,who$name,"voice",f$start_ms,f$end_ms-f$start_ms,
          f$trim_ms %||% 0L,f$volume_pct %||% 100L,take(f$approved_asset,"audio",at),cue=f)
        if (kind=="video" && (is.null(f$placement) || f$placement=="on_screen") && f$speaker_id %in% visible) prompt <<- c(prompt,line(f,paste(who$name,f$text,f$delivery)))
        if (managed) elements[[key]]$speech_id <<- key
        subtitle(f,who,key,p$id)
        if (!managed && isTRUE(s$subtitles)) captions[[key]] <<- text_layer(.gen_sb_key("legenda",scene$id,p$id,f$id),
          f$text,"caption",f$start_ms,f$end_ms)
      })
      for (f in scene$audio_cues$dialogue) {
        a <- max(begin[[p$id]],f$start_ms); b <- min(end[[p$id]],f$end_ms)
        if (a<b && kind=="video" && (is.null(f$placement) || f$placement=="on_screen") && f$speaker_id %in% visible) prompt <- c(prompt,paste0(a-begin[[p$id]],"–",b-begin[[p$id]]," ms. ",
          cast[[f$speaker_id]]$name,": ",f$text," ",f$delivery))
      }
      type <- p$visual_mode %||% "video"
      if (type!="none") {
        key <- .gen_sb_key("visual",scene$id,p$id)
        kind <- if (type=="image") "image" else "video"
        image <- take(p$image_ref,"image",paste0(path,"/image_ref"))
        plates <- c(lapply(union(image,refs),function(r)add("reference_image",r,"asset")),reference_inputs)
        needs_frame <- kind=="video" && (length(refs)>0L || length(shared_ids)>0L)
        additions <- if (kind=="image") plates else if (!is.null(image)) list(add("video_image",image,"asset")) else list()
        visual_profile <- profiles[[type]]
        guide_note <- NULL
        guide <- p$stage
        clip_role <- NULL
        if (!is.null(guide)) {
          for (j in seq_along(guide$instances)) {
            actor <- cast[[guide$instances[[j]]$model]]
            if (is.null(guide$instances[[j]]$height_m) && !is.null(actor$height_cm))
              guide$instances[[j]]$height_m <- actor$height_cm/100
          }
          checked <- gen_validate_3d(guide)
          for (e in checked$errors) fail(paste0(path,"/stage",e$path),e$message)
          if (guide$duration_ms!=p$duration_ms) fail(paste0(path,"/stage/duration_ms"),"A duração do palco deve coincidir com a do plano.")
          if (!is.null(s$canvas) && guide$width*s$canvas$height!=guide$height*s$canvas$width)
            fail(paste0(path,"/stage/width"),"A proporção do palco deve coincidir com a do storyboard.")
          slots <- unique(vapply(guide$instances,`[[`,character(1),"model"))
          stage_id <- .gen_sb_key("stage3d",scene$id,p$id)
          links <- stats::setNames(lapply(slots,function(slot).gen_sb_ref(shared_model(slot,paste0(path,"/stage/instances")))),slots)
          if (kind=="video" && !is.null(profiles$video)) {
            routes <- Filter(function(r) identical(r$operation,"video.generate") && !is.null(r$transport),
              gen_model_routes(visual_profile$service,visual_profile$model))
            accepts <- function(role) any(vapply(routes,function(r)
              role %in% unlist(r$inputs) && all(unlist(r$required) %in% role) &&
              (is.null(r$limits$max_seconds) || guide$duration_ms<=1000*r$limits$max_seconds),logical(1)))
            # A clip-only request discards every appearance plate. Preserve the
            # character's identity in a finished first frame whenever supplied.
            if (!length(plates)) for (role in c("reference_clip","source_video")) if (accepts(role)) {clip_role <- role;break}
            if (length(routes) && is.null(clip_role) && !accepts("image")) {
              guide_note <- paste("O perfil",visual_profile$model,"não aceita este guia sozinho. Escolha um modelo que aceite o quadro inicial ou configure os insumos adicionais.")
              visual_profile <- NULL
            }
          }
          nodes[[stage_id]] <<- .gen_sb_node(stage_id,"stage3d.edit",paste("Palco 3D ·",p$title),
            list(document=guide,render_clip=kind=="video"),links,owner=own)
          bindings$guide_frame <- .gen_sb_ref(stage_id,"frame")
          guide_prompt <- if (length(plates)) "Appearance references establish identity, materials and markings. The last image is the 3D shot layout for camera and scale. Follow the scripted pose, expression and action. Preserve occlusion and keep off-screen characters outside the frame." else
            "Use the 3D layout for camera and scale. Render the scripted pose, expression, materials and visual style."
          plates <- c(plates,list(add("reference_image","guide_frame","input")))
          frame <- c(frame,guide_prompt)
          if (kind=="image") {additions <- plates; prompt <- c(prompt,guide_prompt)}
          needs_frame <- kind=="video" && is.null(clip_role) && is.null(image)
          if (!is.null(clip_role)) additions <- list(add(clip_role,"guide_clip","input"))
        }
        if (needs_frame) {
          first <- .gen_sb_key("quadro",scene$id,p$id)
          n <- generator(first,"image",p$title,paste(c(prompt_title,frame),collapse="\n"),profiles$image,plates,owner=own)
          if (length(bindings)) n$inputs <- bindings
          nodes[[first]] <<- n
          additions <- list(add("video_image","quadro","input"))
        }
        n <- generator(key,kind,p$title,paste(c(prompt_title,prompt),collapse="\n"),visual_profile,additions,owner=own)
        if (needs_frame) n$inputs <- list(quadro=.gen_sb_ref(first))
        else if (kind=="image" && length(bindings)) n$inputs <- bindings
        if (!is.null(clip_role)) n$inputs <- list(guide_clip=.gen_sb_ref(stage_id,"clip"))
        if (!is.null(guide) && kind=="video" && is.null(clip_role)) n$notes <- guide_note %||% "Use o quadro inicial do plano. A trajetória do palco está disponível na saída de vídeo-guia."
        nodes[[key]] <<- n; inputs[[key]] <<- .gen_sb_ref(key)
        elements <- c(list(layer(key,p$title,kind,0L,p$duration_ms,volume=0L,
          asset=take(p$approved_asset,kind,paste0(path,"/approved_asset")))),elements)
      } else if (!is.null(p$approved_asset) || !is.null(p$image_ref)) fail(path,"Um plano sem faixa visual não pode fixar imagem ou vídeo.")
      unique_ids(p$titles,paste0(path,"/titles"))
      events(p$titles,paste0(path,"/titles"),function(t,at) {
        clock(t,p$duration_ms,at); k <- .gen_sb_key("texto",scene$id,p$id,t$id)
        captions[[k]] <<- text_layer(k,t$text,t$kind %||% "caption",t$start_ms,t$end_ms)
      })
      parts[[p$id]] <<- list(id=p$id,name=p$title,minimum_ms=p$duration_ms,elements=unname(c(elements,captions)),
        edited=as.list(c("minimum_ms","order")),ignored=list())
    })
    distribute <- function(event,key,occ,name,role,asset,path,caption=NULL) {
      clock(event,max(end),path)
      for (p in names(parts)) {
        a <- max(begin[[p]],event$start_ms); b <- min(end[[p]],event$end_ms)
        if (a>=b) next
        slot <- .gen_sb_key(role,scene$id,occ,p)
        inputs[[slot]] <<- .gen_sb_ref(key)
        offset <- a-event$start_ms
        e <- layer(slot,name,role,a-begin[[p]],b-a,(event$trim_ms %||% 0)+offset,event$volume_pct %||% 100L,
                   asset,offset,event$end_ms-b,event)
        if (managed && role=="voice") e$speech_id <- key
        parts[[p]]$elements <<- c(parts[[p]]$elements,list(e))
        if (!is.null(caption)) parts[[p]]$elements <<- c(parts[[p]]$elements,
          list(text_layer(.gen_sb_key("legenda",slot),caption,"caption",e$start_ms,e$start_ms+e$duration_ms)))
      }
    }
    events(scene$audio_cues$dialogue,paste0(scpath,"/audio_cues/dialogue"),function(f,path) {
      who <- cast[[f$speaker_id]]; key <- .gen_sb_key("fala",scene$id,f$id)
      nodes[[key]] <<- voice_node(key,f,who)
      subtitle(f,who,key)
      distribute(f,key,f$id,who$name,"voice",take(f$approved_asset,"audio",path),path,
                 if (!managed && isTRUE(s$subtitles)) f$text)
    })
    unique_ids(scene$audio_cues$music,paste0(scpath,"/audio_cues/music"))
    events(scene$audio_cues$music,paste0(scpath,"/audio_cues/music"),function(m,path) {
      clock(m,max(end),path); k <- .gen_sb_key("musica",scene$id,m$id)
      seconds <- ceiling(((m$trim_ms %||% 0) + m$end_ms - m$start_ms) / 1000)
      if (identical(profiles$music$service, "local-native"))
        seconds <- max(gen_block_contracts("gen_music", 2L)$arguments$properties$duration_seconds$minimum, seconds)
      nodes[[k]] <<- generator(k,"music",m$name,m$direction,profiles$music,
        parameters=list(instrumental=TRUE,duration_seconds=seconds))
      distribute(m,k,m$id,m$name,"music",take(m$approved_asset,"audio",path),path)
    })
    unique_ids(scene$audio_cues$effects,paste0(scpath,"/audio_cues/effects"))
    events(scene$audio_cues$effects,paste0(scpath,"/audio_cues/effects"),function(e,path) {
      k <- .gen_sb_key("efeito",scene$id,e$id)
      parameters <- list()
      if (identical(profiles$sfx$service, "local-native")) {
        # One effect can be reused at different offsets in several shots.
        spans <- vapply(e$occurrences, function(cue) (cue$trim_ms %||% 0) + cue$end_ms - cue$start_ms, numeric(1))
        minimum <- gen_block_contracts("gen_sfx", 2L)$arguments$properties$duration_seconds$minimum
        parameters$duration_seconds <- max(minimum, ceiling(max(spans) / 100) / 10)
      }
      nodes[[k]] <<- generator(k,"sfx",e$name,e$direction,profiles$sfx,parameters=parameters)
      unique_ids(e$occurrences,paste0(path,"/occurrences"))
      events(e$occurrences,paste0(path,"/occurrences"),function(cue,at) {
        distribute(cue,k,.gen_sb_key("uso",e$id,cue$id),e$name,"sound",take(e$approved_asset,"audio",path),at)
      })
    })
    doc <- list(format="genflow-composition",schema_version=1L,layout="timed",
      canvas=list(width=s$canvas$width %||% 1920L,height=s$canvas$height %||% 1080L),
      parts=unname(parts),ignored=list(),order_edited=TRUE)
    if (managed) {
      cfg <- list(cues=unname(cues))
      if (!is.null(track$cues)) {
        cfg$cues <- track$cues
        for (i in seq_along(cfg$cues)) {
          cue <- cfg$cues[[i]]
          if (!is.null(cue$input)) fail(scpath,"Use texto literal nos trechos do roteiro.")
          if (!is.null(cue$plan) && !cue$plan %in% names(shots)) fail(scpath,"O plano da legenda não existe.")
          limit <- if (is.null(cue$plan)) max(end) else shots[[cue$plan]]$duration_ms
          if (cue$end_ms>limit) fail(scpath,"A legenda excede a duração do plano ou da cena.")
          if (!is.null(cue$voice)) {
            ids <- names(Filter(function(v) identical(v$id,cue$voice) && (is.null(v$plan) || identical(v$plan,cue$plan)),voices))
            key <- if (cue$voice %in% names(voices)) cue$voice else if (length(ids)==1L) ids[[1L]]
            if (is.null(key)) fail(scpath,"A legenda precisa identificar uma fala da cena ou do plano.")
            v <- voices[[key]]
            origin <- if (is.null(cue$plan)) 0 else begin[[cue$plan]]
            offset <- cue$voice_start_ms %||% (origin+cue$start_ms-v$start+v$trim)
            if (offset<v$trim || offset+cue$end_ms-cue$start_ms>v$trim+v$end-v$start)
              fail(scpath,"O trecho de legenda excede o intervalo da voz.")
            cue$voice <- key; cue$voice_start_ms <- offset; cfg$cues[[i]] <- cue
          }
        }
      }
      if (length(track$style)) cfg$style <- track$style
      track_id <- .gen_sb_key("legendas",scene$id)
      nodes[[track_id]] <- .gen_sb_node(track_id,"subtitles","Legendas",cfg,texts)
      inputs$subtitles <- .gen_sb_ref(track_id)
    }
    nodes[[scene_id]] <- .gen_sb_node(scene_id,"scene",scene$title,list(document=doc),inputs)
    if (managed) nodes[[scene_id]]$contract_version <- 2L
    groups[[scene_id]] <<- nodes
    sequence[[scene_id]] <<- .gen_sb_ref(scene_id)
  })
  resources <- list()
  # A component dependency must be publishable when it is linked. Keep unfinished
  # productions editable on one canvas until their media profiles are chosen.
  has_open_profile <- function(n) identical(n$config$source,"ai") &&
    (is.null(n$config$ai$service) || is.null(n$config$ai$model))
  flat <- do.call(c,unname(groups))
  if (length(flat)+length(shared)+2L<=100L || any(vapply(flat,has_open_profile,logical(1)))) {
    producers <- c(shared,flat)
  } else for (id in names(groups)) {
    group <- groups[[id]]; key <- paste0("w_",id)
    used <- intersect(names(shared),unique(unlist(lapply(group,function(n) vapply(n$inputs,`[[`,character(1),"node")),use.names=FALSE)))
    ports <- stats::setNames(lapply(used,function(k) .gen_sb_node(k,"input",shared[[k]]$label,list(key=k,kind=if(shared[[k]]$type=="model3d.generate") "model3d" else "image"),version=2L)),used)
    out <- .gen_sb_node("saida","output","Cena",list(),list(cena=.gen_sb_ref(id)))
    resources <- c(resources,list(list(key=key,kind="workflow",name=group[[id]]$label,
      body=list(schema_version=1L,nodes=unname(c(ports,group,list(out)))))))
    producers[[id]] <- .gen_sb_node(id,"subworkflow",group[[id]]$label,list(workflow_id=key),stats::setNames(lapply(used,.gen_sb_ref),used))
    sequence[[id]] <- .gen_sb_ref(id,"cena")
  }
  producers <- c(shared[setdiff(names(shared),names(producers))],producers)
  producers$ordem_cenas <- .gen_sb_node("ordem_cenas","list","Ordem das cenas",
    list(kind="json",order=as.list(names(sequence))),sequence)
  producers$saida <- .gen_sb_node("saida","output","Cenas do episódio",list(),list(cenas=.gen_sb_ref("ordem_cenas","list")))
  body <- list(schema_version=1L,nodes=unname(producers),ui=list(scene_order="ordem_cenas"),storyboard=s)
  list(format="genflow-studio-definition",schema_version=1L,source="draft",
    root=list(kind="workflow",name=s$title,body=body),resources=resources,
    assets=unname(lapply(assets,function(a)list(key=a$id,kind=a$kind,sha256=a$sha256))))
}

#' @rdname gen_storyboard_schema
#' @param document A parsed storyboard or its JSON text.
#' @param check_capabilities Check installed provider capabilities.
#' @param purpose Authoring permits unselected providers. Execution requires complete configuration.
#' @return `gen_compile_storyboard()` returns the standard validation report
#'   with the generated workflow bundle in `document`. Compilation is offline.
#' @export
gen_compile_storyboard <- function(document, check_capabilities=TRUE, purpose="authoring") {
  invalid <- function(errors) list(valid=FALSE,ready=FALSE,errors=errors,requirements=list(),document=NULL)
  if (.gen_scalar(document) && nchar(document,type="bytes")>3*1024^2)
    return(invalid(list(.gen_issue("document_limit",""))))
  s <- if (.gen_scalar(document)) tryCatch(gen_parse_json(document),error=function(e)NULL) else document
  errors <- .gen_schema_errors(s,gen_storyboard_schema())
  if (!length(errors)) errors <- .gen_sb_direction_errors(s)
  if (length(errors)) return(invalid(errors))
  tryCatch({
    .genflow_validate_portable(s)
    value <- .gen_sb_expand(s)
    if (!is.null(s$edits)) value <- .gen_sb_apply_edits(value,s$edits)
    r <- gen_validate_structure(value,require_output=TRUE,check_capabilities=check_capabilities,purpose=purpose)
    if (r$valid) r$document <- value
    r
  },genflow_validation_error=function(e)invalid(e$errors),
    error=function(e)invalid(list(.gen_sb_issue("","Confira a estrutura e os valores portáteis do documento."))))
}
