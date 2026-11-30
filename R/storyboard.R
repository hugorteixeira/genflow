#' Canonical audiovisual storyboard, version 1
#'
#' The schema describes an episode using a cast, ordered scenes and shots,
#' camera and acting cues, speech, score, effects, titles and approved takes.
#' Shot events use milliseconds from the shot start. Music and effects use
#' milliseconds from the scene start, as does speech declared on a scene.
#' A line spanning cuts is synthesized once. Asset keys resolve by kind and SHA-256.
#' @return `gen_storyboard_schema()` returns a portable JSON Schema.
#' @export
gen_storyboard_schema <- function() {
  object <- function(properties, required = names(properties))
    list(type="object", properties=properties, required=as.list(required), additionalProperties=FALSE)
  array <- function(items, min=0L, max=1000L)
    list(type="array", items=items, minItems=min, maxItems=max)
  integer <- function(min=0L,max=2147483647L) list(type="integer",minimum=min,maximum=max)
  enum <- function(...) list(type="string",enum=list(...))
  text <- list(type="string",pattern="\\S",maxLength=10000L)
  title <- list(type="string",pattern="\\S",maxLength=180L)
  id <- list(type="string",pattern="^[a-zA-Z][a-zA-Z0-9_-]{0,47}$")
  time <- list(inicio_ms=integer(),fim_ms=integer(1L))
  mix <- list(volume_pct=integer(0,100),recorte_ms=integer(),fade_in_ms=integer(),fade_out_ms=integer())
  profile <- object(list(servico=title,modelo=text,parametros=list(type="object")),c("servico","modelo"))
  cast <- object(list(id=id,nome=title,aparencia=text,voz=text,perfil_voz=profile,imagem_ref=id,voz_ref=id),c("id","nome"))
  asset <- object(list(id=id,tipo=enum("image","video","audio","text","json","pdf"),
                       sha256=list(type="string",pattern="^[a-f0-9]{64}$")))
  motion <- object(c(time,list(acao=text)))
  camera <- object(list(posicao=text,enquadramento=text,movimentos=array(motion)),c("posicao","enquadramento"))
  actor <- object(c(time,list(quem=id,gesto=text,expressao=text)))
  speech <- object(c(list(id=id,quem=id,texto=text,interpretacao=text,arquivo_aprovado=id),time,mix),
                   c("id","quem","texto","inicio_ms","fim_ms"))
  caption <- object(c(list(id=id,texto=text,tipo=enum("title","caption","text")),time),
                    c("id","texto","inicio_ms","fim_ms"))
  shot <- object(list(id=id,titulo=title,duracao_ms=integer(1L),descricao=text,
                      visual=enum("video","imagem","nenhum"),camera=camera,atuacoes=array(actor),
                      falas=array(speech),textos=array(caption),arquivo_aprovado=id,imagem_ref=id),
                 c("id","titulo","duracao_ms"))
  music <- object(c(list(id=id,nome=title,direcao=text,arquivo_aprovado=id),time,mix),
                  c("id","nome","direcao","inicio_ms","fim_ms"))
  occurrence <- object(c(list(id=id),time,mix),c("id","inicio_ms","fim_ms"))
  effect <- object(list(id=id,nome=title,direcao=text,arquivo_aprovado=id,entradas=array(occurrence,1)),
                   c("id","nome","direcao","entradas"))
  subtitle <- gen_block_contracts("subtitles",1L)$arguments$properties
  track <- object(list(estilo=subtitle$style, personagens=array(object(list(quem=id,cor=subtitle$cues$items$properties$color))),
                       trechos=subtitle$cues),character())
  scene <- object(list(id=id,titulo=title,cenario=text,luz=text,planos=array(shot,1),faixa_legendas=track,
                       falas=array(speech),musicas=array(music),efeitos=array(effect)),c("id","titulo","planos"))
  profiles <- object(stats::setNames(rep(list(profile),5L),c("imagem","video","voz","musica","efeito")),character())
  object(list(format=enum("genflow-storyboard"),schema_version=list(type="integer",enum=list(1L)),
              titulo=title,estilo=text,quadro=object(list(largura=integer(1,16384),altura=integer(1,16384))),
              legendas=list(type="boolean"),faixa_legendas=object(track$properties[c("estilo","personagens")],character()),elenco=array(cast),perfis=profiles,arquivos=array(asset),
              cenas=array(scene,1,64),edicoes=list(type="object")),
         c("format","schema_version","titulo","cenas"))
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
.gen_sb_node <- function(id,type,label,config,inputs=list(),owner=NULL) {
  n <- list(id=id,type=type,contract_version=1L,label=label,config=.gen_sb_object(config),inputs=.gen_sb_object(inputs))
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
    if (e$inicio_ms>=e$fim_ms || e$fim_ms>limit)
      fail(paste0(path,"/fim_ms"),"O intervalo deve terminar depois do início e dentro da duração.")
    if (max(e$fade_in_ms %||% 0,e$fade_out_ms %||% 0)>e$fim_ms-e$inicio_ms)
      fail(path,"O fade excede a duração da faixa.")
  }
  cast <- unique_ids(s$elenco,"/elenco")
  assets <- unique_ids(s$arquivos,"/arquivos")
  take <- function(key,kind,path) {
    if (!is.null(key) && !identical(assets[[key]]$tipo,kind))
      fail(path,paste("Informe um arquivo declarado do tipo",kind))
    key
  }
  actor <- function(id,path) {
    if (is.null(cast[[id]])) fail(paste0(path,"/quem"),"O personagem precisa estar declarado no elenco.")
    cast[[id]]
  }
  events(s$elenco,"/elenco",function(a,p) {
    take(a$imagem_ref,"image",paste0(p,"/imagem_ref")); take(a$voz_ref,"audio",paste0(p,"/voz_ref"))
  })
  add <- function(role, value, field="text") list(role=role,value=stats::setNames(list(value),field))
  generator <- function(id,type,label,prompt,profile,additions=list(),parameters=list(),owner=NULL) {
    recipe <- gen_block_contracts("content")$pieces[[type]]
    parameters <- utils::modifyList(parameters, profile$parametros %||% list())
    ai <- list(contract_version=recipe$function_version,parameters=.gen_sb_object(parameters),content=list(list(text=prompt)))
    if (!is.null(profile)) { ai$service <- profile$servico; ai$model <- profile$modelo }
    conf <- list(content_type=type,source="ai",ai=ai)
    if (length(additions)) conf$additions <- additions
    .gen_sb_node(id,"content",label,conf,owner=owner)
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
  profiles <- s$perfis
  unique_ids(s$cenas,"/cenas")
  events(s$cenas,"/cenas",function(scene,scpath) {
    scene_id <- .gen_sb_key("cena",scene$id)
    nodes <- list(); inputs <- list(); parts <- list()
    # A scene can inherit the episode style and palette while declaring its own cues.
    track <- scene$faixa_legendas %||% s$faixa_legendas
    if (!is.null(scene$faixa_legendas) && !is.null(s$faixa_legendas)) {
      track$estilo <- utils::modifyList(s$faixa_legendas$estilo %||% list(),track$estilo %||% list())
      track$personagens <- c(s$faixa_legendas$personagens,track$personagens)
    }
    managed <- !is.null(track)
    cues <- list(); texts <- list(); colors <- list(); voices <- list()
    for (entry in track$personagens) {
      actor(entry$quem,scpath); colors[[entry$quem]] <- entry$cor
    }
    subtitle <- function(f,who,key,plan=NULL) {
      if (!managed) return()
      voices[[key]] <<- list(id=f$id,plan=plan,start=(if (is.null(plan)) 0 else begin[[plan]])+f$inicio_ms,
                            end=(if (is.null(plan)) 0 else begin[[plan]])+f$fim_ms,trim=f$recorte_ms %||% 0L)
      if (!is.null(track$trechos)) return()
      text_id <- gsub("-","_",.gen_sb_key("texto",key),fixed=TRUE)
      nodes[[text_id]] <<- .gen_sb_node(text_id,"content",paste("Fala de",who$nome),list(content_type="text",source="inline",text=f$texto))
      texts[[text_id]] <<- .gen_sb_ref(text_id)
      cue <- list(id=key,speaker=who$nome,input=text_id,start_ms=f$inicio_ms,end_ms=f$fim_ms,voice=key,voice_start_ms=f$recorte_ms %||% 0L)
      if (!is.null(plan)) cue$plan <- plan
      if (!is.null(colors[[f$quem]])) cue$color <- colors[[f$quem]]
      cues[[length(cues)+1L]] <<- cue
    }
    shots <- unique_ids(scene$planos,paste0(scpath,"/planos"))
    end <- cumsum(vapply(shots,function(p) as.double(p$duracao_ms),numeric(1)))
    if (max(end)>.Machine$integer.max) fail(scpath,"Duração da cena acima do limite em milissegundos.")
    begin <- end-vapply(shots,`[[`,numeric(1),"duracao_ms")
    voice_node <- function(key,f,who,owner=NULL) {
      direction <- paste(c(who$voz,f$interpretacao),collapse=" ")
      additions <- if (nzchar(direction)) list(add("voice_instructions",direction)) else list()
      if (!is.null(who$voz_ref)) additions <- c(additions,list(add("reference_audio",who$voz_ref,"asset")))
      generator(key,"voice",who$nome,f$texto,who$perfil_voz %||% profiles$voz,additions,owner=owner)
    }
    unique_ids(scene$falas,paste0(scpath,"/falas"))
    events(scene$falas,paste0(scpath,"/falas"),function(f,at) {
      clock(f,max(end),at); actor(f$quem,at)
    })
    events(shots,paste0(scpath,"/planos"),function(p,path) {
      own <- list(scene=scene_id,plan=p$id)
      elements <- list(); captions <- list()
      prompt <- c(s$estilo,scene$cenario,scene$luz,p$descricao,p$camera$posicao,p$camera$enquadramento)
      line <- function(e,what) paste0(e$inicio_ms,"–",e$fim_ms," ms. ",what)
      events(p$camera$movimentos,paste0(path,"/camera/movimentos"),function(m,at) {
        clock(m,p$duracao_ms,at); prompt <<- c(prompt,line(m,m$acao))
      })
      refs <- character()
      events(p$atuacoes,paste0(path,"/atuacoes"),function(a,at) {
        clock(a,p$duracao_ms,at); who <- actor(a$quem,at)
        prompt <<- c(prompt,paste(who$nome,who$aparencia),line(a,paste(who$nome,a$gesto,a$expressao)))
        refs <<- union(refs,who$imagem_ref)
      })
      unique_ids(p$falas,paste0(path,"/falas"))
      events(p$falas,paste0(path,"/falas"),function(f,at) {
        clock(f,p$duracao_ms,at); who <- actor(f$quem,at)
        key <- .gen_sb_key("voz",scene$id,p$id,f$id)
        nodes[[key]] <<- voice_node(key,f,who,own)
        inputs[[key]] <<- .gen_sb_ref(key)
        elements[[key]] <<- layer(key,who$nome,"voice",f$inicio_ms,f$fim_ms-f$inicio_ms,
          f$recorte_ms %||% 0L,f$volume_pct %||% 100L,take(f$arquivo_aprovado,"audio",at),cue=f)
        prompt <<- c(prompt,line(f,paste(who$nome,f$texto,f$interpretacao)))
        if (managed) elements[[key]]$speech_id <<- key
        subtitle(f,who,key,p$id)
        if (!managed && isTRUE(s$legendas)) captions[[key]] <<- text_layer(.gen_sb_key("legenda",scene$id,p$id,f$id),
          f$texto,"caption",f$inicio_ms,f$fim_ms)
      })
      for (f in scene$falas) {
        a <- max(begin[[p$id]],f$inicio_ms); b <- min(end[[p$id]],f$fim_ms)
        if (a<b) prompt <- c(prompt,paste0(a-begin[[p$id]],"–",b-begin[[p$id]]," ms. ",
          cast[[f$quem]]$nome,": ",f$texto," ",f$interpretacao))
      }
      type <- p$visual %||% "video"
      if (type!="nenhum") {
        key <- .gen_sb_key("visual",scene$id,p$id)
        kind <- if (type=="imagem") "image" else "video"
        image <- take(p$imagem_ref,"image",paste0(path,"/imagem_ref"))
        additions <- if (kind=="image") lapply(union(image,refs),function(r)add("reference_image",r,"asset")) else
          if (!is.null(image)) list(add("video_image",image,"asset")) else list()
        if (kind=="video" && length(refs) && is.null(image)) {
          first <- .gen_sb_key("quadro",scene$id,p$id)
          nodes[[first]] <<- generator(first,"image",p$titulo,paste(c(p$titulo,prompt),collapse="\n"),
            profiles$imagem,lapply(refs,function(r)add("reference_image",r,"asset")),owner=own)
          additions <- list(add("video_image","quadro","input"))
        }
        n <- generator(key,kind,p$titulo,paste(c(p$titulo,prompt),collapse="\n"),profiles[[type]],additions,owner=own)
        if (kind=="video" && length(refs) && is.null(image)) n$inputs <- list(quadro=.gen_sb_ref(first))
        nodes[[key]] <<- n; inputs[[key]] <<- .gen_sb_ref(key)
        elements <- c(list(layer(key,p$titulo,kind,0L,p$duracao_ms,volume=0L,
          asset=take(p$arquivo_aprovado,kind,paste0(path,"/arquivo_aprovado")))),elements)
      } else if (!is.null(p$arquivo_aprovado) || !is.null(p$imagem_ref)) fail(path,"Um plano sem faixa visual não pode fixar imagem ou vídeo.")
      unique_ids(p$textos,paste0(path,"/textos"))
      events(p$textos,paste0(path,"/textos"),function(t,at) {
        clock(t,p$duracao_ms,at); k <- .gen_sb_key("texto",scene$id,p$id,t$id)
        captions[[k]] <<- text_layer(k,t$texto,t$tipo %||% "caption",t$inicio_ms,t$fim_ms)
      })
      parts[[p$id]] <<- list(id=p$id,name=p$titulo,minimum_ms=p$duracao_ms,elements=unname(c(elements,captions)),
        edited=as.list(c("minimum_ms","order")),ignored=list())
    })
    distribute <- function(event,key,occ,name,role,asset,path,caption=NULL) {
      clock(event,max(end),path)
      for (p in names(parts)) {
        a <- max(begin[[p]],event$inicio_ms); b <- min(end[[p]],event$fim_ms)
        if (a>=b) next
        slot <- .gen_sb_key(role,scene$id,occ,p)
        inputs[[slot]] <<- .gen_sb_ref(key)
        offset <- a-event$inicio_ms
        e <- layer(slot,name,role,a-begin[[p]],b-a,(event$recorte_ms %||% 0)+offset,event$volume_pct %||% 100L,
                   asset,offset,event$fim_ms-b,event)
        if (managed && role=="voice") e$speech_id <- key
        parts[[p]]$elements <<- c(parts[[p]]$elements,list(e))
        if (!is.null(caption)) parts[[p]]$elements <<- c(parts[[p]]$elements,
          list(text_layer(.gen_sb_key("legenda",slot),caption,"caption",e$start_ms,e$start_ms+e$duration_ms)))
      }
    }
    events(scene$falas,paste0(scpath,"/falas"),function(f,path) {
      who <- cast[[f$quem]]; key <- .gen_sb_key("fala",scene$id,f$id)
      nodes[[key]] <<- voice_node(key,f,who)
      subtitle(f,who,key)
      distribute(f,key,f$id,who$nome,"voice",take(f$arquivo_aprovado,"audio",path),path,
                 if (!managed && isTRUE(s$legendas)) f$texto)
    })
    unique_ids(scene$musicas,paste0(scpath,"/musicas"))
    events(scene$musicas,paste0(scpath,"/musicas"),function(m,path) {
      clock(m,max(end),path); k <- .gen_sb_key("musica",scene$id,m$id)
      seconds <- ceiling(((m$recorte_ms %||% 0) + m$fim_ms - m$inicio_ms) / 1000)
      if (identical(profiles$musica$servico, "local-native"))
        seconds <- max(gen_block_contracts("gen_music", 2L)$arguments$properties$duration_seconds$minimum, seconds)
      nodes[[k]] <<- generator(k,"music",m$nome,m$direcao,profiles$musica,
        parameters=list(instrumental=TRUE,duration_seconds=seconds))
      distribute(m,k,m$id,m$nome,"music",take(m$arquivo_aprovado,"audio",path),path)
    })
    unique_ids(scene$efeitos,paste0(scpath,"/efeitos"))
    events(scene$efeitos,paste0(scpath,"/efeitos"),function(e,path) {
      k <- .gen_sb_key("efeito",scene$id,e$id)
      parameters <- list()
      if (identical(profiles$efeito$servico, "local-native")) {
        # One effect can be reused at different offsets in several shots.
        spans <- vapply(e$entradas, function(cue) (cue$recorte_ms %||% 0) + cue$fim_ms - cue$inicio_ms, numeric(1))
        minimum <- gen_block_contracts("gen_sfx", 2L)$arguments$properties$duration_seconds$minimum
        parameters$duration_seconds <- max(minimum, ceiling(max(spans) / 100) / 10)
      }
      nodes[[k]] <<- generator(k,"sfx",e$nome,e$direcao,profiles$efeito,parameters=parameters)
      unique_ids(e$entradas,paste0(path,"/entradas"))
      events(e$entradas,paste0(path,"/entradas"),function(cue,at) {
        distribute(cue,k,.gen_sb_key("uso",e$id,cue$id),e$nome,"sound",take(e$arquivo_aprovado,"audio",path),at)
      })
    })
    doc <- list(format="genflow-composition",schema_version=1L,layout="timed",
      canvas=list(width=s$quadro$largura %||% 1920L,height=s$quadro$altura %||% 1080L),
      parts=unname(parts),ignored=list(),order_edited=TRUE)
    if (managed) {
      cfg <- list(cues=unname(cues))
      if (!is.null(track$trechos)) {
        cfg$cues <- track$trechos
        for (i in seq_along(cfg$cues)) {
          cue <- cfg$cues[[i]]
          if (!is.null(cue$input)) fail(scpath,"Use texto literal nos trechos do roteiro.")
          if (!is.null(cue$plan) && !cue$plan %in% names(shots)) fail(scpath,"O plano da legenda não existe.")
          limit <- if (is.null(cue$plan)) max(end) else shots[[cue$plan]]$duracao_ms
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
      if (length(track$estilo)) cfg$style <- track$estilo
      track_id <- .gen_sb_key("legendas",scene$id)
      nodes[[track_id]] <- .gen_sb_node(track_id,"subtitles","Legendas",cfg,texts)
      inputs$subtitles <- .gen_sb_ref(track_id)
    }
    nodes[[scene_id]] <- .gen_sb_node(scene_id,"scene",scene$titulo,list(document=doc),inputs)
    if (managed) nodes[[scene_id]]$contract_version <- 2L
    groups[[scene_id]] <<- nodes
    sequence[[scene_id]] <<- .gen_sb_ref(scene_id)
  })
  resources <- list()
  if (sum(lengths(groups))+2L<=100L) {
    producers <- do.call(c,unname(groups))
  } else for (id in names(groups)) {
    group <- groups[[id]]; key <- paste0("w_",id)
    out <- .gen_sb_node("saida","output","Cena",list(),list(cena=.gen_sb_ref(id)))
    resources <- c(resources,list(list(key=key,kind="workflow",name=group[[id]]$label,
      body=list(schema_version=1L,nodes=unname(c(group,list(out)))))))
    producers[[id]] <- .gen_sb_node(id,"subworkflow",group[[id]]$label,list(workflow_id=key))
    sequence[[id]] <- .gen_sb_ref(id,"cena")
  }
  producers$ordem_cenas <- .gen_sb_node("ordem_cenas","list","Ordem das cenas",
    list(kind="json",order=as.list(names(sequence))),sequence)
  producers$saida <- .gen_sb_node("saida","output","Cenas do episódio",list(),list(cenas=.gen_sb_ref("ordem_cenas","list")))
  body <- list(schema_version=1L,nodes=unname(producers),ui=list(scene_order="ordem_cenas"),storyboard=s)
  list(format="genflow-studio-definition",schema_version=1L,source="draft",
    root=list(kind="workflow",name=s$titulo,body=body),resources=resources,
    assets=unname(lapply(assets,function(a)list(key=a$id,kind=a$tipo,sha256=a$sha256))))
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
  if (length(errors)) return(invalid(errors))
  tryCatch({
    .genflow_validate_portable(s)
    value <- .gen_sb_expand(s)
    if (!is.null(s$edicoes)) value <- .gen_sb_apply_edits(value,s$edicoes)
    r <- gen_validate_structure(value,require_output=TRUE,check_capabilities=check_capabilities,purpose=purpose)
    if (r$valid) r$document <- value
    r
  },genflow_validation_error=function(e)invalid(e$errors),
    error=function(e)invalid(list(.gen_sb_issue("","Confira a estrutura e os valores portáteis do documento."))))
}
