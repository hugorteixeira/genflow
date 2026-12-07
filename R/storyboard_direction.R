# Contracts for individual LLM calls are derived from the production document.
# Registry bindings and the source digest are supplied by the caller, never by a model.
.gen_sb_required <- function(schema, keys) {
  schema$required <- as.list(union(unlist(schema$required,use.names=FALSE),keys))
  schema
}
.gen_sb_subset <- function(schema, keys, required=keys) {
  schema$properties <- schema$properties[keys]; schema$required <- as.list(required)
  schema
}

#' Plan and review an audiovisual adaptation of an approved screenplay
#'
#' All functions run offline. A caller can submit each returned prompt to its
#' chosen text model and retain the validated response before the next call.
#' @param stage Direction for the whole film, a scene, an independent review, or a scene repair.
#' @param screenplay A literary screenplay v1 as JSON text or a parsed document.
#' @param direction Validated film direction returned by the direction stage.
#' @param scene_id The source scene ID.
#' @param scene The proposed scene being reviewed or repaired.
#' @param findings Review findings or validation diagnostics for a scene.
#' @param previous_scene Previous completed scene, used for continuity across cuts.
#' @param production Optional trusted production bindings (assets, profiles, canvas and subtitle settings).
#' @param prompt_overrides Optional named list of custom editorial instructions overriding
#'   `authoring` (`decoupage_authoring`) or the active stage (`decoupage_direction`,
#'   `decoupage_scene`, `decoupage_review`, `decoupage_repair`) while preserving schema,
#'   example output and author data.
#' @param scenes Ordered list of planned scenes.
#' @param document A proposed storyboard.
#' @return A JSON Schema, prompt, assembled storyboard, or validation report.
#' @export
gen_decoupage_schema <- function(stage=c("direction","scene","review","repair")) {
  stage <- match.arg(stage)
  board <- gen_storyboard_schema()
  if (stage=="direction") {
    schema <- .gen_sb_subset(board,c("style","characters","locations","props","continuity_rules","reveals"),c("style","characters","locations","continuity_rules","reveals"))
    char <- schema$properties$characters$items
    char$properties$voice_profile <- NULL
    char <- .gen_sb_required(char,c("source_character_id","screen_presence","personality","voice"))
    physical <- c("appearance","relative_scale","height_cm")
    char$allOf <- list(list('if'=list(properties=list(screen_presence=list(enum=list("on_screen"))),required=list("screen_presence")),
      `then`=list(properties=stats::setNames(rep(list(TRUE),length(physical)),physical),required=as.list(physical))))
    schema$properties$characters$items <- char
    return(schema)
  }
  if (stage=="review") {
    text <- list(type="string",pattern="\\S",maxLength=2000L)
    finding <- list(type="object",additionalProperties=FALSE,required=list("element_id","issue","correction"),
      properties=list(element_id=text,shot_id=text,issue=text,correction=text))
    return(list(type="object",additionalProperties=FALSE,required=list("scene_id","findings"),
      properties=list(scene_id=text,findings=list(type="array",maxItems=100L,items=finding))))
  }
  sc <- .gen_sb_required(board$properties$scenes$items,c("source_scene_id","purpose","location_ref","lighting","entry_state","exit_state"))
  shot <- .gen_sb_required(sc$properties$shots$items,c("source_refs","visual_mode","purpose","cut"))
  visual <- c("opening_frame","closing_frame","camera","blocking","performances","stage")
  shot$allOf <- list(list('if'=list(properties=list(visual_mode=list(enum=list("video","image"))),required=list("visual_mode")),
    `then`=list(properties=stats::setNames(rep(list(TRUE),length(visual)),visual),required=as.list(visual))))
  shot$properties$camera <- .gen_sb_required(shot$properties$camera,"angle")
  shot$properties$performances$items <- .gen_sb_required(shot$properties$performances$items,"mode")
  for (kind in c("dialogue","effects","music")) {
    sc$properties$audio_cues$properties[[kind]]$items <- .gen_sb_required(sc$properties$audio_cues$properties[[kind]]$items,"source_refs")
  }
  sc$properties$audio_cues$properties$dialogue$items <- .gen_sb_required(sc$properties$audio_cues$properties$dialogue$items,c("delivery","placement"))
  shot$properties$audio_cues$properties$dialogue$items <- sc$properties$audio_cues$properties$dialogue$items
  shot$properties$titles$items <- .gen_sb_required(shot$properties$titles$items,"source_refs")
  sc$properties$shots$items <- shot
  sc
}

.gen_sb_screenplay <- function(screenplay) {
  if (.gen_scalar(screenplay)) screenplay <- gen_parse_json(screenplay)
  report <- gen_validate_screenplay(screenplay)
  if (!report$valid) .gen_validation_stop(report$errors)
  screenplay
}
.gen_sb_source <- function(s) {
  canonical <- function(x) {
    if (!is.list(x)) return(x)
    if (!is.null(names(x))) x <- x[order(names(x),method="radix")]
    y <- lapply(x,canonical); names(y) <- names(x); y
  }
  bytes <- charToRaw(enc2utf8(as.character(jsonlite::toJSON(canonical(s),auto_unbox=TRUE,null="null",digits=NA))))
  list(id=s$id,sha256=paste0(openssl::sha256(bytes)))
}
.gen_sb_ids <- function(items) vapply(items,function(x)x$id,character(1))
.gen_sb_scene_id <- function(id) if (nchar(id)<=48L) id else .gen_sb_key("scene",id)
.gen_sb_data <- function(value) if (.gen_scalar(value)) gen_parse_json(value) else value

#' @rdname gen_decoupage_schema
#' @export
gen_decoupage_prompt <- function(screenplay,stage=c("direction","scene","review","repair"),direction=NULL,
                                  scene_id=NULL,scene=NULL,findings=NULL,production=NULL,previous_scene=NULL,
                                  prompt_overrides=NULL) {
  stage <- match.arg(stage); screenplay <- .gen_sb_screenplay(screenplay)
  guide <- system.file("storyboard","v2","prompts",package="genflow",mustWork=TRUE)
  read <- function(name) readLines(file.path(guide,paste0(name,".md")),warn=FALSE,encoding="UTF-8")
  pick <- function(name) {
    if (is.list(prompt_overrides) || is.character(prompt_overrides)) {
      custom <- prompt_overrides[[paste0("decoupage_", name)]] %||% prompt_overrides[[name]]
      if (!is.null(custom)) return(.gen_validate_custom_instructions(custom, paste0("prompt_overrides$", name)))
    }
    read(name)
  }
  schema <- gen_decoupage_schema(stage)
  input <- list(language=screenplay$language,title=screenplay$title)
  if (stage=="direction") input$screenplay <- screenplay else {
    source <- .gen_sb_index(screenplay$scenes)[[scene_id]]
    if (is.null(source)) stop("Unknown source scene.",call.=FALSE)
    input$source_scene <- source
    input$production_scene_id <- .gen_sb_scene_id(scene_id)
    input$film_direction <- direction
    input$scene_order <- as.list(.gen_sb_ids(screenplay$scenes))
    if (stage %in% c("review","repair")) input$proposed_scene <- scene
    if (length(findings)) input$findings <- findings
    if (!is.null(previous_scene)) {
      last <- utils::tail(previous_scene$shots,1L)[[1L]]
      input$previous_scene <- list(source_scene_id=previous_scene$source_scene_id,
        exit_state=previous_scene$exit_state,closing_frame=last$closing_frame,cut=last$cut)
    }
    ordered <- unname(screenplay$scenes)
    i <- match(scene_id,.gen_sb_ids(ordered))
    if (i<length(ordered)) {
      following <- ordered[[i+1L]]
      input$next_scene <- list(id=following$id,heading=following$heading,first_element=following$elements[[1L]])
    }
  }
  catalog <- production$reference_catalog %||% production$assets
  if (length(catalog)) input$production <- list(reference_catalog=unname(lapply(catalog,
    function(a)a[intersect(names(a),c("id","kind","name","description"))])))
  json <- function(x) as.character(jsonlite::toJSON(x,auto_unbox=TRUE,null="null",digits=NA))
  example <- jsonlite::read_json(system.file("storyboard","v2","example.json",package="genflow",mustWork=TRUE))
  shape <- switch(stage,direction=example$direction,review=example$review,example$scenes[[1L]])
  paste(c(pick("authoring"),pick(stage),"OUTPUT JSON SCHEMA",json(schema),
    "EXAMPLE OUTPUT (unrelated film; use the author data for all IDs and facts)",json(shape),
    "AUTHOR DATA",json(input)),collapse="\n")
}

.gen_sb_direction_errors <- function(s,screenplay=NULL,complete=TRUE) {
  errors <- list()
  issue <- function(path,reason) errors[[length(errors)+1L]] <<- .gen_sb_issue(path,reason)
  if (is.null(s$source_screenplay) && is.null(screenplay)) return(errors)
  fields <- gen_decoupage_schema("direction")$properties
  direction <- s[intersect(names(s),names(fields))]
  # Production may bind voice models to roles; those bindings are not model output.
  if (!is.null(direction$characters)) direction$characters <- lapply(direction$characters,function(x){x$voice_profile <- NULL;x})
  errors <- .gen_schema_errors(direction,gen_decoupage_schema("direction"))
  scene_schema <- gen_decoupage_schema("scene")
  for (i in seq_along(s$scenes)) errors <- c(errors,.gen_schema_errors(s$scenes[[i]],scene_schema,paste0("/scenes/",i-1L)))
  if (length(errors)) return(errors)
  source <- if (!is.null(screenplay)) .gen_sb_index(screenplay$scenes)
  cast <- .gen_sb_index(s$characters); locations <- .gen_sb_ids(s$locations)
  mapped <- vapply(cast,function(x)x$source_character_id,character(1))
  if (anyDuplicated(names(cast)) || anyDuplicated(mapped) || anyDuplicated(locations)) issue("/characters","Identidades de personagens e cenários devem ser únicas.")
  if (!is.null(screenplay)) {
    if (!.gen_json_equal(.gen_sb_source(screenplay),s$source_screenplay)) issue("/source_screenplay","A versão do roteiro é diferente da versão usada na decupagem.")
    if (!setequal(mapped,.gen_sb_ids(screenplay$characters))) issue("/characters","Cada personagem do roteiro precisa de uma única ficha.")
    ids <- unname(vapply(s$scenes,function(x)x$source_scene_id,character(1)))
    if ((complete && !identical(ids,unname(names(source)))) || anyDuplicated(ids) || !all(ids %in% names(source)))
      issue("/scenes","Preserve a ordem e as identidades das cenas do roteiro.")
  }
  shown <- character()
  for (i in seq_along(s$scenes)) {
    sc <- s$scenes[[i]]; path <- paste0("/scenes/",i-1L)
    if (!identical(sc$id,.gen_sb_scene_id(sc$source_scene_id))) issue(paste0(path,"/id"),"Use o identificador de cena indicado no pedido.")
    if (!sc$location_ref %in% locations) issue(paste0(path,"/location_ref"),"Cenário desconhecido.")
    original <- source[[sc$source_scene_id]]
    elements <- .gen_sb_index(original$elements)
    first_shot <- integer(); pictured <- character(); spoken <- character(); heard <- character(); titled <- character()
    refs <- function(x,at) {
      result <- character()
      for (ref in x$source_refs) {
        if (ref$scene_id != sc$source_scene_id || (!is.null(original) && !ref$element_id %in% names(elements)))
          issue(paste0(at,"/source_refs"),"A referência não pertence a esta cena do roteiro.")
        result <- c(result,ref$element_id)
      }
      result
    }
    cues <- function(cues,at) {
      for (kind in names(cues)) for (j in seq_along(cues[[kind]])) {
        cue <- cues[[kind]][[j]]; p <- paste0(at,"/",kind,"/",j-1L)
        keys <- refs(cue,p)
        if (kind %in% c("music","effects")) heard <<- union(heard,keys)
        if (kind=="dialogue" && !is.null(original)) {
          e <- if (length(keys)==1L) elements[[keys[[1L]]]]
          who <- cast[[cue$speaker_id]]
          if (!identical(e$type,"dialogue") || !identical(e$text,cue$text) ||
              !identical(e$speaker_id,who$source_character_id) || any(keys %in% spoken))
            issue(p,"Grave cada fala uma vez, com as palavras e o personagem do roteiro.")
          spoken <<- c(spoken,keys)
        }
      }
    }
    cues(sc$audio_cues,paste0(path,"/audio_cues"))
    for (j in seq_along(sc$shots)) {
      p <- sc$shots[[j]]; at <- paste0(path,"/shots/",j-1L)
      keys <- refs(p,at)
      first_shot[setdiff(keys,pictured)] <- j
      pictured <- union(pictured,keys)
      visible <- unique(vapply(c(p$blocking,p$performances),function(a)a$character_id,character(1)))
      if (any(vapply(cast[intersect(visible,names(cast))],function(a)identical(a$screen_presence,"voice_only"),logical(1))))
        issue(paste0(at,"/blocking"),"Uma voz fora de quadro não pode aparecer como personagem visível.")
      if (!all(visible %in% names(cast))) issue(paste0(at,"/blocking"),"Personagem visível sem ficha.")
      if (p$visual_mode=="none" && length(visible)) issue(at,"Uma faixa sem imagem não pode mostrar personagens.")
      if (p$visual_mode=="image" && (!identical(p$opening_frame,p$closing_frame) || length(p$camera$movements) ||
          any(vapply(p$performances,function(a) identical(a$mode,"movement"),logical(1)))))
        issue(at,"Uma imagem fixa conserva o mesmo quadro e admite apenas poses.")
      for (rule in s$reveals) {
        key <- paste(rule$character_id,rule$at$scene_id,rule$at$element_id)
        on_cue <- identical(sc$source_scene_id,rule$at$scene_id) && rule$at$element_id %in% keys
        before <- complete || is.null(source) || match(sc$source_scene_id,names(source)) <= match(rule$at$scene_id,names(source))
        if (isTRUE(before) && rule$character_id %in% visible && !key %in% shown && !on_cue)
          issue(at,"O personagem aparece antes da revelação planejada.")
        if (on_cue && rule$character_id %in% visible) shown <- union(shown,key)
      }
      cues(p$audio_cues,paste0(at,"/audio_cues"))
      for (caption in p$titles) {
        keys <- refs(caption,paste0(at,"/titles")); titled <- c(titled,keys)
        for (k in keys) if (identical(elements[[k]]$type,"on_screen_text") && !identical(elements[[k]]$text,caption$text))
          issue(paste0(at,"/titles"),"Preserve o texto de tela do roteiro.")
      }
    }
    action_ids <- .gen_sb_ids(Filter(function(e)e$type %in% c("action","transition"),original$elements))
    on_screen <- first_shot[intersect(action_ids,names(first_shot))]
    if (length(on_screen)>1L && any(diff(on_screen)<0))
      issue(path,paste("A ordem das ações nos planos diverge do roteiro em",names(on_screen)[which(diff(on_screen)<0)[1L]+1L]))
    for (e in original$elements) {
      recorded <- switch(e$type,dialogue=spoken,sound=heard,on_screen_text=titled,pictured)
      if (!e$id %in% recorded) issue(path,paste("Faltou representar o elemento",e$id,e$type))
    }
  }
  for (rule in s$reveals) {
    key <- paste(rule$character_id,rule$at$scene_id,rule$at$element_id)
    if (!rule$character_id %in% names(cast) || complete && !key %in% shown)
      issue("/reveals","A revelação precisa de um plano que mostre o personagem no elemento indicado.")
  }
  errors
}

#' @rdname gen_decoupage_schema
#' @export
gen_validate_decoupage <- function(document,screenplay) {
  s <- .gen_sb_screenplay(screenplay)
  value <- tryCatch(.gen_sb_data(document),error=function(e)NULL)
  errors <- .gen_schema_errors(value,gen_storyboard_schema())
  if (!length(errors)) errors <- .gen_sb_direction_errors(value,s)
  if (!length(errors)) errors <- gen_compile_storyboard(value,check_capabilities=FALSE,purpose="authoring")$errors
  list(valid=!length(errors),errors=errors)
}

.gen_sb_assemble <- function(s,direction,scenes,production) {
  bindings <- c("profiles","assets","canvas","subtitle_track","subtitles")
  if (length(setdiff(names(production),bindings))) stop("Unknown production binding.",call.=FALSE)
  c(list(format="genflow-storyboard",schema_version=2L,title=s$title,source_screenplay=.gen_sb_source(s)),
    direction,production,list(scenes=unname(scenes)))
}

#' @rdname gen_decoupage_schema
#' @export
gen_assemble_storyboard <- function(screenplay,direction,scenes,production=NULL) {
  s <- .gen_sb_screenplay(screenplay)
  board <- .gen_sb_assemble(s,direction,scenes,production)
  checked <- gen_validate_decoupage(board,s)
  if (!checked$valid) .gen_validation_stop(checked$errors)
  board
}


#' @rdname gen_decoupage_schema
#' @export
gen_validate_decoupage_stage <- function(document,screenplay,stage=c("direction","scene","review","repair"),
                                         direction=NULL,scene_id=NULL,scene=NULL,production=NULL) {
  stage <- match.arg(stage); s <- .gen_sb_screenplay(screenplay)
  x <- tryCatch(.gen_sb_data(document),error=function(e)NULL)
  errors <- .gen_schema_errors(x,gen_decoupage_schema(stage))
  add <- function(path,message) errors[[length(errors)+1L]] <<- .gen_sb_issue(path,message)
  if (!length(errors)) {
    if (stage=="direction") {
      mapped <- vapply(x$characters,function(a)a$source_character_id,character(1))
      if (!setequal(mapped,.gen_sb_ids(s$characters)) || anyDuplicated(mapped) || anyDuplicated(.gen_sb_ids(x$characters)))
        add("/characters","Vincule exatamente uma ficha a cada personagem do roteiro.")
      if (anyDuplicated(.gen_sb_ids(x$locations)) || !length(x$locations)) add("/locations","Declare os cenários usados com IDs únicos.")
      if (anyDuplicated(vapply(x$reveals,function(r)r$character_id,character(1)))) add("/reveals","A primeira aparição de um personagem ocorre uma vez.")
      for (rule in x$reveals) {
        origin <- .gen_sb_index(s$scenes)[[rule$at$scene_id]]
        if (!rule$character_id %in% .gen_sb_ids(x$characters) || !rule$at$element_id %in% .gen_sb_ids(origin$elements))
          add("/reveals","A revelação deve identificar personagem, cena e elemento existentes.")
      }
      for (a in x$characters) if (a$screen_presence=="voice_only" &&
          (isTRUE(a$generate_reference) || !is.null(a$image_ref) || length(a$model_views)))
        add("/characters","Reserve referências visuais para personagens em quadro.")
      assets <- .gen_sb_index(production$assets)
      for (a in c(x$characters,x$locations,x$props)) for (field in c("image_ref","voice_ref","model_ref")) {
        key <- a[[field]]; kind <- switch(field,image_ref="image",voice_ref="audio",model_ref="model3d")
        if (!is.null(key) && !identical(assets[[key]]$kind,kind)) add(paste0("/",field),"Use uma referência do catálogo fornecido.")
      }
      for (group in c("characters","locations","props")) for (i in seq_along(x[[group]])) {
        views <- x[[group]][[i]]$model_views
        for (side in names(views)) if (!identical(assets[[views[[side]]]]$kind,"image"))
          add(paste0("/",group,"/",i-1L,"/model_views/",side),"Vincule uma imagem existente no catálogo fornecido.")
      }
    } else if (stage=="review") {
      original <- .gen_sb_index(s$scenes)[[scene_id]]
      if (!identical(x$scene_id,scene_id)) add("/scene_id","A revisão deve identificar a cena solicitada.")
      shots <- if (is.list(scene) && is.list(scene$shots)) Filter(function(p)is.list(p) && .gen_scalar(p$id),scene$shots) else list()
      for (f in x$findings) if (!f$element_id %in% .gen_sb_ids(original$elements) ||
          !is.null(f$shot_id) && !f$shot_id %in% .gen_sb_ids(shots)) add("/findings","O apontamento deve se referir a esta cena e a um plano existente.")
    } else {
      for (rule in direction$reveals) if (identical(rule$at$scene_id,scene_id)) {
        released <- any(vapply(x$shots,function(shot) {
          visible <- vapply(c(shot$blocking,shot$performances),function(a)a$character_id,character(1))
          rule$character_id %in% visible && any(vapply(shot$source_refs,function(r) identical(r$element_id,rule$at$element_id),logical(1)))
        },logical(1)))
        if (!released) add("/shots","Mostre a revelação no elemento indicado pela direção.")
      }
      if (!identical(x$source_scene_id,scene_id)) add("/source_scene_id","A resposta deve cobrir a cena solicitada.")
      value <- .gen_sb_assemble(s,direction,list(x),production)
      errors <- c(errors,.gen_sb_direction_errors(value,s,complete=FALSE))
      # Compilation checks timing, overlaps with speech, resource kinds and ports.
      value$source_screenplay <- NULL
      report <- gen_compile_storyboard(value,check_capabilities=FALSE,purpose="authoring")
      errors <- c(errors,report$errors)
    }
  }
  list(valid=!length(errors),errors=errors)
}

