.gen_subtitle_errors <- function(cues) {
  errors <- list()
  ids <- character()
  for (i in seq_along(cues)) {
    cue <- cues[[i]]
    issue <- function(field, reason) errors[[length(errors)+1L]] <<-
      .gen_issue("invalid_subtitles",paste0("/args/cues/",i-1L,"/",field),params=list(reason=reason))
    if (cue$id %in% ids) issue("id","Cada trecho de legenda precisa de um identificador exclusivo.")
    ids <- c(ids,cue$id)
    if (cue$end_ms<=cue$start_ms) issue("end_ms","O fim da legenda precisa vir depois do início.")
    if (is.null(cue$text)==is.null(cue$input) || !is.null(cue$text) && !nzchar(trimws(cue$text)))
      issue("text","Informe o texto da legenda ou uma entrada de texto.")
    if (!is.null(cue$voice_start_ms) && is.null(cue$voice))
      issue("voice_start_ms","Informe a faixa de voz que fornece o relógio do áudio.")
  }
  errors
}

#' Resolve timed subtitle cues to a portable track
#'
#' Times are milliseconds from the scene start, or from a shot named by
#' `plan`. A cue can follow a voice clip's source clock using `voice` and
#' `voice_start_ms`. Text ports are resolved before the track is stored.
#' @param cues List of subtitle entries, as defined by the subtitles block.
#' @param style Optional track typography and background settings.
#' @param inputs Named list of plain text values for cues with an input port.
#' @return A genflow-subtitles version 1 document with text and resolved styling.
#' @export
gen_subtitle_track <- function(cues, style=list(), inputs=list()) {
  args <- list(cues=cues)
  if (length(style)) args$style <- style
  report <- gen_validate_call("subtitles",args,1L)
  if (!report$valid) .gen_validation_stop(report$errors,"subtitles")
  resolved <- lapply(cues,function(cue) {
    if (!is.null(cue$input)) {
      value <- inputs[[cue$input]]
      if (!.gen_scalar(value) || !nzchar(trimws(value)) || nchar(value)>10000L)
        .gen_validation_stop(list(.gen_issue("invalid_subtitles",.gen_pointer("/inputs",cue$input),
          params=list(reason="A entrada deve fornecer texto de legenda entre 1 e 10000 caracteres."))),"subtitles")
      cue$text <- value; cue$input <- NULL
    }
    cue
  })
  defaults <- lapply(gen_block_contracts("subtitles",1L)$arguments$properties$style$properties,`[[`,"default")
  list(format="genflow-subtitles",schema_version=1L,style=utils::modifyList(defaults,style %||% list()),cues=unname(resolved))
}
