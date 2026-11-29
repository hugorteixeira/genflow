# Portable editorial overrides address fields by name and timeline elements by
# ID. Reordering/replacing an array is an explicit edit to the whole sequence.
.gen_sb_model <- function(doc) {
  clean <- function(n) {
    n$position <- NULL
    if (length(n$ui$plan_views)) n$ui$plan_views <- lapply(n$ui$plan_views,function(v)
      as.list(sort(names(v$positions) %||% character())))
    if (!length(n$ui)) n$ui <- NULL
    n$config <- .gen_sb_object(n$config); n$inputs <- .gen_sb_object(n$inputs)
    if (is.list(n$config$ai)) {
      a <- n$config$ai
      if (is.null(a$parameters$parameter_schema)) a$parameters$parameter_schema <- NULL
      a$parameters <- .gen_sb_object(a$parameters); n$config$ai <- a
    }
    n
  }
  body <- doc$root$body
  ui <- body$ui; ui$viewport <- ui$text_editor <- NULL
  res <- lapply(doc$resources,function(r) {
    if (identical(r$description,"")) r$description <- NULL
    if (!length(r$tags)) r$tags <- NULL
    if (r$kind=="workflow") r$body$nodes <- lapply(r$body$nodes,clean)
    r
  })
  list(pecas=.gen_sb_object(.gen_sb_index(lapply(body$nodes,clean))),ui=.gen_sb_object(ui),
       recursos=.gen_sb_object(stats::setNames(res,vapply(res,`[[`,character(1),"key"))))
}

.gen_sb_differences <- function(old,new,path=list()) {
  if (.gen_json_equal(old,new)) return(list())
  if (!is.null(names(old)) && !is.null(names(new)) && is.list(old) && is.list(new)) {
    out <- list()
    for (k in union(names(old),names(new))) {
      at <- c(path,list(k))
      if (!k %in% names(new)) out <- c(out,list(list(caminho=at,remover=TRUE)))
      else if (!k %in% names(old)) out <- c(out,list(list(caminho=at,valor=new[[k]])))
      else out <- c(out,.gen_sb_differences(old[[k]],new[[k]],at))
    }
    return(out)
  }
  ids <- function(x) {
    if (length(x) && is.list(x) && is.null(names(x)) && all(vapply(x,function(e)
      is.list(e) && .gen_scalar(e$id),logical(1)))) vapply(x,`[[`,character(1),"id")
  }
  keys <- ids(old)
  if (length(keys) && !anyDuplicated(keys) && identical(keys,ids(new))) {
    out <- list()
    for (i in seq_along(keys)) out <- c(out,.gen_sb_differences(old[[i]],new[[i]],c(path,list(list(id=keys[i])))))
    return(out)
  }
  list(list(caminho=path,valor=new))
}

.gen_sb_apply_edits <- function(doc,edits) {
  invalid <- function() .gen_validation_stop(list(.gen_sb_issue("/edicoes","A edição não corresponde à estrutura do storyboard.")))
  if (!identical(names(edits),"alteracoes") || !is.list(edits$alteracoes) ||
      !is.null(names(edits$alteracoes)) || length(edits$alteracoes)>8192L) invalid()
  m <- .gen_sb_model(doc)
  set <- function(value,path,op) {
    k <- path[[1L]]
    if (is.list(k)) {
      if (!identical(names(k),"id") || !.gen_scalar(k$id) || !is.list(value)) invalid()
      k <- which(vapply(value,function(e)is.list(e) && identical(e$id,k$id),logical(1)))
      if (length(k)!=1L) invalid()
    } else if (!.gen_scalar(k) || !nzchar(k)) invalid()
    if (!is.list(value)) invalid()
    if (length(path)>1L) {
      if (is.null(value[[k]])) invalid()
      value[[k]] <- set(value[[k]],path[-1L],op)
    } else if (isTRUE(op$remover)) value[[k]] <- NULL else value[k] <- list(op$valor)
    value
  }
  for (op in edits$alteracoes) {
    if (!is.list(op) || !is.list(op$caminho) || !length(op$caminho) || length(op$caminho)>48L ||
        !.gen_scalar(op$caminho[[1L]]) || !op$caminho[[1L]] %in% names(m) ||
        !(setequal(names(op),c("caminho","valor")) || setequal(names(op),c("caminho","remover")) && isTRUE(op$remover))) invalid()
    m <- set(m,op$caminho,op)
  }
  restore <- function(n) {
    if (length(n$ui$plan_views)) n$ui$plan_views <- lapply(n$ui$plan_views,function(ids) {
      if (!is.list(ids) || !all(vapply(ids,.gen_scalar,logical(1)))) invalid()
      list(positions=.gen_sb_object(stats::setNames(lapply(seq_along(ids),function(i)
        list(x=((i-1L)%%4L)*280,y=((i-1L)%/%4L)*180)),unlist(ids))))
    })
    n
  }
  doc$root$body$nodes <- unname(lapply(m$pecas,restore)); doc$root$body$ui <- m$ui
  doc$resources <- unname(lapply(m$recursos,function(r) {
    if (identical(r$kind,"workflow")) r$body$nodes <- lapply(r$body$nodes,restore)
    r
  }))
  doc
}

#' @rdname gen_storyboard_schema
#' @param bundle Exported workflow bundle containing its authored storyboard.
#' @return `gen_storyboard_source()` returns the rebuildable storyboard,
#' including subsequent editorial changes and stable content references.
#' @export
gen_storyboard_source <- function(bundle) {
  if (.gen_scalar(bundle)) bundle <- gen_parse_json(bundle)
  s <- bundle$root$body$storyboard
  if (!identical(s$format,"genflow-storyboard"))
    .gen_validation_stop(list(.gen_sb_issue("/root/body/storyboard","Workflow sem storyboard de origem.")))
  s$edicoes <- NULL
  errors <- .gen_schema_errors(s,gen_storyboard_schema())
  if (length(errors)) .gen_validation_stop(errors)
  base <- .gen_sb_expand(s)
  assets <- list(); resources <- list()
  for (a in bundle$assets) {
    found <- Filter(function(f)identical(f$tipo,a$kind) && identical(f$sha256,a$sha256),s$arquivos)
    key <- if (length(found)) found[[1]]$id else .gen_sb_key("a",a$kind,a$sha256)
    if (!length(found)) s$arquivos <- c(s$arquivos,list(list(id=key,tipo=a$kind,sha256=a$sha256)))
    assets[[a$key]] <- key
  }
  archived <- .gen_sb_index(bundle$root$body$nodes)
  for (n in base$root$body$nodes) if (n$type=="subworkflow" && identical(archived[[n$id]]$type,"subworkflow"))
    resources[[archived[[n$id]]$config$workflow_id]] <- n$config$workflow_id
  for (r in bundle$resources) if (is.null(resources[[r$key]])) resources[[r$key]] <- r$key
  bundle$root$body <- gen_remap_definition(bundle$root$body,"workflow",resources,assets)
  bundle$resources <- lapply(bundle$resources,function(r) {
    r$key <- resources[[r$key]]; r$body <- gen_remap_definition(r$body,r$kind,resources,assets); r
  })
  changes <- .gen_sb_differences(.gen_sb_model(base),.gen_sb_model(bundle))
  if (length(changes)) s$edicoes <- list(alteracoes=changes)
  s
}
