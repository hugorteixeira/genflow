# One traversal owns the reference fields of portable definitions. Consumers
# provide storage identities; this module never resolves or reads resources.
.gen_definition_walk <- function(body, kind, visit) {
  if (!.gen_object(body)) return(body)
  if (identical(kind,"agent") && !is.null(body$prompt_version_id))
    body$prompt_version_id <- visit(body$prompt_version_id,"prompt","/prompt_version_id",NULL)
  if (identical(kind,"workflow") && is.list(body$nodes)) for (i in seq_along(body$nodes)) {
    n <- body$nodes[[i]]
    if (!.gen_object(n) || !.gen_object(n$config)) next
    path <- paste0("/nodes/",i-1L,"/config/")
    if (isTRUE(n$type %in% c("subworkflow","foreach")) && !is.null(n$config$workflow_id))
      n$config$workflow_id <- visit(n$config$workflow_id,"workflow",paste0(path,"workflow_id"),n)
    if (isTRUE(n$type %in% c("content","model3d.generate")) && !is.null(n$config$asset_id))
      n$config$asset_id <- visit(n$config$asset_id,"asset",paste0(path,"asset_id"),n)
    if (identical(n$type,"model3d.generate") && .gen_object(n$config$view_assets)) for (side in names(n$config$view_assets))
      n$config$view_assets[[side]] <- visit(n$config$view_assets[[side]],"asset",paste0(path,"view_assets/",side),n)
    field <- if (identical(n$type,"scene")) "document" else if (identical(n$type,"subworkflow")) "scene_edit"
    if (!is.null(field) && .gen_object(n$config[[field]])) {
      doc <- n$config[[field]]
      for (p in seq_along(doc$parts)) if (.gen_object(doc$parts[[p]])) {
        for (j in seq_along(doc$parts[[p]]$elements)) {
          layer <- doc$parts[[p]]$elements[[j]]
          if (.gen_object(layer) && !is.null(layer$asset_id))
            doc$parts[[p]]$elements[[j]]$asset_id <- visit(layer$asset_id,"asset",
              paste0(path,field,"/parts/",p-1L,"/elements/",j-1L,"/asset_id"),n)
        }
      }
      for (j in seq_along(doc$elements)) {
        layer <- doc$elements[[j]]
        if (.gen_object(layer) && !is.null(layer$asset_id))
          doc$elements[[j]]$asset_id <- visit(layer$asset_id,"asset",
            paste0(path,field,"/elements/",j-1L,"/asset_id"),n)
      }
      n$config[[field]] <- doc
    }
    if (identical(n$type,"stage3d.edit")) {
      if (!is.null(n$config$base_asset_id)) n$config$base_asset_id <- visit(n$config$base_asset_id,"asset",paste0(path,"base_asset_id"),n)
      for (j in seq_along(n$config$models)) if (!is.null(n$config$models[[j]]$asset_id))
        n$config$models[[j]]$asset_id <- visit(n$config$models[[j]]$asset_id,"asset",paste0(path,"models/",j-1L,"/asset_id"),n)
    }
    value <- function(v,at) {
      if (.gen_object(v) && !is.null(v$asset)) v$asset <- visit(v$asset,"asset",paste0(path,at,"/asset"),n)
      v
    }
    if (.gen_scalar(n$type) && n$type %in% c("content","transcribe","judge","text.join")) {
      if (!is.null(n$config$audio)) n$config$audio <- value(n$config$audio,"audio")
      if (.gen_object(n$config$screenplay)) for (key in intersect(c("source_text","instruction"), names(n$config$screenplay)))
        n$config$screenplay[[key]] <- value(n$config$screenplay[[key]], paste0("screenplay/",key))
      for (j in seq_along(n$config$parts)) n$config$parts[[j]] <- value(n$config$parts[[j]],paste0("parts/",j-1L))
      for (j in seq_along(if(.gen_object(n$config$ai)) n$config$ai$content else NULL)) n$config$ai$content[[j]] <- value(n$config$ai$content[[j]],paste0("ai/content/",j-1L))
      for (j in seq_along(n$config$additions)) if (.gen_object(n$config$additions[[j]]))
        n$config$additions[[j]]$value <- value(n$config$additions[[j]]$value,paste0("additions/",j-1L,"/value"))
    }
    body$nodes[[i]] <- n
  }
  body
}

#' Inspect references in a portable definition
#'
#' Traverses only declared reference fields, including artifact references.
#' Incomplete values are retained so validators can report their original paths.
#' @param body A portable definition body.
#' @param kind Definition kind: `workflow`, `agent`, or `prompt`.
#' @return A list of references with `key`, `kind`, JSON pointer `path` and,
#'   for node references, `node_id` and `node_label`.
#' @export
gen_definition_references <- function(body, kind) {
  refs <- list()
  .gen_definition_walk(body,kind,function(key,kind,path,node) {
    refs[[length(refs)+1L]] <<- list(key=key,kind=kind,path=path,node_id=node$id,node_label=node$label)
    key
  })
  refs
}

#' Remap references in a portable definition
#'
#' Replaces only declared references, leaving prompts, labels and arbitrary JSON
#' unchanged. Workflow resource mappings contain definition identities; agent
#' and prompt mappings contain version identities. Missing mappings are errors.
#' @param body A portable definition body.
#' @param kind Definition kind: `workflow`, `agent`, or `prompt`.
#' @param resources Named list mapping resource keys to new keys or identities.
#' @param assets Named list mapping artifact keys to new keys or identities.
#' @return A remapped body. Does not mutate the supplied value or perform I/O.
#' @export
gen_remap_definition <- function(body, kind, resources = list(), assets = list()) {
  .gen_definition_walk(body,kind,function(key,kind,path,node) {
    map <- if(kind=="asset") assets else resources
    mapped <- if(.gen_scalar(key)) map[[key]] else NULL
    if (!.gen_scalar(mapped) || !nzchar(mapped)) .gen_validation_stop(list(.gen_issue(
      if(kind=="asset") "unknown_asset" else "unknown_resource",path,
      params=if(kind=="asset") list(asset=key) else list(resource=key),node_id=node$id)))
    mapped
  })
}

.gen_prune_definition <- function(value) {
  if (!identical(value$format,"genflow-studio-definition")) return(value)
  resources <- value$resources %||% list()
  names(resources) <- vapply(resources,`[[`,character(1),"key")
  keys <- function(body,kind,assets=FALSE) unique(vapply(Filter(function(r) identical(r$kind,"asset")==assets,
    gen_definition_references(body,kind)),`[[`,character(1),"key"))
  used <- keys(value$root$body,value$root$kind)
  repeat {
    more <- union(used,unlist(lapply(resources[used],function(r) keys(r$body,r$kind)),use.names=FALSE))
    if (setequal(used,more)) break
    used <- more
  }
  resources <- resources[names(resources) %in% used]
  assets <- c(keys(value$root$body,value$root$kind,TRUE),unlist(lapply(resources,function(r) keys(r$body,r$kind,TRUE)),use.names=FALSE))
  value$resources <- unname(resources)
  value$assets <- Filter(function(a) a$key %in% assets,value$assets %||% list())
  value
}
