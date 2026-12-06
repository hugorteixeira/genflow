#' Apply editorial changes to a literary screenplay
#'
#' The model returns ID-addressed edits. Unchanged material and its original
#' line references are copied from the base. All edits succeed or none do.
#' @param base A Genflow Screenplay v1, as JSON or a parsed object.
#' @param changes A changes document as JSON or a parsed object.
#' @param source_text Optional original story for source verification.
#' @return A model response schema, or the complete validated new screenplay.
#' @export
gen_screenplay_changes_schema <- function() {
  schema <- gen_screenplay_schema()$properties
  scene <- schema$scenes$items
  element <- scene$properties$elements$items
  element$required <- as.list(c("id", "type", "text"))
  element$properties[c("origin","source_ref")] <- NULL
  element$allOf <- element$allOf[1L]
  scene$properties$elements$items <- element
  id <- schema$id
  fields <- list(replace_text = c("scene_id","element_id","text"),
    insert_element = c("scene_id","element"), insert_scene = "scene",
    set_heading = c("scene_id","heading"), add_character = "character")
  props <- list(op=list(type="string",enum=as.list(names(fields))),scene_id=id,element_id=id,
    after_id=id,text=element$properties$text,element=element,scene=scene,
    heading=scene$properties$heading,character=schema$characters$items)
  rules <- lapply(names(fields), function(op) {
    allowed <- c("op", fields[[op]], if (op %in% c("insert_element","insert_scene")) "after_id")
    permitted <- stats::setNames(as.list(names(props) %in% allowed), names(props))
    list(`if`=list(type="object",properties=list(op=list(enum=list(op))), required=list("op")),
         then=list(type="object",required=as.list(fields[[op]]),
                   properties=permitted))
  })
  list(type="object",additionalProperties=FALSE,required=list("screenplay_id","edits"),
       properties=list(screenplay_id=id,edits=list(type="array",items=list(type="object",
         additionalProperties=FALSE,required=list("op"),properties=props,allOf=rules))))
}

#' @rdname gen_screenplay_changes_schema
#' @export
gen_apply_screenplay_changes <- function(base, changes, source_text = NULL) {
  result <- .gen_screenplay_input(base, source_text, NULL)
  if (.gen_scalar(changes)) changes <- gen_parse_json(changes)
  checked <- gen_validate_schema(changes, gen_screenplay_changes_schema())
  if (!checked$valid) .gen_validation_stop(checked$errors)
  if (result$id != changes$screenplay_id) .gen_validation_stop(list(.gen_issue("screenplay_identity", "/screenplay_id")))
  generated <- function(element) { element$origin <- "generated"; element }
  for (i in seq_along(changes$edits)) {
    e <- changes$edits[[i]]
    locate <- function(items, field, code) {
      at <- match(e[[field]], .gen_screenplay_ids(items))
      if (is.na(at)) .gen_validation_stop(list(.gen_issue(code, sprintf("/edits/%d/%s", i-1L, field))))
      at
    }
    insert <- function(items, item, code) {
      at <- if (is.null(e$after_id)) 0L else locate(items, "after_id", code)
      append(items, list(item), after=at)
    }
    if (e$op == "add_character") {
      result$characters <- append(result$characters,list(e$character))
    } else if (e$op == "insert_scene") {
      scene <- e$scene
      scene$elements <- lapply(scene$elements, generated)
      result$scenes <- insert(result$scenes, scene, "screenplay_scene")
    } else {
      pos <- locate(result$scenes, "scene_id", "screenplay_scene")
      scene <- result$scenes[[pos]]
      if (e$op == "set_heading") scene$heading <- e$heading
      if (e$op == "insert_element") scene$elements <- insert(scene$elements, generated(e$element), "screenplay_element")
      if (e$op == "replace_text") {
        k <- locate(scene$elements, "element_id", "screenplay_element")
        element <- scene$elements[[k]]
        if (element$text != e$text) {
          element$text <- e$text
          if (!is.null(element$source_ref)) element$origin <- "adapted"
          scene$elements[[k]] <- element
        }
      }
      result$scenes[[pos]] <- scene
    }
  }
  checked <- gen_validate_screenplay(result, source_text)
  if (!checked$valid) .gen_validation_stop(checked$errors)
  result
}
