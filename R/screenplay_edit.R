#' Analyze or develop an existing literary screenplay
#'
#' A review yields findings referring to the original scene and element IDs.
#' Development proposes changes against the exact screenplay reviewed.
#' @param action One of `extract`, `analyze` or `develop`.
#' @param base Screenplay v1 as a JSON string or parsed object.
#' @param scene_id Optional scene ID when validating an existing scoped result.
#' @param review A validated review of the base screenplay, required for development.
#' @param source_text Original story used for provenance checks. Extraction requires it.
#' @param document Model output as JSON text or a parsed object.
#' @return The output schema, the complete offline editing prompt, or a
#'   validation report with `valid` and `errors`, respectively.
#' @export
gen_screenplay_output_schema <- function(action = c("extract", "analyze", "develop")) {
  if (match.arg(action) == "analyze")
    return(jsonlite::read_json(.gen_screenplay_file("review.schema.json"), simplifyVector = FALSE))
  gen_screenplay_schema()
}

.gen_screenplay_ids <- function(items) vapply(items, function(x) x$id, character(1))

.gen_screenplay_input <- function(base, source_text, scene_id) {
  report <- gen_validate_screenplay(base, source_text)
  if (!report$valid) .gen_validation_stop(report$errors)
  if (.gen_scalar(base)) base <- gen_parse_json(base)
  if (!is.null(scene_id) && (!.gen_scalar(scene_id) || !scene_id %in% .gen_screenplay_ids(base$scenes)))
    .gen_validation_stop(list(.gen_issue("screenplay_scene", "/scene_id")))
  base
}

#' @rdname gen_screenplay_output_schema
#' @export
gen_screenplay_edit_prompt <- function(base, action = c("analyze", "develop"), source_text = NULL, review = NULL) {
  action <- match.arg(action)
  base <- .gen_screenplay_input(base, source_text, NULL)
  input <- list(screenplay = base)
  if (action == "analyze") {
    input$source_text <- source_text
    task <- paste("Review this literary screenplay scene by scene in its written language.",
      "Find unclear actions, conflicting narration and action, unexplained changes of place or time,",
      "missing causal links, motivations and continuity of what each character knows.",
      "When the original story is supplied, use it to clarify intent and identify missing events that make the screenplay hard to follow.",
      "For each real problem cite the scene_id and element_id where applicable, state the issue",
      "and suggest the smallest concrete change the audience could see or hear.",
      "Respect intentional ambiguity. Do not ask for production details such as shot angles or lighting.",
      "Return an empty findings array when no correction is needed.")
    schema <- gen_screenplay_output_schema("analyze")
  } else {
    checked <- gen_validate_screenplay_result(review, "analyze", base)
    if (!checked$valid) .gen_validation_stop(checked$errors)
    input$review <- if (.gen_scalar(review)) gen_parse_json(review) else review
    task <- paste("Apply the findings to the supplied screenplay, in its own language.",
      "Return only the edits needed. Address contradictory narration or dialogue directly when appropriate.",
      "Use existing scene and element IDs as anchors. Use new unique IDs for insertions.",
      "For insertions after_id points to an existing sibling; omit it to insert first.",
      "Preserve unaffected passages and the story's intent. Leave production choices to later stages.",
      "An empty edits array means the screenplay needs no changes.")
    schema <- gen_screenplay_changes_schema()
  }
  paste(task, "Output only JSON matching this schema:", jsonlite::toJSON(schema, auto_unbox = TRUE),
    "Author input", jsonlite::toJSON(input, auto_unbox = TRUE, null = "null"), sep = "\n\n")
}

#' @rdname gen_screenplay_output_schema
#' @export
gen_validate_screenplay_result <- function(document, action = c("extract", "analyze", "develop"),
                                          base = NULL, scene_id = NULL, source_text = NULL) {
  action <- match.arg(action)
  if (action == "extract" && (!.gen_scalar(source_text) || !grepl("\\S", source_text, perl = TRUE)))
    return(list(valid = FALSE, errors = list(.gen_issue("required", "/source_text"))))
  if (action != "extract") {
    base <- tryCatch(.gen_screenplay_input(base, source_text, scene_id), genflow_validation_error = identity)
    if (inherits(base, "genflow_validation_error")) return(list(valid = FALSE, errors = base$errors))
  }
  if (.gen_scalar(document)) {
    document <- tryCatch(gen_parse_json(document), error = identity)
    if (inherits(document, "error")) return(list(valid = FALSE, errors = list(.gen_issue("invalid_json", ""))))
  }
  report <- if (action == "analyze") gen_validate_schema(document, gen_screenplay_output_schema(action))
    else gen_validate_screenplay(document, source_text)
  if (!report$valid) return(report)
  errors <- list()
  add <- function(code, path) errors[[length(errors) + 1L]] <<- .gen_issue(code, path)
  if (action == "analyze") {
    if (document$screenplay_id != base$id) add("screenplay_identity", "/screenplay_id")
    scenes <- .gen_screenplay_ids(base$scenes)
    for (i in seq_along(document$findings)) {
      f <- document$findings[[i]]
      path <- paste0("/findings/", i - 1L)
      pos <- match(f$scene_id %||% "", scenes)
      if ((!is.null(f$scene_id) && is.na(pos)) || (!is.null(scene_id) && !identical(f$scene_id, scene_id)))
        add("screenplay_scene", paste0(path, "/scene_id"))
      if (!is.null(f$element_id) && (is.na(pos) || !f$element_id %in% .gen_screenplay_ids(base$scenes[[pos]]$elements)))
        add("screenplay_element", paste0(path, "/element_id"))
    }
  } else if (action == "extract") {
    for (i in seq_along(document$scenes)) for (j in seq_along(document$scenes[[i]]$elements)) {
      if (document$scenes[[i]]$elements[[j]]$origin == "generated")
        add("screenplay_provenance", sprintf("/scenes/%d/elements/%d/origin", i-1L, j-1L))
    }
  } else {
    retained <- function(old, new) {
      positions <- match(.gen_screenplay_ids(old), .gen_screenplay_ids(new))
      !anyNA(positions) && !is.unsorted(positions, strictly = TRUE)
    }
    if (document$id != base$id) add("screenplay_identity", "/id")
    if (document$language != base$language) add("screenplay_preserve", "/language")
    if (!is.null(scene_id) && document$title != base$title) add("screenplay_preserve", "/title")
    cast <- .gen_screenplay_ids(document$characters)
    for (role in base$characters) {
      pos <- match(role$id, cast)
      if (is.na(pos) || !.gen_json_equal(role, document$characters[[pos]])) add("screenplay_preserve", "/characters")
    }
    old_scenes <- .gen_screenplay_ids(base$scenes)
    if (!retained(base$scenes, document$scenes) || (!is.null(scene_id) && length(old_scenes) != length(document$scenes)))
      add("screenplay_preserve", "/scenes")
    for (i in seq_along(document$scenes)) {
      scene <- document$scenes[[i]]
      pos <- match(scene$id, old_scenes)
      old <- if (!is.na(pos)) base$scenes[[pos]]
      path <- paste0("/scenes/", i - 1L)
      if (!is.null(scene_id) && scene$id != scene_id) {
        if (!.gen_json_equal(old, scene)) add("screenplay_preserve", path)
        next
      }
      if (!retained(old$elements, scene$elements)) add("screenplay_preserve", paste0(path, "/elements"))
      old_ids <- .gen_screenplay_ids(old$elements)
      for (j in seq_along(scene$elements)) {
        beat <- scene$elements[[j]]
        k <- match(beat$id, old_ids)
        previous <- if (!is.na(k)) old$elements[[k]]
        at <- paste0(path, "/elements/", j-1L)
        if (beat$origin != "generated" && is.null(source_text) &&
            (is.null(previous) || !.gen_json_equal(beat$source_ref, previous$source_ref) ||
             (beat$origin == "source" && (previous$origin != "source" || beat$text != previous$text))))
          add("screenplay_provenance", paste0(at, "/origin"))
      }
    }
  }
  list(valid = !length(errors), errors = errors)
}
