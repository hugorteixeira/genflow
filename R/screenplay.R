.gen_screenplay_file <- function(name) {
  system.file("screenplay", "v1", name, package = "genflow", mustWork = TRUE)
}

.gen_screenplay_lines <- function(source_text) {
  if (!.gen_scalar(source_text)) stop("source_text must be one string.", call. = FALSE)
  strsplit(source_text, "\r\n|\n|\r", perl = TRUE)[[1L]]
}

#' Author and validate a literary screenplay
#'
#' Scenes and elements use audience order. Character, scene and element IDs are
#' stable across edits. Each element records whether its text is verbatim,
#' adapted from a line range in the input, or newly written. The installed
#' authoring instructions and JSON Schema are shared by all callers.
#'
#' @param source_text The exact source as one string. Pass it to validation to
#'   verify line bounds and verbatim passages. Blank lines count. The empty
#'   string can be used to develop an original story.
#' @param mode Editorial task. Use `"develop"` to expand a rough idea or
#'   `"preserve"` to transcribe an authored screenplay.
#' @param language Optional primary language tag for new prose, e.g. `"pt-BR"`.
#' @param instructions Optional custom editorial instructions replacing the
#'   built-in `authoring.md` guidance while keeping the output schema and author
#'   input envelope intact.
#' @param document A single JSON string or an object from [gen_parse_json()].
#' @return `gen_screenplay_schema()` returns the portable JSON Schema.
#'   `gen_screenplay_prompt()` returns instruction, schema and source as one
#'   prompt suitable for the `context` of [gen_txt()]. It runs offline.
#'   `gen_validate_screenplay()` returns `valid` and a list of diagnostics
#'   with zero-based JSON Pointer paths. Source line numbers are one-based.
#' @export
gen_screenplay_schema <- function() {
  jsonlite::read_json(.gen_screenplay_file("schema.json"), simplifyVector = FALSE)
}

#' @rdname gen_screenplay_schema
#' @export
gen_screenplay_prompt <- function(source_text = "", mode = c("develop", "preserve"), language = NULL, instructions = NULL) {
  mode <- match.arg(mode)
  lines <- .gen_screenplay_lines(source_text)
  if (mode == "preserve" && !grepl("\\S", source_text, perl = TRUE))
    stop("The preserve mode requires source text.", call. = FALSE)
  if (!is.null(language) && !gen_validate_schema(language, gen_screenplay_schema()$properties$language)$valid)
    stop("Supply a language tag such as pt-BR.", call. = FALSE)
  custom <- .gen_validate_custom_instructions(instructions)
  input <- list(mode = mode, language = language, source_lines = as.list(lines))
  instructions_lines <- if (is.null(custom)) readLines(.gen_screenplay_file("authoring.md"), encoding = "UTF-8", warn = FALSE) else custom
  schema <- readLines(.gen_screenplay_file("schema.json"), encoding = "UTF-8", warn = FALSE)
  paste(c(instructions_lines, "", "## Output schema", "", schema, "", "## Author input", "",
    jsonlite::toJSON(input, auto_unbox = TRUE, null = "null")), collapse = "\n")
}

#' @rdname gen_screenplay_schema
#' @export
gen_validate_screenplay <- function(document, source_text = NULL) {
  if (.gen_scalar(document)) {
    parsed <- tryCatch(gen_parse_json(document), error = function(e) e)
    if (inherits(parsed, "error"))
      return(list(valid = FALSE, errors = list(.gen_issue("invalid_json", ""))))
    document <- parsed
  }
  report <- gen_validate_schema(document, gen_screenplay_schema())
  if (!report$valid) return(report)

  source_lines <- if (!is.null(source_text)) .gen_screenplay_lines(source_text)
  normalize_space <- function(x) trimws(gsub("[[:space:]]+", " ", x))
  errors <- list()
  add <- function(code, path) errors[[length(errors) + 1L]] <<- .gen_issue(code, path)
  cast <- vapply(document$characters, function(role) role$id, character(1))
  declared <- list(stats::setNames(c(document$id, cast), c("/id", sprintf("/characters/%d/id", seq_along(cast) - 1L))))
  for (i in seq_along(document$scenes)) {
    scene <- document$scenes[[i]]
    path <- paste0("/scenes/", i - 1L)
    element_ids <- vapply(scene$elements, function(e) e$id, character(1))
    declared[[i + 1L]] <- stats::setNames(c(scene$id, element_ids),
      c(paste0(path, "/id"), sprintf("%s/elements/%d/id", path, seq_along(element_ids) - 1L)))
    for (j in seq_along(scene$elements)) {
      element <- scene$elements[[j]]
      beat <- paste0(path, "/elements/", j - 1L)
      if (element$type == "dialogue" && !element$speaker_id %in% cast)
        add("screenplay_unknown_speaker", paste0(beat, "/speaker_id"))

      ref <- element$source_ref
      if (is.null(ref)) next
      if (ref$end_line < ref$start_line || (!is.null(source_text) && ref$end_line > length(source_lines))) {
        add("screenplay_source_range", paste0(beat, "/source_ref/end_line"))
      } else if (!is.null(source_text) && element$origin == "source") {
        passage <- paste(source_lines[seq.int(ref$start_line, ref$end_line)], collapse = " ")
        if (!grepl(normalize_space(element$text), normalize_space(passage), fixed = TRUE))
          add("screenplay_source_text", paste0(beat, "/text"))
      }
    }
  }
  ids <- unlist(declared, use.names = TRUE)
  for (path in names(ids)[duplicated(ids)]) add("screenplay_duplicate_id", path)
  list(valid = !length(errors), errors = errors)
}
