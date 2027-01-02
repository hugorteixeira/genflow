# Only built-ins are portable. A custom provider must never turn an arbitrary
# environment variable into a downloadable credential.
.gen_archive_specs <- function() {
  x <- .genflow_credential_specs(custom = FALSE)
  x <- x[x$kind %in% c("api_key", "api_token", "account_id"), ]
  x[!duplicated(x$env), ]
}

.gen_archive_error <- function(conflict = FALSE) {
  .gen_stop(if (conflict) "credential_archive_conflict" else "credential_archive_invalid",
    stage = "management", outcome = "not_started")
}

.gen_credential_revision <- function(path) {
  if (!file.exists(path)) return("absent")
  con <- file(path, "rb")
  on.exit(close(con))
  as.character(openssl::sha256(con))[[1L]]
}

.gen_archive_state <- function(path) {
  path <- .genflow_credentials_path(.gen_management_path(path))
  initial <- .gen_credential_revision(path)
  x <- .genflow_read_env_assignments(path, .gen_archive_specs()$env, literal = TRUE)
  if (!identical(initial, .gen_credential_revision(path))) .gen_archive_error(TRUE)
  x <- x[!duplicated(x$env, fromLast = TRUE), ]
  list(values = stats::setNames(x$value, x$env), revision = initial)
}

.gen_archive_selection <- function(selection, allowed) {
  .gen_management_assert(is.character(selection) && length(selection) > 0L &&
    is.null(dim(selection)) && !anyDuplicated(selection) && all(selection %in% allowed), "selection")
  unname(selection)
}

.gen_archive_validate <- function(values) {
  if (!is.list(values) || !length(values) || is.null(names(values)) ||
      anyDuplicated(names(values)) || !all(names(values) %in% .gen_archive_specs()$env) ||
      !all(vapply(values, function(x) .gen_scalar(x) && nzchar(trimws(x)) &&
        nchar(x, type = "bytes") <= 16384 && !grepl("[[:cntrl:]]|[$][{(]|\x60", x) &&
        identical(.genflow_unquote_env_value(.genflow_quote_renviron_value(x)), x),
        logical(1)))) .gen_archive_error()
  values
}

.gen_archive_key <- function(password, salt) {
  .gen_management_assert(.gen_scalar(password) && nchar(trimws(password)) >= 12 &&
    nchar(password, type = "bytes") <= 512 && !grepl("[\r\n]", password), "password")
  sodium::scrypt(charToRaw(enc2utf8(password)), salt = salt, size = 32)
}

.gen_archive_open <- function(archive, password) {
  tryCatch({
    stopifnot(.gen_scalar(archive), nchar(archive, type = "bytes") <= 262144,
      startsWith(archive, "GFCR1."))
    text <- substring(archive, 7L)
    raw <- openssl::base64_decode(text)
    stopifnot(length(raw) > 72L, identical(openssl::base64_encode(raw), text))
    key <- .gen_archive_key(password, raw[1:32])
    data <- sodium::data_decrypt(raw[-(1:56)], key, nonce = raw[33:56])
    .gen_archive_validate(jsonlite::parse_json(rawToChar(data), simplifyVector = FALSE))
  }, error = function(e) .gen_archive_error())
}

#' Transfer selected provider credentials between installations
#'
#' Only built-in API keys, tokens and their account IDs in the specified file
#' are eligible. The process environment, other files, URLs, and arbitrary
#' custom fields are excluded. Use a trusted local or administrator-only UI.
#' Save the returned string as UTF-8 text in a .gfcred file. Keep the password
#' separate. GFCR1 uses sodium scrypt with a fresh 32-byte salt and authenticated
#' secret-box encryption with a fresh 24-byte nonce. No R objects are deserialized.
#'
#' @param selection Explicit vector of field names returned by the preview.
#' @param password Passphrase of at least 12 characters (maximum 512 UTF-8 bytes).
#' @param path Source or destination credentials file, as in [gen_credentials()].
#' @param expected_revision Optional source revision returned by the preview.
#' @param archive Encrypted text, or NULL to list fields available for export.
#' @return Export returns encrypted text. Preview returns a list of fields with
#'   their provider and destination presence, plus a revision for [gen_import_credentials()].
#' @export
gen_export_credentials <- function(selection, password, path = NULL, expected_revision = NULL) .gen_management({
  state <- .gen_archive_state(path)
  if (!is.null(expected_revision) && !identical(expected_revision, state$revision)) .gen_archive_error(TRUE)
  vars <- .gen_archive_selection(selection, names(state$values))
  values <- .gen_archive_validate(as.list(state$values[vars]))
  salt <- sodium::random(32)
  key <- .gen_archive_key(password, salt)
  plain <- charToRaw(enc2utf8(as.character(jsonlite::toJSON(values, auto_unbox = TRUE))))
  nonce <- sodium::random(24)
  box <- sodium::data_encrypt(plain, key, nonce)
  result <- paste0("GFCR1.", openssl::base64_encode(c(salt, nonce, box)))
  if (nchar(result) > 262144L) .gen_archive_error()
  result
})

#' @rdname gen_export_credentials
#' @export
gen_preview_credentials <- function(archive = NULL, password = NULL, path = NULL) .gen_management({
  state <- .gen_archive_state(path)
  vars <- if (is.null(archive)) names(state$values)[nzchar(trimws(state$values))] else
    names(.gen_archive_open(archive, password))
  specs <- .gen_archive_specs()
  fields <- lapply(sort(vars), function(env) {
    list(env = env, provider = specs$provider_label[match(env, specs$env)],
      exists = env %in% names(state$values))
  })
  list(fields = fields, revision = state$revision)
})

.gen_archive_import <- function(selection, path, backup, set_session, archive, password,
                                overwrite, expected_revision) {
  values <- .gen_archive_open(archive, password)
  vars <- .gen_archive_selection(selection, names(values))
  .gen_archive_save(values[vars], path, backup, set_session, overwrite, expected_revision)
}

.gen_archive_save <- function(values, path, backup, set_session, overwrite, expected_revision) {
  .gen_management_flag(overwrite, "overwrite")
  .gen_management_string(expected_revision, "expected_revision")
  guard <- function(target) {
    state <- .gen_archive_state(target)
    if (!identical(state$revision, expected_revision) ||
        (!overwrite && any(names(values) %in% names(state$values)))) .gen_archive_error(TRUE)
  }
  .genflow_save_credentials(unlist(values, use.names = TRUE),
    path = .gen_management_path(path), backup = .gen_management_flag(backup, "backup"),
    set_session = .gen_management_flag(set_session, "set_session"), guard = guard)
}

#' @rdname gen_export_credentials
#' @param request Named list with action (list, export, preview, import) and
#'   the corresponding fields. A server must supply the fixed path separately.
#' @param allow_save Enable the administrator's fields and save operations.
#'   The fields operation returns eligible names, presence and revision. Save
#'   accepts a named list of values, revision and a logical overwrite flag.
#'   The caller must never log or persist the request.
#' @return The adapter returns only preview metadata, encrypted text or a count.
#'   Callers must authenticate and authorize the administrator before dispatch.
#' @export
gen_credential_transfer <- function(request, path, allow_save = FALSE) .gen_management({
  .gen_management_string(path, "path")
  .gen_management_assert(is.list(request) && !anyDuplicated(names(request)) &&
      .gen_scalar(request[["action"]]), "request")
  action <- request[["action"]]
  keys <- switch(action, list = character(), preview = c("archive", "password"),
    fields = if (isTRUE(allow_save)) character(),
    save = if (isTRUE(allow_save)) c("values", "revision", "overwrite"),
    export = c("password", "selection", "revision"),
    import = c("password", "selection", "archive", "revision", "overwrite"), NULL)
  .gen_management_assert(!is.null(keys) && setequal(names(request), c("action", keys)), "request")
  if (action == "list") return(gen_preview_credentials(path = path))
  if (action == "fields") {
    state <- .gen_archive_state(path)
    specs <- .gen_archive_specs()
    fields <- lapply(seq_len(nrow(specs)), function(i) {
      list(env = specs$env[i], provider = specs$provider_label[i],
        exists = specs$env[i] %in% names(state$values))
    })
    return(list(fields = fields, revision = state$revision))
  }
  if (action == "save") {
    values <- .gen_archive_validate(request$values)
    .gen_archive_save(values, path, TRUE, FALSE, request$overwrite, request$revision)
    return(list(saved = length(values)))
  }
  if ("archive" %in% keys) .gen_management_assert(.gen_scalar(request$archive), "archive")
  if (action == "preview") return(gen_preview_credentials(request$archive, request$password, path))
  .gen_management_string(request$revision, "revision")
  fields <- request$selection
  .gen_management_assert(is.list(fields) && is.null(names(fields)) &&
    all(vapply(fields, .gen_scalar, logical(1))), "selection")
  selected <- unlist(fields, use.names = FALSE)
  if (action == "export") return(list(archive = gen_export_credentials(
    selected, request$password, path, request$revision)))
  imported <- gen_import_credentials(selected, path, set_session = FALSE,
    archive = request$archive, password = request$password, overwrite = request$overwrite,
    expected_revision = request$revision)
  list(imported = length(imported$added) + length(imported$updated))
})
