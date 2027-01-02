# Internal JSON bridge for trusted operators. The destination is a fixed
# server argument, never part of the request. No passphrase on argv or disk.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
result <- tryCatch({
  shared <- Sys.getenv("GENFLOW_SHARED_CREDENTIALS_FILE")
  if (nzchar(shared)) stopifnot(identical(args[[1L]], shared), file.access(shared, 4L) == 0L)
  input <- file("stdin", "rb")
  data <- readBin(input, raw(), n = 300001L)
  close(input)
  stopifnot(length(data) <= 300000L)
  req <- jsonlite::parse_json(rawToChar(data), simplifyVector = FALSE)
  genflow::gen_credential_transfer(req, args[[1L]], allow_save = TRUE)
}, error = function(e) {
  code <- if (inherits(e, "genflow_error")) e$diagnostic$code else NULL
  list(error = if (identical(code, "credential_archive_conflict")) "conflict" else
    if (inherits(e, "genflow_error") && !identical(code, "management_failed")) "invalid" else "failed")
})
cat(jsonlite::toJSON(result, auto_unbox = TRUE, null = "null"))
