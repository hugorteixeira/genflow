.gen_modal_model <- "wan2.2-i2v-a14b-lightx2v-720p"

.gen_modal_call <- function(action, args, timeout) {
  python <- Sys.getenv("GENFLOW_MODAL_PYTHON", unset = "python3")
  script <- system.file("scripts", "genflow_modal_client.py", package = "genflow", mustWork = TRUE)
  reply <- processx::run(python, c("-I", script, action, args), timeout = timeout,
                         error_on_status = FALSE, echo = FALSE)
  data <- tryCatch(jsonlite::fromJSON(reply$stdout, simplifyVector = FALSE), error = function(e) NULL)
  if (reply$status != 0L || !is.list(data) || !is.null(data$error)) {
    kind <- if (.gen_scalar(data$error) && grepl("^[A-Za-z0-9_]{1,64}$", data$error)) data$error else "SDK"
    stop(sprintf("Modal %s failed (%s). Check GENFLOW_MODAL_PYTHON, SDK, credentials and private deployment.",
                 action, kind), call. = FALSE)
  }
  data
}

.gen_modal_video_submit <- function(model, prompt, image, budget) {
  .gen_video_probe(image, "image", budget())
  if (!.gen_scalar(prompt) || nchar(prompt) > 4000L) stop("Invalid Modal motion prompt.")
  prompt_file <- tempfile("motion-", fileext = ".txt")
  on.exit(unlink(prompt_file), add = TRUE)
  writeBin(charToRaw(enc2utf8(prompt)), prompt_file)
  result <- .gen_modal_call("submit", c(normalizePath(image), prompt_file), budget())
  .gen_video_check_receipt(list(schema_version = 1L, service = "modal", model = model, id = result$id))
}

.gen_modal_video_poll <- function(r, timeout) {
  state <- .gen_modal_call("poll", r$id, timeout)$state
  if (!.gen_scalar(state) || !state %in% c("pending", "ready", "failed")) stop("Invalid Modal task status.")
  list(state = state, receipt = r)
}

.gen_modal_video_file <- function(r, budget) {
  path <- tempfile("genflow-modal-", fileext = ".mp4")
  done <- FALSE
  on.exit(if (!done) unlink(path), add = TRUE)
  result <- .gen_modal_call("collect", c(r$id, path), budget())
  if (!file.exists(path) || !is.list(result$stats)) stop("Invalid Modal video response.")
  done <- TRUE
  list(path = path, stats = result$stats)
}
