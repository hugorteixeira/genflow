# A paired remote worker is a separate, asynchronous destination. It is never a
# fallback for a failed local invocation or a paid generation.
.worker_path <- function() {
  getOption("genflow.worker_file", file.path(tools::R_user_dir("genflow", "config"), "worker.json"))
}

.worker_origin <- function(url) {
  url <- sub("/$", "", url)
  stopifnot(length(url) == 1L, is.character(url),
    grepl("^(https://[A-Za-z0-9.-]+|http://127[.]0[.]0[.]1)(:[0-9]{1,5})?$", url))
  url
}

.worker_connection <- function() {
  path <- .worker_path()
  if (!file.exists(path)) stop("Use gen_worker_connect() first.", call. = FALSE)
  jsonlite::read_json(path)
}

.worker_call <- function(path, body = list(), conn = .worker_connection(), binary = FALSE) {
  url <- paste0(.worker_origin(conn$server), "/gw/", path)
  headers <- if (is.null(conn$token)) NULL else httr::add_headers(Authorization = paste("Bearer", conn$token))
  res <- httr::POST(url, headers, httr::timeout(120), httr::config(followlocation = FALSE),
    httr::content_type_json(), body = if (!length(body)) "{}" else
      as.character(jsonlite::toJSON(body, auto_unbox = TRUE, digits = NA, null = "null")))
  data <- httr::content(res, "raw")
  if (res$status_code != 200L) {
    msg <- tryCatch(jsonlite::fromJSON(rawToChar(data))$error, error = function(e) NULL)
    stop(if (is.character(msg)) msg else paste("Worker HTTP", res$status_code), call. = FALSE)
  }
  if (binary) data else jsonlite::fromJSON(rawToChar(data), simplifyVector = FALSE)
}

#' Connect to a personal or shared Genflow Worker
#'
#' Pair this R installation once using a signed-in browser. The local
#' credential lives in the user configuration directory, independently of
#' provider credentials. Device owners can decide requests in the web panel
#' or in R. Explicitly selecting a remote target sends the necessary text
#' and files to that computer after approval. The content can identify you.
#' No paid fallback is attempted.
#'
#' @param server HTTPS origin of a linked application.
#' @param name Label for this R installation.
#' @param browse Function used to open the confirmation page.
#' @param operation One of audio.transcribe, audio.speak, image.generate or video.generate.
#' @param target Exact device ID returned by gen_worker_targets(). When omitted,
#'   use the saved default for this operation.
#' @param model Exact model ID on the target.
#' @param text Prompt or speech text.
#' @param files Local paths. For transcription supply one audio file. For
#'   video the first image is the initial frame. Remaining images are references.
#'   For pi-H3 the second image is the final frame. Use a single named
#'   `c(last_image = "end.png")` for final-frame-only generation.
#' @param options Named list of local generation settings.
#' @param anonymous Hide your display name from the device owner.
#' @param nonce Unique request key. Reuse with identical arguments to retry a submission.
#' @param id Request ID.
#' @param action Decision, download permission or cancellation.
#' @param output New output file for binary results. If omitted, return raw bytes.
#' @return An invisible success flag on connection, a device list, a request
#'   ID, queue state, a decision receipt or the collected result.
#' @examples
#' \dontrun{
#' gen_worker_connect("https://studio.example.org")
#' cards <- gen_worker_targets("image.generate")
#' id <- gen_worker_submit("image.generate", cards[[1]]$data[[1]]$id,
#'   cards[[1]]$id, text = "A blue house", anonymous = TRUE)
#' gen_worker_status(id)
#' gen_worker_result(id, "house.png")
#' }
#' @export
gen_worker_connect <- function(server, name = "Genflow R", browse = utils::browseURL) {
  conn <- list(server = .worker_origin(server))
  pair <- .worker_call("pair/start", list(purpose = "r", name = name), conn)
  browse(paste0(conn$server, "/gw/#pair=", pair$id))
  repeat {
    response <- .worker_call("pair/poll", pair, conn)
    if (!is.null(response$token)) break
    Sys.sleep(2)
  }
  conn$token <- response$token
  path <- .worker_path()
  dir.create(dirname(path), recursive = TRUE, mode = "0700", showWarnings = FALSE)
  tmp <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(tmp), add = TRUE)
  stopifnot(file.create(tmp))
  Sys.chmod(tmp, "0600")
  jsonlite::write_json(conn, tmp, auto_unbox = TRUE)
  if (.Platform$OS.type == "windows" && file.exists(path)) unlink(path)
  stopifnot(file.rename(tmp, path))
  invisible(TRUE)
}

#' @rdname gen_worker_connect
#' @export
gen_worker_targets <- function(operation = NULL) {
  devices <- .worker_call("user/view")$devices
  if (is.null(operation)) return(devices)
  devices <- lapply(devices, function(d) {
    d$data <- Filter(function(m) identical(m$operation, operation), d$data)
    d
  })
  Filter(function(d) length(d$data) > 0, devices)
}

.worker_upload <- function(file, index, nonce) {
  stopifnot(file.exists(file), file.size(file) > 0, file.size(file) <= 200 * 1024^2)
  handle <- file(file, "rb")
  on.exit(close(handle))
  offset <- 0
  repeat {
    raw <- readBin(handle, "raw", n = 1024^2)
    if (!length(raw)) break
    .worker_call("user/upload", list(index = index, nonce = nonce, offset = offset, data = openssl::base64_encode(raw)))
    offset <- offset + length(raw)
  }
  seek(handle, where = 0)
  list(bytes = offset, sha256 = unclass(as.character(openssl::sha256(handle))))
}

#' @rdname gen_worker_connect
#' @export
gen_worker_submit <- function(operation, model, target = NULL, text = "", files = character(),
                              options = list(), anonymous = FALSE,
                              nonce = as.character(openssl::sha256(openssl::rand_bytes(32)))) {
  view <- .worker_call("user/view")
  if (is.null(target)) target <- view$defaults[[operation]]
  valid <- any(vapply(view$devices, function(d) identical(target, d$id) &&
    any(vapply(d$data, function(m) identical(m$id, model) && identical(m$operation, operation), logical(1))), logical(1)))
  if (!valid) stop("The selected device does not offer this model and operation.", call. = FALSE)
  stopifnot(is.logical(anonymous), length(anonymous) == 1L, !is.na(anonymous),
            is.list(options), is.character(files), sum(file.size(files)) <= 200 * 1024^2)
  body <- list(op = operation, target = target, model = model, text = text,
               options = options, anonymous = anonymous, nonce = unclass(nonce))
  if (operation == "audio.transcribe") {
    stopifnot(length(files) == 1L)
    body$audio <- .worker_upload(files[[1]], 0L, body$nonce)
  } else {
    stopifnot(is.character(text), length(text) == 1L, nzchar(text),
      length(files) <= switch(operation, audio.speak = 0L, image.generate = 10L, video.generate = 9L))
    roles <- rep("add_img", length(files))
    if (operation == "video.generate" && length(files)) {
      roles[1L] <- "image"
      if (!is.null(.gen_native_video_profiles[[model]]$dwd)) {
        stopifnot(length(files) <= 2L)
        if (length(files) == 2L || identical(names(files), "last_image"))
          roles[length(files)] <- "last_image"
      }
    }
    body$references <- lapply(seq_along(files), function(i) {
      ref <- .worker_upload(files[[i]], i, body$nonce)
      ref$role <- roles[[i]]
      ref
    })
  }
  .worker_call("user/submit", body)$id
}

#' @rdname gen_worker_connect
#' @export
gen_worker_status <- function(id = NULL) {
  jobs <- .worker_call("user/view")$jobs
  if (is.null(id)) return(jobs)
  for (j in jobs) if (identical(j$id, id)) return(j)
  stop("Unknown request.", call. = FALSE)
}

#' @rdname gen_worker_connect
#' @export
gen_worker_decide <- function(id, action = c("approve", "deny", "download", "refuse", "cancel")) {
  .worker_call("user/decide", list(id = id, action = match.arg(action)))
}

#' @rdname gen_worker_connect
#' @export
gen_worker_result <- function(id, output = NULL) {
  info <- gen_worker_status(id)
  data <- .worker_call("user/result", list(id = id), binary = TRUE)
  if (is.null(output)) {
    if (info$op == "audio.transcribe") return(enc2utf8(rawToChar(data)))
    return(data)
  }
  if (file.exists(output)) stop("Output already exists.", call. = FALSE)
  writeBin(data, output)
  invisible(output)
}
