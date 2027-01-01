# This profile identifies one private fine-tune, never the VoxCPM2 family.
# Only the identities of the two files are shipped with the public package.
.mimi <- list(
  id = "mimi-5", model = "mimi-5-epocas-q8_0.gguf", sample = "mimi-5-epocas.wav",
  seed = 20261109L, steps = 10L, cfg = 2,
  weights = "15eff986a5ec045cae0f27f02aa75a78a8e4b0a0800d76e68b6a893c8a6cdb3e",
  reference = "6cbbc263a7fb42b416b8b6481362f7d9003cd0478034259b60f6f4d90312e6e4"
)

.gen_is_mimi <- function(model) {
  if (!.gen_scalar(model)) return(FALSE)
  id <- sub("^pc:[a-fA-F0-9-]+:", "", model)
  tolower(sub("^.*[/\\\\]", "", id)) %in% c(.mimi$id, .mimi$model)
}

.gen_mimi_dirs <- function() {
  # R's Windows home can point to Documents. The Desktop uses USERPROFILE.
  home <- if (.Platform$OS.type == "windows") Sys.getenv("USERPROFILE", path.expand("~")) else path.expand("~")
  c(file.path(home, ".config", "genflow-worker", "voices", .mimi$id),
    file.path(home, "Documents", "finetuning_voice", "gguf"))
}

.gen_mimi_path <- function() {
  paths <- file.path(.gen_mimi_dirs(), .mimi$model)
  paths <- paths[file.exists(paths)]
  if (length(paths)) paths[[1L]] else .genflow_crispasr_managed_model(.mimi$model)
}

# Prefer the Worker-managed engine for local calls without an explicit CLI.
# Old system versions may accept --voice then fail during reference encoding.
.gen_mimi_engine <- function() {
  root <- file.path(dirname(dirname(.gen_mimi_dirs()[[1L]])), "engines")
  receipt <- file.path(root, "crispasr.json")
  if (!file.exists(receipt)) return(NULL)
  tryCatch({
    path <- jsonlite::read_json(receipt)
    if (!.gen_scalar(path) || !file.exists(path)) return(NULL)
    path <- normalizePath(path, winslash = "/", mustWork = TRUE)
    base <- normalizePath(root, winslash = "/", mustWork = TRUE)
    if (startsWith(path, paste0(base, "/crispasr-")) &&
        basename(path) %in% c("crispasr", "crispasr.exe")) path
  }, error = function(e) NULL)
}

.gen_mimi_sample <- function(path) {
  dir <- dirname(path)
  adjacent <- file.path(dir, .mimi$sample)
  if (file.exists(adjacent) || basename(dir) != "gguf") return(adjacent)
  file.path(dirname(dir), "samples_gguf", .mimi$sample)
}

# Cache only verified, unchanged weights in this R process. Always recheck
# the small sample immediately before decoding, even on a second request.
.gen_mimi_weights_ok <- local({
  seen <- NULL
  function(path) {
    info <- file.info(path)
    stamp <- list(path, info$size, info$ctime, info$mtime)
    if (identical(stamp, seen)) return(TRUE)
    if (!isTRUE(info$size == 2827049856) ||
        !identical(.genflow_crispasr_file_sha256(path), .mimi$weights)) return(FALSE)
    seen <<- stamp
    TRUE
  }
})

.gen_mimi_reference <- function(path, supplied = NULL) {
  valid <- function(p) {
    isTRUE(file.info(p)$size == 516444) &&
      identical(.genflow_crispasr_file_sha256(p), .mimi$reference)
  }
  sample <- .gen_mimi_sample(path)
  if (!isTRUE(tryCatch(.gen_mimi_weights_ok(path) && valid(sample), error = function(e) FALSE)))
    .gen_stop("tts_mimi_incomplete", path = "/args/model", stage = "preflight")
  # Existing production scripts can still pass the canonical recording.
  if (!is.null(supplied) && !identical(normalizePath(path.expand(supplied), mustWork = FALSE),
                                      normalizePath(sample, mustWork = TRUE)))
    .gen_stop("tts_mimi_fixed", path = "/args/reference_audio", stage = "preflight")
  sample
}

.gen_mimi_defaults <- function(args, bound) {
  if (!"seed" %in% bound && is.null(args$seed)) args$seed <- .mimi$seed
  if (!"steps" %in% bound && is.null(args$steps)) args$steps <- .mimi$steps
  if (!"model_options" %in% bound && .gen_object(args$model_options) &&
      is.null(args$model_options$cfg)) args$model_options$cfg <- .mimi$cfg
  args
}

.gen_mimi_direction <- function(text) {
  # VoxCPM2 interprets a leading parenthesis as a voice description.
  .gen_scalar(text) && grepl("^[[:space:]\uFEFF\u200B\u00A0]*[(\uFF08]", text, perl = TRUE)
}

.gen_mimi_schema <- function(schema) {
  schema$description <- as.character(gen_error_message("tts_mimi_fixed"))
  lock <- function(value) list(default = value, enum = list(NULL, value), "x-ui" = list(disabled = TRUE))
  schema$properties$seed <- lock(.mimi$seed)
  schema$properties$steps <- lock(.mimi$steps)
  schema$properties$instructions <- list(enum = list(NULL, ""), "x-ui" = list(disabled = TRUE, unsupported = TRUE))
  schema$properties$model_options$properties$cfg$enum <- list(.mimi$cfg)
  schema$properties$model_options[["x-ui"]] <- list(disabled = TRUE)
  schema
}
