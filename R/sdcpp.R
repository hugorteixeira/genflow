# The host selects the binary and GPU. Portable jobs can select a known
# checkpoint, never an executable, model path or extra command line flags.
.gen_sdcpp_root <- function() {
  file.path(.genflow_first_env("XDG_DATA_HOME", "~/.local/share"), "genflow", "stable-diffusion.cpp")
}

.gen_sdcpp_runtime <- function(files, extra = NULL, dwd = FALSE) {
  default <- path.expand(file.path(.gen_sdcpp_root(), "bin", "sd-cli"))
  bin <- path.expand(.genflow_first_env("GENFLOW_SDCPP_BIN", if (file.exists(default)) default else "sd-cli"))
  if (dwd) bin <- path.expand(.genflow_first_env("GENFLOW_SDCPP_DWD_BIN",
    file.path(.gen_sdcpp_root(), "bin", "sd-cli-pih3-dwd")))
  bin <- unname(Sys.which(bin))
  required <- c(files, extra)
  info <- file.info(required)
  missing <- is.na(info$size) | info$isdir | info$size <= 0 | file.access(required, 4L) != 0L
  backend <- tolower(.genflow_first_env("GENFLOW_SDCPP_BACKEND", "vulkan0"))
  vram <- .genflow_first_env("GENFLOW_SDCPP_MAX_VRAM", "10")
  problem <- if (dwd && !nzchar(bin)) "Executável sd-cli-pih3-dwd ausente." else if (!nzchar(bin)) "Executável sd-cli ausente." else if (any(missing)) {
    paste("Pesos ausentes ou incompletos", paste(basename(required[missing]), collapse = ", "))
  } else if (!grepl("^(cpu|vulkan[0-9]+|cuda[0-9]+|metal[0-9]*)$", backend) || !grepl("^[1-9][0-9]?$", vram)) {
    "Use um dispositivo local do sd-cli e um limite de VRAM entre 1 e 99 GiB."
  }
  list(binary = bin, files = files, backend = backend, vram = vram, problem = problem)
}

# Only registered native media profiles can carry a worker address.
.gen_media_profile <- function(service, model, block) {
  if (!identical(service, "local-native") || !.gen_scalar(model) ||
      !startsWith(model, "pc:")) return(model)
  profile <- sub("^pc:[a-f0-9]{8}(-[a-f0-9]{4}){3}-[a-f0-9]{12}:", "", model)
  if ((identical(block, "gen_img") && identical(profile, .gen_flux3_id)) ||
      (identical(block, "gen_video") && profile %in% names(.gen_native_video_profiles))) profile else model
}

#' Discover installed native image and video profiles
#'
#' Checks the configured stable-diffusion.cpp executable and the files for
#' each model, including supported SwarmUI image weights. This read-only
#' query does not load a model, modify the catalog or run the executable.
#' The host must check device availability independently before execution.
#' @return A list with the local executable path `binary` (empty if missing)
#'   and a `models` data frame with `model`, `operation` and `label` columns.
#'   Keep the executable path on the host.
#' @export
gen_native_media <- function() {
  runtime <- .gen_native_image_runtime()
  ids <- c(.gen_flux3_id, names(.gen_native_video_profiles))
  profiles <- lapply(ids[-1L], .gen_native_video_runtime)
  ready <- vapply(c(list(runtime), profiles), function(x) is.null(x$problem), logical(1))
  models <- data.frame(model = ids, operation = c("image.generate", rep("video.generate", length(profiles))),
    label = c("FLUX 3 Image Klein Q8", vapply(profiles, function(p) p$profile$name, character(1))),
    stringsAsFactors = FALSE)
  list(binary = runtime$binary, models = models[ready, , drop = FALSE])
}
