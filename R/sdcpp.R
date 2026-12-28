# The host selects the binary and GPU. Portable jobs can select a known
# checkpoint, never an executable, model path or extra command line flags.
.gen_sdcpp_root <- function() {
  file.path(.genflow_first_env("XDG_DATA_HOME", "~/.local/share"), "genflow", "stable-diffusion.cpp")
}

.gen_sdcpp_runtime <- function(files, extra = NULL) {
  default <- path.expand(file.path(.gen_sdcpp_root(), "bin", "sd-cli"))
  bin <- path.expand(.genflow_first_env("GENFLOW_SDCPP_BIN", if (file.exists(default)) default else "sd-cli"))
  bin <- unname(Sys.which(bin))
  required <- c(files, extra)
  info <- file.info(required)
  missing <- is.na(info$size) | info$isdir | info$size <= 0 | file.access(required, 4L) != 0L
  backend <- tolower(.genflow_first_env("GENFLOW_SDCPP_BACKEND", "vulkan0"))
  vram <- .genflow_first_env("GENFLOW_SDCPP_MAX_VRAM", "10")
  problem <- if (!nzchar(bin)) "Executável sd-cli ausente." else if (any(missing)) {
    paste("Pesos ausentes ou incompletos", paste(basename(required[missing]), collapse = ", "))
  } else if (!grepl("^vulkan[0-9]+$", backend) || !grepl("^[1-9][0-9]?$", vram)) {
    "Use um dispositivo como vulkan0 e um limite de VRAM entre 1 e 99 GiB."
  }
  list(binary = bin, files = files, backend = backend, vram = vram, problem = problem)
}
