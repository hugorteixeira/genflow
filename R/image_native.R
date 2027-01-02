# FLUX 3 Image Klein (distilled), stable-diffusion.cpp's img_gen path.
# Keep model IDs portable. Only the host can resolve weights and binaries.
.gen_flux3_id <- "flux-3-image-klein-q8_0"
.gen_flux3_max_refs <- 10L
.gen_flux3_step <- 16L
.gen_is_flux3 <- function(block, service, model) {
  identical(block, "gen_img") && identical(service, "local-native") && identical(model, .gen_flux3_id)
}

.gen_flux3_schema <- function() {
  edge <- list(type = "integer", minimum = .gen_flux3_step, default = 1024L,
    description = "Use múltiplos de 16 pixels. Para 16:9, experimente 1280 × 720.")
  list(type = "object", properties = list(
    y = edge, h = edge,
    steps = list(type = "integer", minimum = 1L, maximum = .Machine$integer.max, default = 16L,
      description = "O modelo destilado usa 16 passos por padrão, com Euler e CFG 1."),
    temp = list(type = "number", enum = list(1), default = 1),
    model_options = list(type = "object", additionalProperties = FALSE, properties = list(
      seed = list(type = "integer", minimum = -1L, maximum = .Machine$integer.max, default = -1L,
        title = "Semente", description = "Use -1 para sortear ou repita o mesmo inteiro para comparar variações.")))),
    required = list(), additionalProperties = FALSE)
}

.gen_native_image_runtime <- function() {
  weights <- c("--diffusion-model" = "flux-3-image-klein-Q8_0.gguf",
               "--llm" = "Qwen3-VL-4B-Instruct-Q4_K_M.gguf",
               "--vae" = "flux2-vae.safetensors")
  # Unlike SwarmUI's multimodal loader, this backend encodes reference
  # pictures through the VAE. No second copy of the vision projector is needed.
  explicit <- .genflow_first_env(c("GENFLOW_SDCPP_IMAGE_MODELS_DIR", "GENFLOW_SDCPP_MODELS_DIR"))
  roots <- path.expand(if (nzchar(explicit)) explicit else
    c(file.path(.gen_sdcpp_root(), "models"), "~/SwarmUI/Models"))
  files <- vapply(seq_along(weights), function(i) {
    choices <- c(file.path(roots, weights[i]),
      file.path(roots, c("unet", "text_encoders", "VAE/Flux")[i], weights[i]),
      file.path(roots, c("diffusion_models", "text_encoders", "vae")[i], weights[i]))
    choices[match(TRUE, file.exists(choices), nomatch = 1L)]
  }, character(1))
  .gen_sdcpp_runtime(stats::setNames(files, names(weights)))
}

.gen_native_image_catalog <- function(installed_only = FALSE) {
  runtime <- .gen_native_image_runtime()
  row <- data.frame(service = "local-native", model = .gen_flux3_id, type = "Image", pricing = "",
    description = runtime$problem %||% paste("FLUX 3 Image Klein Q8", "stable-diffusion.cpp", runtime$backend,
      "Texto ou até 10 imagens de referência · 16 passos por padrão", sep = " · "))
  if (installed_only && !is.null(runtime$problem)) row[FALSE, , drop = FALSE] else row
}

.gen_img_native <- function(prompt, model, temp, steps, h, y, directory, label_sanitized, budget,
                            references = list(), model_options = list()) {
  setup <- function(reason) .gen_stop("image_native_setup", params = list(reason = reason),
    stage = "preflight", outcome = "not_started")
  if (!identical(model, .gen_flux3_id)) setup("Modelo de imagem desconhecido.")
  if (grepl("<[[:space:]]*lora[[:space:]]*:", prompt, ignore.case = TRUE))
    setup("Este perfil não aceita adaptadores LoRA no texto.")
  runtime <- .gen_native_image_runtime()
  if (!is.null(runtime$problem)) setup(runtime$problem)
  work <- tempfile("genflow-flux3-")
  if (!dir.create(work, mode = "0700")) setup("Não foi possível criar a pasta temporária.")
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  # The common reference boundary has validated and decoded the original
  # files. Stage only their bytes under generated names, in input order.
  refs <- vapply(seq_along(references), function(i) {
    bytes <- .gen_image_bytes(.gen_image_source(references[[i]]), budget())
    ext <- .gen_image_signature(bytes)
    path <- file.path(work, sprintf("ref-%02d.%s", i, ext))
    writeBin(bytes, path)
    if (ext != "webp") return(path)
    png <- paste0(path, ".png")
    converted <- processx::run("ffmpeg", c("-v","error","-xerror","-i",path,"-frames:v","1","-threads","1",png),
      timeout = min(30, budget()), error_on_status = FALSE)
    if (converted$status != 0L) setup("Falha ao preparar uma referência WebP.")
    png
  }, character(1))
  out <- file.path(work, "image.png")
  files <- normalizePath(runtime$files, mustWork = TRUE)
  seed <- model_options[["seed"]] %||% -1L
  args <- c("-M", "img_gen", "--backend", runtime$backend,
    as.vector(rbind(names(runtime$files), files)),
    if (length(refs)) as.vector(rbind("--ref-image", refs)),
    "-p", prompt, "-W", as.character(as.integer(y)), "-H", as.character(as.integer(h)),
    "--sampling-method", "euler", "--cfg-scale", "1", "--steps", as.character(as.integer(steps)),
    "--seed", as.character(as.integer(seed)), "--offload-to-cpu", "--max-vram", runtime$vram,
    "--mmap", "--disable-image-metadata", "-o", out)
  run <- processx::run(normalizePath(runtime$binary), args, wd = work, timeout = budget(),
    cleanup_tree = TRUE, error_on_status = FALSE)
  if (isTRUE(run$timeout)) .gen_stop("image_native_timeout", stage = "inference", outcome = "failed")
  if (run$status != 0L) .gen_stop("image_native_failed", params = list(status = run$status),
    stage = "inference", outcome = "failed")
  if (!isTRUE(file.size(out) > 0)) .gen_stop("image_native_output", stage = "output_validation")
  receipt <- .gen_image_receipt(list(.gen_image_source(.gen_image_read_file(out))),
    "local-native", model, h, y, sprintf("%dx%d", y, h))
  .gen_image_publish(receipt, directory, label_sanitized, budget)
}
