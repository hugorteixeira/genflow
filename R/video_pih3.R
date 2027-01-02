# Keep all user values in quoted DGL literals. The graph, weight selection,
# sampling schedule and output path belong to the installed profile.
.gen_pih3_adapter <- function(steps, dwd) {
  sprintf("pi_h3_1_5_%dstep%s_adapter.safetensors", steps, if (dwd) "_dwd" else "")
}

.gen_pih3_args <- function(work, runtime, files, prompt, seed, size, frames, steps) {
  p <- runtime$profile
  stopifnot(steps %in% p$step_choices, length(steps) == 1L)
  names(files) <- names(p$weights)
  adapter <- file.path(normalizePath(dirname(runtime$files[[1L]])), .gen_pih3_adapter(steps, p$dwd))
  paths <- function(name) if (file.exists(file.path(work, name))) list(name) else list()
  # pi-H3 1.5 uses t_max = 1 and t_min_scale = 0.5, before the H3 shifts.
  values <- list(model_path = files[["--diffusion-model"]], adapter_path = adapter,
    text_path = files[["--llm"]], vision = files[["--llm_vision"]],
    connector = files[["--embeddings-connectors"]], vae_path = files[["--vae"]],
    audio_vae_path = files[["--audio-vae"]], first_paths = paths("first.png"),
    last_paths = paths("last.png"), prompt = enc2utf8(prompt), seed = as.integer(seed),
    width = size[[1L]], height = size[[2L]], frames = as.integer(frames), fps = p$fps,
    schedule = c(1 - (seq_len(steps) - 1) / (steps - 0.5), 0))
  literals <- vapply(values, function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE,
    digits = 15, always_decimal = is.double(x))), character(1))
  read_graph <- function(name) readLines(system.file("dgl", name, package = "genflow",
    mustWork = TRUE), warn = FALSE)
  graph <- read_graph("pi-h3.dgl")
  graph[graph == "    # OUTPUT_STAGE"] <- paste(read_graph(if (p$dwd) "pi-h3-dwd.dgl" else "pi-h3-vae.dgl"),
                                                collapse = "\n")
  writeLines(c("# version: 0.0.0", "var {", paste0("    ", names(values), " = ", literals), "}", graph),
    file.path(work, "pi.dgl"), useBytes = TRUE)
  c("-M", "dgl", "--script", "pi.dgl", "--backend", runtime$backend, "--max-vram", runtime$vram,
    "--offload-to-cpu", "--mmap", "--lora-apply-mode", "forward")
}
