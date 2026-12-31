# Canonical provider icon catalog and SVG validation.
# Built-in provider icons live in inst/providers/icons/<id>.svg as monochrome
# `currentColor` geometric SVGs on a 24x24 viewBox.

.genflow_icon_cache <- new.env(parent = emptyenv())

#' @keywords internal
#' @noRd
.genflow_provider_icons_dir <- function() {
  system.file("providers", "icons", package = "genflow")
}

#' @keywords internal
#' @noRd
.genflow_lab_icons_dir <- function() {
  system.file("providers", "labs", package = "genflow")
}

# Model-creator labs whose canonical monochrome SVGs live in
# inst/providers/labs/<id>.svg (labs that are also built-in services reuse
# inst/providers/icons/<id>.svg directly without duplication).
.GENFLOW_LAB_ICONS <- c(
  cohere = "Cohere",
  meta = "Meta",
  mistral = "Mistral",
  xai = "xAI",
  microsoft = "Microsoft",
  nvidia = "NVIDIA",
  zai = "Z.ai",
  moonshot = "Moonshot",
  minimax = "MiniMax",
  bfl = "Black Forest Labs",
  amazon = "Amazon"
)

.GENFLOW_LAB_PROVIDER_LABELS <- c(
  openai = "OpenAI",
  anthropic = "Anthropic",
  gemini = "Google Gemini",
  deepseek = "DeepSeek",
  qwencloud = "Qwen",
  perplexity = "Perplexity",
  hf = "Hugging Face",
  elevenlabs = "ElevenLabs",
  unsloth = "Unsloth"
)

.GENFLOW_MODEL_LAB_ALIASES <- c(
  unsloth = "unsloth",
  "unsloth-studio" = "unsloth",
  unslothstudio = "unsloth",
  google = "gemini",
  gemma = "gemini",
  gemini = "gemini",
  deepmind = "gemini",
  meta = "meta",
  "meta-llama" = "meta",
  metallama = "meta",
  facebook = "meta",
  llama = "meta",
  muse = "meta",
  cohere = "cohere",
  coherelabs = "cohere",
  "cohere-labs" = "cohere",
  cohereforai = "cohere",
  c4ai = "cohere",
  openai = "openai",
  anthropic = "anthropic",
  claude = "anthropic",
  deepseek = "deepseek",
  "deepseek-ai" = "deepseek",
  qwen = "qwencloud",
  qwencloud = "qwencloud",
  alibaba = "qwencloud",
  dashscope = "qwencloud",
  mistral = "mistral",
  mistralai = "mistral",
  xai = "xai",
  "x-ai" = "xai",
  grok = "xai",
  microsoft = "microsoft",
  msft = "microsoft",
  nvidia = "nvidia",
  zai = "zai",
  "z-ai" = "zai",
  "zai-org" = "zai",
  zhipu = "zai",
  zhipuai = "zai",
  thudm = "zai",
  glm = "zai",
  moonshot = "moonshot",
  moonshotai = "moonshot",
  kimi = "moonshot",
  minimax = "minimax",
  minimaxai = "minimax",
  perplexity = "perplexity",
  bfl = "bfl",
  "black-forest-labs" = "bfl",
  blackforestlabs = "bfl",
  flux = "bfl",
  amazon = "amazon",
  aws = "amazon",
  hf = "hf",
  huggingface = "hf",
  huggingfaceh4 = "hf",
  huggingfacetb = "hf",
  elevenlabs = "elevenlabs"
)

# First-party hosted services whose models belong to that single lab.
.GENFLOW_FIRST_PARTY_LAB_SERVICES <- c(
  "openai",
  "anthropic",
  "gemini",
  "deepseek",
  "qwencloud",
  "perplexity",
  "elevenlabs",
  "assemblyai",
  "voicegain"
)

# Common quantizer / mirror / community namespaces that wrap another lab's model.
# Note: `unsloth` is intentionally excluded because Unsloth quants carry their
# own canonical Unsloth brand mark.
.GENFLOW_MODEL_WRAPPER_ORGS <- c(
  "bartowski",
  "ggml-org",
  "mlx-community",
  "lmstudio-community",
  "hugging-quants",
  "tensorblock",
  "mradermacher",
  "quantfactory",
  "thebloke",
  "second-state",
  "maziyarpanahi",
  "davidau",
  "turboderp",
  "bullerwins",
  "library",
  "local",
  "models"
)

# Ordered family patterns (specific/distilled prefixes before base families).
.GENFLOW_MODEL_LAB_PATTERNS <- list(
  list(id = "unsloth", pattern = "(^|[-_/.: ])unsloth([-_/.: ]|$)"),
  list(id = "cohere", pattern = "(^|[-_/.: ])(cohere|c4ai|command[-_ .]?[ra]|aya[-_ .]?(expanse|vision|23|101))([-_/.: ]|$|\\d)"),
  list(id = "deepseek", pattern = "(^|[-_/.: ])deepseek([-_/.: ]|$|[a-z0-9])"),
  list(id = "anthropic", pattern = "(^|[-_/.: ])claude([-_/.: ]|$|\\d)"),
  list(id = "gemini", pattern = "(^|[-_/.: ])(gemini|gemma|paligemma|codegemma|shieldgemma|medgemma|txgemma|vaultgemma|learnlm|imagen|veo)([-_/.: ]|$|\\d)"),
  list(id = "meta", pattern = "(^|[-_/.: ])(meta[-_ .]?llama|llama|codellama|muse([-_ .:]?(glimmer|spark|mini|pro|flash|lite|large|\\d)|$)|chameleon|seamlessm4t|wav2vec)([-_/.: ]|$|\\d)"),
  list(id = "openai", pattern = "(^|[-_/.: ])(openai|chatgpt|whisper|dall[-_ .]?e|sora|gpt[-_ .]?(\\d|oss|4o|mini|nano|turbo|codex)|o[134]([-_ .:]?(mini|pro|preview|high|low|deep)|$))"),
  list(id = "qwencloud", pattern = "(^|[-_/.: ])(qwen|qwq|qvq|wan2)([-_/.: ]|$|\\d)"),
  list(id = "mistral", pattern = "(^|[-_/.: ])(mistral|mixtral|ministral|codestral|pixtral|devstral|magistral|voxtral|mathstral)([-_/.: ]|$|\\d)"),
  list(id = "xai", pattern = "(^|[-_/.: ])grok([-_/.: ]|$|\\d)"),
  list(id = "microsoft", pattern = "(^|[-_/.: ])(phi[-_ .]?[1-5]|mai[-_ .]?(ds|1|2)|wizardlm|orca[-_ .]?2|florence[-_ .]?2|kosmos)([-_/.: ]|$|\\d|[a-z])"),
  list(id = "nvidia", pattern = "(^|[-_/.: ])(nemotron|parakeet|canary[-_ .]?(1b|qwen|\\d)|cosmos[-_ .]?reason)([-_/.: ]|$|\\d)"),
  list(id = "zai", pattern = "(^|[-_/.: ])(glm[-_ .]?[345]|chatglm|cogview|cogvideo|autoglm)([-_/.: ]|$|\\d|[a-z])"),
  list(id = "moonshot", pattern = "(^|[-_/.: ])(kimi|moonshot)([-_/.: ]|$|\\d)"),
  list(id = "minimax", pattern = "(^|[-_/.: ])(minimax|abab)([-_/.: ]|$|\\d)"),
  list(id = "perplexity", pattern = "(^|[-_/.: ])sonar([-_ .]?(pro|reasoning|deep)|$)"),
  list(id = "bfl", pattern = "(^|[-_/.: ])flux([._ -]?(1|2|pro|dev|schnell|kontext)|$)"),
  list(id = "amazon", pattern = "(^|[-_/.: ])nova[-_ .]?(micro|lite|pro|premier|canvas|reel|sonic)([-_/.: ]|$)"),
  list(id = "hf", pattern = "(^|[-_/.: ])(smollm|smolvlm|starcoder|zephyr|idefics)([-_/.: ]|$|\\d)")
)

#' @keywords internal
#' @noRd
.genflow_validate_svg_icon <- function(path, max_bytes = 16384L) {
  fail <- function(reason) list(valid = FALSE, reason = reason)
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(trimws(path))) {
    return(fail("Icon path must be a non-empty string."))
  }
  if (!file.exists(path) || dir.exists(path)) {
    return(fail("Icon file does not exist."))
  }
  if (!identical(tolower(tools::file_ext(path)), "svg")) {
    return(fail("Icon file must have a .svg extension."))
  }
  info <- file.info(path)
  size <- info$size[[1L]]
  if (is.na(size) || size <= 0 || size > max_bytes) {
    return(fail(sprintf("SVG icon must be between 1 and %d bytes.", as.integer(max_bytes))))
  }
  raw_bytes <- readBin(path, what = "raw", n = as.integer(size) + 1L)
  if (!length(raw_bytes) || length(raw_bytes) > max_bytes || any(raw_bytes == as.raw(0L))) {
    return(fail("SVG icon contains invalid binary bytes."))
  }
  txt <- rawToChar(raw_bytes)
  Encoding(txt) <- "UTF-8"
  if (!validUTF8(txt)) {
    return(fail("SVG icon must be valid UTF-8."))
  }
  trimmed <- trimws(txt)
  if (!grepl("^<svg\\b[^>]*>", trimmed, ignore.case = TRUE) ||
      !grepl("</svg>$", trimmed, ignore.case = TRUE)) {
    return(fail("SVG icon must have a single <svg> root element."))
  }
  if (!grepl("xmlns\\s*=\\s*[\"']http://www\\.w3\\.org/2000/svg[\"']", trimmed)) {
    return(fail("SVG icon must declare the W3C SVG namespace."))
  }
  if (!grepl("\\bviewBox\\s*=\\s*[\"'][^\"']+[\"']", trimmed)) {
    return(fail("SVG icon must declare a viewBox attribute."))
  }
  scrubbed <- gsub("http://www.w3.org/2000/svg", "", trimmed, fixed = TRUE)
  if (grepl("<!doctype|<!entity", scrubbed, ignore.case = TRUE)) {
    return(fail("SVG icon must not contain DOCTYPE or ENTITY declarations."))
  }
  if (grepl("<\\s*(script|style|foreignobject|iframe|object|embed|image|use|animate[a-z]*|set)\\b",
            scrubbed, ignore.case = TRUE)) {
    return(fail("SVG icon contains disallowed elements."))
  }
  if (grepl("\\bon[a-z]+\\s*=", scrubbed, ignore.case = TRUE)) {
    return(fail("SVG icon must not contain inline event handlers."))
  }
  if (grepl("\\b(xlink:)?href\\s*=", scrubbed, ignore.case = TRUE)) {
    return(fail("SVG icon must not contain href references."))
  }
  if (grepl("(javascript|vbscript|data):|https?://", scrubbed, ignore.case = TRUE)) {
    return(fail("SVG icon must not contain external or executable URIs."))
  }

  list(
    valid = TRUE,
    svg = txt,
    sha256 = unclass(as.character(openssl::sha256(raw_bytes))),
    bytes = length(raw_bytes)
  )
}

#' @keywords internal
#' @noRd
.genflow_normalize_icon_spec <- function(icon, strict = TRUE) {
  if (is.null(icon) || length(icon) == 0L || (length(icon) == 1L && is.na(icon))) {
    return(NULL)
  }
  if (!is.character(icon) || length(icon) != 1L) {
    stop("`icon` must be NULL or a single string.", call. = FALSE)
  }
  val <- trimws(icon)
  if (!nzchar(val)) {
    return(NULL)
  }
  if (grepl("[\r\n]", val)) {
    stop("`icon` must not contain line breaks.", call. = FALSE)
  }
  if (!grepl("[/\\\\]", val) && !grepl("\\.svg$", val, ignore.case = TRUE)) {
    alias_id <- .genflow_normalize_service_alias(val)
    if (alias_id %in% .genflow_builtin_services()) {
      return(alias_id)
    }
    if (isTRUE(strict)) {
      stop("`icon` '", val, "' is not a built-in provider id or a .svg file path.", call. = FALSE)
    }
    return(NULL)
  }
  expanded <- path.expand(val)
  if (isTRUE(strict)) {
    validated <- .genflow_validate_svg_icon(expanded)
    if (!isTRUE(validated$valid)) {
      stop("Invalid `icon`: ", validated$reason, call. = FALSE)
    }
    return(normalizePath(expanded, winslash = "/", mustWork = TRUE))
  }
  expanded
}

#' @keywords internal
#' @noRd
.genflow_builtin_icon_path <- function(id) {
  if (!is.character(id) || length(id) != 1L || !(id %in% .genflow_builtin_services())) {
    return(NULL)
  }
  icons_dir <- .genflow_provider_icons_dir()
  if (!nzchar(icons_dir) || !dir.exists(icons_dir)) {
    return(NULL)
  }
  candidate <- file.path(icons_dir, paste0(id, ".svg"))
  if (!file.exists(candidate) || dir.exists(candidate)) {
    return(NULL)
  }
  root_norm <- normalizePath(icons_dir, winslash = "/", mustWork = TRUE)
  path_norm <- normalizePath(candidate, winslash = "/", mustWork = TRUE)
  if (!startsWith(path_norm, paste0(root_norm, "/"))) {
    return(NULL)
  }
  path_norm
}

#' @keywords internal
#' @noRd
.genflow_resolve_provider_icon <- function(id_norm, custom_cfg = NULL) {
  if (is.null(custom_cfg)) {
    path <- .genflow_builtin_icon_path(id_norm)
    if (is.null(path)) {
      return(NULL)
    }
    return(list(path = path, source = "builtin"))
  }

  spec <- trimws(as.character(custom_cfg$icon_spec %||% "")[1L])
  if (!nzchar(spec)) {
    return(NULL)
  }
  if (!grepl("[/\\\\]", spec) && !grepl("\\.svg$", spec, ignore.case = TRUE)) {
    alias_id <- .genflow_normalize_service_alias(spec)
    path <- .genflow_builtin_icon_path(alias_id)
    if (!is.null(path)) {
      return(list(path = path, source = "builtin"))
    }
    return(NULL)
  }
  expanded <- path.expand(spec)
  if (!file.exists(expanded) || dir.exists(expanded)) {
    return(NULL)
  }
  list(path = normalizePath(expanded, winslash = "/", mustWork = TRUE), source = "custom")
}

#' @keywords internal
#' @noRd
.genflow_provider_icon_descriptor <- function(id_norm, custom_cfg = NULL, include_svg = FALSE) {
  resolved <- .genflow_resolve_provider_icon(id_norm, custom_cfg = custom_cfg)
  if (is.null(resolved)) {
    return(NULL)
  }
  info <- file.info(resolved$path)
  cache_key <- paste(resolved$path, as.numeric(info$mtime[[1L]]), info$size[[1L]], sep = "|")
  cached <- if (exists(cache_key, envir = .genflow_icon_cache, inherits = FALSE)) {
    get(cache_key, envir = .genflow_icon_cache, inherits = FALSE)
  } else {
    validated <- .genflow_validate_svg_icon(resolved$path)
    if (!isTRUE(validated$valid)) {
      if (identical(resolved$source, "builtin")) {
        stop("Built-in icon for provider '", id_norm, "' is invalid: ", validated$reason, call. = FALSE)
      }
      warning("Ignoring invalid custom icon for provider '", id_norm, "': ", validated$reason, call. = FALSE)
      return(NULL)
    }
    entry <- list(sha256 = validated$sha256, svg = validated$svg)
    assign(cache_key, entry, envir = .genflow_icon_cache)
    entry
  }

  out <- list(
    id = id_norm,
    path = resolved$path,
    media_type = "image/svg+xml",
    sha256 = cached$sha256,
    source = resolved$source
  )
  if (isTRUE(include_svg)) {
    out$svg <- cached$svg
  }
  out
}

#' Get canonical provider icon metadata
#'
#' Resolves the validated monochrome SVG icon associated with a registered
#' built-in or custom provider. Built-in icons are shipped under
#' `inst/providers/icons/<id>.svg` using a 24x24 `viewBox` and `currentColor`
#' so downstream interfaces can adapt them across light, dark, and custom themes
#' without bundling provider-specific assets.
#'
#' @param service Provider identifier or alias (e.g. `"openai"`, `"huggingface"`,
#'   `"llama-cpp"`).
#' @param include_svg Logical; when `TRUE`, includes the validated UTF-8 SVG
#'   markup under `svg`. Defaults to `FALSE`.
#'
#' @return A list with fields `id`, `path`, `media_type` (`"image/svg+xml"`),
#'   `sha256`, `source` (`"builtin"` or `"custom"`), and optionally `svg`; or
#'   `NULL` when a custom provider has no icon configured.
#' @examples
#' gen_provider_icon("openai")
#' @export
gen_provider_icon <- function(service, include_svg = FALSE) {
  include_svg <- .genflow_validate_flag(include_svg, "include_svg")
  id_norm <- .genflow_normalize_provider_id(.genflow_normalize_service_alias(service))
  custom_cfg <- .genflow_get_custom_provider(id_norm)
  if (!is.null(custom_cfg)) {
    return(.genflow_provider_icon_descriptor(id_norm, custom_cfg = custom_cfg, include_svg = include_svg))
  }
  if (id_norm %in% .genflow_builtin_services()) {
    return(.genflow_provider_icon_descriptor(id_norm, custom_cfg = NULL, include_svg = include_svg))
  }
  stop("Provider '", id_norm, "' not found.", call. = FALSE)
}

#' @keywords internal
#' @noRd
.genflow_normalize_lab_id <- function(lab) {
  if (!is.character(lab) || length(lab) != 1L || is.na(lab)) {
    return("")
  }
  key <- tolower(trimws(lab))
  if (!nzchar(key)) {
    return("")
  }
  if (key %in% names(.GENFLOW_MODEL_LAB_ALIASES)) {
    return(unname(.GENFLOW_MODEL_LAB_ALIASES[[key]]))
  }
  if (key %in% names(.GENFLOW_LAB_ICONS) || key %in% names(.GENFLOW_LAB_PROVIDER_LABELS)) {
    return(key)
  }
  ""
}

#' @keywords internal
#' @noRd
.genflow_lab_icon_path <- function(lab_id) {
  if (lab_id %in% names(.GENFLOW_LAB_ICONS)) {
    labs_dir <- .genflow_lab_icons_dir()
    if (!nzchar(labs_dir) || !dir.exists(labs_dir)) {
      return(NULL)
    }
    candidate <- file.path(labs_dir, paste0(lab_id, ".svg"))
    if (!file.exists(candidate) || dir.exists(candidate)) {
      return(NULL)
    }
    root_norm <- normalizePath(labs_dir, winslash = "/", mustWork = TRUE)
    path_norm <- normalizePath(candidate, winslash = "/", mustWork = TRUE)
    if (!startsWith(path_norm, paste0(root_norm, "/"))) {
      return(NULL)
    }
    return(list(path = path_norm, icon_kind = "lab"))
  }
  if (lab_id %in% names(.GENFLOW_LAB_PROVIDER_LABELS)) {
    path <- .genflow_builtin_icon_path(lab_id)
    if (!is.null(path)) {
      return(list(path = path, icon_kind = "provider"))
    }
  }
  NULL
}

#' @keywords internal
#' @noRd
.genflow_lab_label <- function(lab_id) {
  if (lab_id %in% names(.GENFLOW_LAB_ICONS)) {
    return(unname(.GENFLOW_LAB_ICONS[[lab_id]]))
  }
  if (lab_id %in% names(.GENFLOW_LAB_PROVIDER_LABELS)) {
    return(unname(.GENFLOW_LAB_PROVIDER_LABELS[[lab_id]]))
  }
  if (lab_id %in% names(.GENFLOW_PROVIDER_LABELS)) {
    return(unname(.GENFLOW_PROVIDER_LABELS[[lab_id]]))
  }
  lab_id
}

#' @keywords internal
#' @noRd
.genflow_validate_cached_icon <- function(path, label_for_err) {
  info <- file.info(path)
  cache_key <- paste(path, as.numeric(info$mtime[[1L]]), info$size[[1L]], sep = "|")
  if (exists(cache_key, envir = .genflow_icon_cache, inherits = FALSE)) {
    return(get(cache_key, envir = .genflow_icon_cache, inherits = FALSE))
  }
  validated <- .genflow_validate_svg_icon(path)
  if (!isTRUE(validated$valid)) {
    stop("Built-in icon for '", label_for_err, "' is invalid: ", validated$reason, call. = FALSE)
  }
  entry <- list(sha256 = validated$sha256, svg = validated$svg)
  assign(cache_key, entry, envir = .genflow_icon_cache)
  entry
}

#' @keywords internal
#' @noRd
.genflow_infer_model_lab <- function(model) {
  if (!is.character(model) || length(model) != 1L || is.na(model)) {
    return("")
  }
  raw <- tolower(trimws(model))
  if (!nzchar(raw)) {
    return("")
  }
  # Strip file extensions and tag suffixes while preserving namespace structure.
  cleaned <- sub("\\.(gguf|bin|safetensors|onnx|pt|pth|mlmodel)$", "", raw)
  cleaned <- sub(":[^/:]+$", "", cleaned)

  # 1. Explicit creator namespace (e.g. "google/gemma-4", "meta-llama/...",
  #    "coherelabs/..."), skipping quantizer/republisher wrapper orgs.
  parts <- strsplit(cleaned, "/", fixed = TRUE)[[1L]]
  parts <- parts[nzchar(parts)]
  if (length(parts) >= 2L) {
    for (org in parts[-length(parts)]) {
      if (org %in% .GENFLOW_MODEL_WRAPPER_ORGS) next
      org_lab <- .genflow_normalize_lab_id(org)
      if (nzchar(org_lab)) {
        return(org_lab)
      }
    }
  }

  # 2. Match model family patterns against the model name/stem.
  target <- if (length(parts) >= 1L) parts[length(parts)] else cleaned
  for (rule in .GENFLOW_MODEL_LAB_PATTERNS) {
    if (grepl(rule$pattern, target, perl = TRUE)) {
      return(rule$id)
    }
  }
  # Fallback across full cleaned string if basename was generic (e.g. "cohere/model")
  if (!identical(target, cleaned)) {
    for (rule in .GENFLOW_MODEL_LAB_PATTERNS) {
      if (grepl(rule$pattern, cleaned, perl = TRUE)) {
        return(rule$id)
      }
    }
  }
  ""
}

#' Get canonical model lab icon metadata
#'
#' Resolves the validated monochrome SVG icon for a model creator lab (e.g.
#' `"cohere"`, `"meta"`, `"mistral"`, `"gemini"`, `"openai"`). Dedicated lab
#' icons live in `inst/providers/labs/<id>.svg`, while labs that are also
#' built-in services reuse `inst/providers/icons/<id>.svg`.
#'
#' @param lab Lab identifier or alias (e.g. `"cohere"`, `"meta"`, `"google"`,
#'   `"gemma"`, `"mistral"`, `"xai"`).
#' @param include_svg Logical; when `TRUE`, includes validated UTF-8 SVG markup
#'   under `svg`. Defaults to `FALSE`.
#'
#' @return A list with fields `id`, `label`, `kind` (`"lab"` or `"provider"`),
#'   `path`, `media_type` (`"image/svg+xml"`), `sha256`, `source` (`"builtin"`),
#'   and optionally `svg`.
#' @examples
#' gen_lab_icon("cohere")
#' gen_lab_icon("meta")
#' @export
gen_lab_icon <- function(lab, include_svg = FALSE) {
  include_svg <- .genflow_validate_flag(include_svg, "include_svg")
  lab_id <- .genflow_normalize_lab_id(lab)
  if (!nzchar(lab_id)) {
    stop("Model lab '", as.character(lab)[1L], "' not found.", call. = FALSE)
  }
  resolved <- .genflow_lab_icon_path(lab_id)
  if (is.null(resolved)) {
    stop("Built-in icon for model lab '", lab_id, "' not found.", call. = FALSE)
  }
  cached <- .genflow_validate_cached_icon(resolved$path, lab_id)
  out <- list(
    id = lab_id,
    label = .genflow_lab_label(lab_id),
    kind = resolved$icon_kind,
    path = resolved$path,
    media_type = "image/svg+xml",
    sha256 = cached$sha256,
    source = "builtin"
  )
  if (isTRUE(include_svg)) {
    out$svg <- cached$svg
  }
  out
}

#' List canonical model lab icons
#'
#' Returns the table of model creator labs recognized by [gen_model_icon()]
#' and [gen_lab_icon()], including whether each icon comes from
#' `inst/providers/labs/` or reuses a built-in provider icon.
#'
#' @return A data frame with columns `id`, `label`, `kind`, `has_icon`,
#'   `icon_sha256`, and `path`.
#' @examples
#' list_model_labs()
#' @export
list_model_labs <- function() {
  all_ids <- c(names(.GENFLOW_LAB_ICONS), names(.GENFLOW_LAB_PROVIDER_LABELS))
  rows <- lapply(all_ids, function(id) {
    meta <- tryCatch(gen_lab_icon(id), error = function(e) NULL)
    data.frame(
      id = id,
      label = .genflow_lab_label(id),
      kind = if (is.null(meta)) NA_character_ else meta$kind,
      has_icon = !is.null(meta),
      icon_sha256 = if (is.null(meta)) NA_character_ else meta$sha256,
      path = if (is.null(meta)) NA_character_ else meta$path,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

#' Infer and resolve the canonical icon for a model
#'
#' Resolves the most specific monochrome SVG icon for a model. For local
#' runtimes (`local-native`, `ollama`, `llamacpp`, `unsloth`, `local-openai`)
#' and multi-lab hosts (`openrouter`, `hf`, `groq`, `together`, etc.), infers
#' the creator lab from the model identifier (e.g. `cohere-transcribe-2` ->
#' `"cohere"`, `muse-glimmer` -> `"meta"`, `gemma-4` -> `"gemini"`). When no
#' lab can be inferred or when `service` is a first-party provider, falls back
#' to [gen_provider_icon()].
#'
#' @param model Model identifier, filename, or display string (e.g.
#'   `"cohere-transcribe-2-q8_0.gguf"`, `"unsloth/gemma-4-27b-it-GGUF"`,
#'   `"muse-glimmer"`).
#' @param service Optional hosting provider identifier or alias (e.g.
#'   `"local-native"`, `"unsloth"`, `"ollama"`, `"openrouter"`, `"openai"`).
#' @param fallback_name Optional secondary label (such as a user-facing display
#'   name) inspected only if `model` does not reveal a known lab.
#' @param include_svg Logical; when `TRUE`, includes validated UTF-8 SVG markup
#'   under `svg`. Defaults to `FALSE`.
#'
#' @return A list with fields `id`, `label`, `kind` (`"lab"` or `"provider"`),
#'   `inferred` (logical), `path`, `media_type` (`"image/svg+xml"`), `sha256`,
#'   `source`, and optionally `svg`; or `NULL` if neither a lab nor a provider
#'   icon can be resolved.
#' @examples
#' gen_model_icon("cohere-transcribe-2-q8_0.gguf", service = "local-native")
#' gen_model_icon("muse-glimmer", service = "unsloth")
#' gen_model_icon("gemma-4-27b-it", service = "ollama")
#' @export
gen_model_icon <- function(model, service = NULL, fallback_name = NULL, include_svg = FALSE) {
  include_svg <- .genflow_validate_flag(include_svg, "include_svg")
  svc_norm <- ""
  if (!is.null(service) && is.character(service) && length(service) == 1L &&
      !is.na(service) && nzchar(trimws(service))) {
    svc_norm <- .genflow_normalize_service_alias(trimws(service))
  }

  # 1. First-party single-lab services already own their canonical brand icon.
  if (nzchar(svc_norm) && svc_norm %in% .GENFLOW_FIRST_PARTY_LAB_SERVICES) {
    meta <- tryCatch(gen_provider_icon(svc_norm, include_svg = include_svg), error = function(e) NULL)
    if (!is.null(meta)) {
      meta$label <- .genflow_lab_label(svc_norm)
      meta$kind <- "provider"
      meta$inferred <- FALSE
      return(meta)
    }
  }

  # 2. Infer creator lab from model id (and optionally fallback display name).
  inferred_lab <- .genflow_infer_model_lab(model)
  if (!nzchar(inferred_lab) && !is.null(fallback_name)) {
    inferred_lab <- .genflow_infer_model_lab(fallback_name)
  }
  if (nzchar(inferred_lab)) {
    meta <- tryCatch(gen_lab_icon(inferred_lab, include_svg = include_svg), error = function(e) NULL)
    if (!is.null(meta)) {
      meta$inferred <- TRUE
      return(meta)
    }
  }

  # 3. Fallback to hosting provider icon when lab cannot be deduced.
  if (nzchar(svc_norm)) {
    meta <- tryCatch(gen_provider_icon(svc_norm, include_svg = include_svg), error = function(e) NULL)
    if (!is.null(meta)) {
      lbl <- if (svc_norm %in% names(.GENFLOW_PROVIDER_LABELS)) {
        unname(.GENFLOW_PROVIDER_LABELS[[svc_norm]])
      } else {
        svc_norm
      }
      meta$label <- lbl
      meta$kind <- "provider"
      meta$inferred <- FALSE
      return(meta)
    }
  }

  NULL
}
