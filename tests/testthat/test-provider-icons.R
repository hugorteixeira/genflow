test_that("every built-in provider has a canonical validated monochrome SVG icon", {
  icons_dir <- genflow:::.genflow_provider_icons_dir()
  expect_true(nzchar(icons_dir))
  expect_true(dir.exists(icons_dir))

  builtin_ids <- names(genflow:::.GENFLOW_PROVIDER_LABELS)
  svg_files <- list.files(icons_dir, pattern = "\\.svg$", full.names = FALSE)
  svg_ids <- sub("\\.svg$", "", svg_files)

  expect_setequal(svg_ids, builtin_ids)

  for (id in builtin_ids) {
    meta <- gen_provider_icon(id, include_svg = TRUE)
    expect_type(meta, "list")
    expect_identical(meta$id, id)
    expect_identical(meta$media_type, "image/svg+xml")
    expect_identical(meta$source, "builtin")
    expect_true(file.exists(meta$path))
    expect_match(meta$sha256, "^[0-9a-f]{64}$")
    expect_false(is.object(meta$sha256))
    expect_match(meta$svg, 'viewBox="0 0 24 24"', fixed = TRUE)
    expect_match(meta$svg, "currentColor", fixed = TRUE)
    # Monochrome mask-compatible SVGs must not hardcode fill/stroke colors
    expect_false(grepl("#[0-9a-fA-F]{3,8}|rgb\\(|fill\\s*=\\s*[\"'](white|black)[\"']", meta$svg, ignore.case = TRUE))
  }
})

test_that("gen_provider_icon normalizes aliases and omits markup by default", {
  meta <- gen_provider_icon("openai")
  expect_null(meta$svg)
  expect_identical(meta$id, "openai")

  expect_identical(gen_provider_icon("claude")$id, "anthropic")
  expect_identical(gen_provider_icon("huggingface")$id, "hf")
  expect_identical(gen_provider_icon("llama-cpp")$id, "llamacpp")
  expect_identical(gen_provider_icon("unsloth-studio")$id, "unsloth")
  expect_identical(gen_provider_icon("dashscope")$id, "qwencloud")

  expect_error(gen_provider_icon("nonexistent-provider"), "not found")
  expect_error(gen_provider_icon("openai", include_svg = NA), "TRUE or FALSE")
})

test_that("list_providers and get_provider expose canonical icon metadata", {
  builtins <- list_providers(include_builtin = TRUE, include_custom = FALSE)
  expect_true(all(c("has_icon", "icon_sha256") %in% names(builtins)))
  expect_true(all(builtins$has_icon))
  expect_true(all(grepl("^[0-9a-f]{64}$", builtins$icon_sha256)))

  empty <- list_providers(include_builtin = FALSE, include_custom = FALSE)
  expect_type(empty$has_icon, "logical")
  expect_type(empty$icon_sha256, "character")

  info <- get_provider("openai")
  expect_identical(info$icon, gen_provider_icon("openai"))
})

test_that("custom providers support optional built-in or validated local SVG icons", {
  tmp_dir <- tempfile("genflow-icons-")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  withr::local_options(list(genflow.providers_dir = tmp_dir, genflow.runtime_snapshot = NULL))

  # 1) Custom provider without icon
  set_provider_openai_compat(
    id = "plaincustom",
    base_url = "http://127.0.0.1:9001"
  )
  custom_rows <- list_providers(include_builtin = FALSE, include_custom = TRUE)
  row_plain <- custom_rows[custom_rows$id == "plaincustom", , drop = FALSE]
  expect_false(row_plain$has_icon)
  expect_true(is.na(row_plain$icon_sha256))
  expect_null(gen_provider_icon("plaincustom"))
  expect_null(get_provider("plaincustom")$icon)

  # 2) Custom provider referencing a built-in icon alias
  set_provider_openai_compat(
    id = "aliasedcustom",
    base_url = "http://127.0.0.1:9002",
    icon = "huggingface"
  )
  aliased_meta <- gen_provider_icon("aliasedcustom")
  expect_identical(aliased_meta$id, "aliasedcustom")
  expect_identical(aliased_meta$source, "builtin")
  expect_identical(aliased_meta$sha256, gen_provider_icon("hf")$sha256)

  # 3) Custom provider with validated local SVG icon
  svg_path <- file.path(tmp_dir, "my-mark.svg")
  writeLines(
    c(
      '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" width="24" height="24" fill="currentColor">',
      '  <circle cx="12" cy="12" r="8"/>',
      '</svg>'
    ),
    svg_path
  )
  set_provider_openai_compat(
    id = "svgcustom",
    base_url = "http://127.0.0.1:9003",
    icon = svg_path
  )
  svg_meta <- gen_provider_icon("svgcustom", include_svg = TRUE)
  expect_identical(svg_meta$source, "custom")
  expect_match(svg_meta$sha256, "^[0-9a-f]{64}$")
  expect_match(svg_meta$svg, "<circle", fixed = TRUE)
  expect_identical(get_provider("svgcustom")$icon$sha256, svg_meta$sha256)

  # 4) Reject unsafe SVG inputs
  unsafe_cases <- list(
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24"><script>alert(1)</script></svg>',
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" onload="alert(1)"><circle cx="12" cy="12" r="5"/></svg>',
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24"><foreignObject></foreignObject></svg>',
    '<!DOCTYPE svg><svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24"><circle cx="12" cy="12" r="5"/></svg>',
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24"><a href="javascript:alert(1)"></a></svg>'
  )
  for (idx in seq_along(unsafe_cases)) {
    bad_path <- file.path(tmp_dir, sprintf("bad-%d.svg", idx))
    writeLines(unsafe_cases[[idx]], bad_path)
    res <- genflow:::.genflow_validate_svg_icon(bad_path)
    expect_false(res$valid, info = unsafe_cases[[idx]])
    expect_error(
      set_provider_openai_compat(id = "badcustom", base_url = "http://127.0.0.1:9004", icon = bad_path),
      "Invalid `icon`"
    )
  }
})

test_that("every model lab has a canonical validated monochrome SVG icon", {
  labs_dir <- genflow:::.genflow_lab_icons_dir()
  expect_true(nzchar(labs_dir))
  expect_true(dir.exists(labs_dir))

  lab_ids <- names(genflow:::.GENFLOW_LAB_ICONS)
  svg_files <- list.files(labs_dir, pattern = "\\.svg$", full.names = FALSE)
  svg_ids <- sub("\\.svg$", "", svg_files)
  expect_setequal(svg_ids, lab_ids)

  tbl <- list_model_labs()
  expect_true(all(tbl$has_icon))
  expect_true(all(grepl("^[0-9a-f]{64}$", tbl$icon_sha256)))

  for (id in tbl$id) {
    meta <- gen_lab_icon(id, include_svg = TRUE)
    expect_identical(meta$id, id)
    expect_identical(meta$media_type, "image/svg+xml")
    expect_true(file.exists(meta$path))
    expect_match(meta$svg, 'viewBox="0 0 24 24"', fixed = TRUE)
    expect_match(meta$svg, "currentColor", fixed = TRUE)
    expect_false(grepl("#[0-9a-fA-F]{3,8}|rgb\\(|fill\\s*=\\s*[\"'](white|black)[\"']", meta$svg, ignore.case = TRUE))
  }
})

test_that("gen_model_icon infers creator labs for local and hosted models", {
  # Local STT and local LLM models deduce creator lab
  coh <- gen_model_icon("cohere-transcribe-2-q8_0.gguf", service = "local-native")
  expect_identical(coh$id, "cohere")
  expect_identical(coh$label, "Cohere")
  expect_identical(coh$kind, "lab")
  expect_true(coh$inferred)

  # Unsloth quants keep the Unsloth brand icon
  unsloth_muse <- gen_model_icon("unsloth/Muse-Glimmer-1.5-30B-GGUF", service = "unsloth")
  expect_identical(unsloth_muse$id, "unsloth")
  expect_identical(unsloth_muse$label, "Unsloth")
  expect_identical(unsloth_muse$kind, "provider")
  expect_true(unsloth_muse$inferred)
  expect_identical(unsloth_muse$sha256, gen_provider_icon("unsloth")$sha256)

  unsloth_gemma <- gen_model_icon("unsloth/gemma-4-27b-it-GGUF", service = "ollama")
  expect_identical(unsloth_gemma$id, "unsloth")

  # Non-Unsloth local quants deduce creator lab (Meta / Google Gemini)
  muse <- gen_model_icon("Muse-Glimmer-1.5-30B-GGUF", service = "llamacpp")
  expect_identical(muse$id, "meta")
  expect_identical(muse$label, "Meta")
  expect_identical(muse$kind, "lab")
  expect_true(muse$inferred)

  gemma <- gen_model_icon("bartowski/gemma-4-27b-it-GGUF", service = "ollama")
  expect_identical(gemma$id, "gemini")
  expect_identical(gemma$label, "Google Gemini")
  expect_identical(gemma$kind, "provider")
  expect_true(gemma$inferred)
  expect_identical(gemma$sha256, gen_provider_icon("gemini")$sha256)

  # Distilled and aggregator models
  expect_identical(gen_model_icon("deepseek-r1-distill-qwen-32b", service = "ollama")$id, "deepseek")
  expect_identical(gen_model_icon("bartowski/Meta-Llama-3.3-70B-Instruct-GGUF", service = "llamacpp")$id, "meta")
  expect_identical(gen_model_icon("mistralai/mistral-small-3.1", service = "openrouter")$id, "mistral")
  expect_identical(gen_model_icon("x-ai/grok-3", service = "openrouter")$id, "xai")
  expect_identical(gen_model_icon("qwen3-32b:q4_k_m", service = "ollama")$id, "qwencloud")
  expect_identical(gen_model_icon("whisper-large-v3-turbo.gguf", service = "local-native")$id, "openai")
  expect_identical(gen_model_icon("phi-4-mini", service = "ollama")$id, "microsoft")
  expect_identical(gen_model_icon("parakeet-tdt-0.6b-v3", service = "local-native")$id, "nvidia")
  expect_identical(gen_model_icon("z-ai/glm-4.5", service = "openrouter")$id, "zai")
  expect_identical(gen_model_icon("moonshotai/kimi-k2", service = "openrouter")$id, "moonshot")

  # Fallback display name when local filename is generic
  fallback <- gen_model_icon("local-model", service = "local-openai", fallback_name = "Muse Glimmer")
  expect_identical(fallback$id, "meta")
  expect_true(fallback$inferred)

  # Unknown local model gracefully falls back to hosting provider icon
  unk <- gen_model_icon("my-custom-weights-v1.gguf", service = "unsloth")
  expect_identical(unk$id, "unsloth")
  expect_identical(unk$kind, "provider")
  expect_false(unk$inferred)

  # First-party service uses its own provider icon directly
  oai <- gen_model_icon("gpt-6.3-astra", service = "openai")
  expect_identical(oai$id, "openai")
  expect_identical(oai$kind, "provider")
  expect_false(oai$inferred)
})
