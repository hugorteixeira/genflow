test_that("gen_default_prompts exposes all built-in screenplay and decoupage instructions", {
  prompts <- gen_default_prompts()
  expected <- c(
    "screenplay_extract",
    "screenplay_analyze",
    "screenplay_develop",
    "decoupage_authoring",
    "decoupage_direction",
    "decoupage_scene",
    "decoupage_review",
    "decoupage_repair"
  )
  expect_identical(names(prompts), expected)
  for (key in expected) {
    entry <- prompts[[key]]
    expect_identical(entry$key, key)
    expect_true(is.character(entry$content) && length(entry$content) == 1L && nzchar(trimws(entry$content)))
    expect_true(is.character(entry$protected_note) && length(entry$protected_note) == 1L && nzchar(trimws(entry$protected_note)))
  }
})

test_that("screenplay prompts accept custom editorial instructions while keeping schema and author input", {
  story <- "Um coelho corre pelo jardim."
  custom <- "Escreva o roteiro focando sempre na posição e olhar de cada personagem."
  p <- gen_screenplay_prompt(story, mode = "develop", instructions = custom)
  expect_true(startsWith(p, custom))
  expect_true(grepl("## Output schema", p, fixed = TRUE))
  expect_true(grepl("## Author input", p, fixed = TRUE))
  expect_true(grepl('"mode":"develop"', p, fixed = TRUE))
  expect_error(gen_screenplay_prompt(story, instructions = "   "), "non-empty string")

  base <- list(
    format = "genflow-screenplay",
    schema_version = 1L,
    id = "teste",
    title = "Teste",
    language = "pt-BR",
    characters = list(list(id = "floquinho", name = "Floquinho")),
    scenes = list(list(
      id = "cena_1",
      heading = list(location = "Jardim"),
      elements = list(list(id = "e1", type = "action", text = "Um coelho corre pelo jardim.", origin = "source", source_ref = list(start_line = 1L, end_line = 1L)))
    ))
  )
  custom_analyze <- "Revise o roteiro conferindo postura, olhar e continuidade espacial."
  pa <- gen_screenplay_edit_prompt(base, "analyze", source_text = story, instructions = custom_analyze)
  expect_true(startsWith(pa, custom_analyze))
  expect_true(grepl("Output only JSON matching this schema:", pa, fixed = TRUE))
  expect_true(grepl("Author input", pa, fixed = TRUE))

  review <- list(
    format = "genflow-screenplay-review",
    schema_version = 1L,
    screenplay_id = "teste",
    findings = list()
  )
  custom_dev <- "Aplique as sugestões com máximo rigor descritivo."
  pd <- gen_screenplay_edit_prompt(base, "develop", source_text = story, review = review, instructions = custom_dev)
  expect_true(startsWith(pd, custom_dev))
  expect_true(grepl("Output only JSON matching this schema:", pd, fixed = TRUE))
  expect_true(grepl("Author input", pd, fixed = TRUE))
})

test_that("gen_validate_screenplay_result permits generated beats in extract develop mode only", {
  story <- "Um coelho conhece uma gatinha no jardim."
  doc <- list(
    format = "genflow-screenplay",
    schema_version = 1L,
    id = "jardim",
    title = "Jardim",
    language = "pt-BR",
    characters = list(list(id = "floquinho", name = "Floquinho")),
    scenes = list(list(
      id = "cena_1",
      heading = list(location = "Jardim"),
      elements = list(list(id = "e1", type = "action", text = "Floquinho olha para a cerca e sorri.", origin = "generated"))
    ))
  )
  preserve <- gen_validate_screenplay_result(doc, "extract", source_text = story, extract_mode = "preserve")
  expect_false(preserve$valid)
  expect_identical(preserve$errors[[1L]]$code, "screenplay_provenance")

  develop <- gen_validate_screenplay_result(doc, "extract", source_text = story, extract_mode = "develop")
  expect_true(develop$valid)
})

test_that("gen_decoupage_prompt accepts per-stage prompt overrides while keeping schema, example and data", {
  screenplay <- list(
    format = "genflow-screenplay",
    schema_version = 1L,
    id = "jardim",
    title = "Jardim",
    language = "pt-BR",
    characters = list(list(id = "floquinho", name = "Floquinho")),
    scenes = list(list(
      id = "cena_1",
      heading = list(location = "Jardim"),
      elements = list(list(id = "e1", type = "action", text = "Floquinho entra no jardim.", origin = "generated"))
    ))
  )
  p <- gen_decoupage_prompt(
    screenplay,
    stage = "direction",
    prompt_overrides = list(
      decoupage_authoring = "CUSTOM_AUTHORING_RULE",
      decoupage_direction = "CUSTOM_DIRECTION_RULE"
    )
  )
  expect_true(grepl("CUSTOM_AUTHORING_RULE", p, fixed = TRUE))
  expect_true(grepl("CUSTOM_DIRECTION_RULE", p, fixed = TRUE))
  expect_true(grepl("OUTPUT JSON SCHEMA", p, fixed = TRUE))
  expect_true(grepl("EXAMPLE OUTPUT", p, fixed = TRUE))
  expect_true(grepl("AUTHOR DATA", p, fixed = TRUE))
})

test_that("content contract validates prompt_overrides keys and screenplay extract mode", {
  base_extract <- list(
    content_type = "screenplay_extract",
    source = "ai",
    screenplay = list(schema_version = 1L, mode = "develop"),
    prompt_overrides = list(screenplay_extract = "Minhas instruções personalizadas."),
    ai = list(service = "openai", model = "gpt-4o-mini", content = list(list(text = "Uma ideia breve.")))
  )
  ok <- gen_validate_call("content", base_extract, check_capabilities = FALSE)
  expect_true(ok$valid)

  bad_key <- base_extract
  bad_key$prompt_overrides <- list(decoupage_scene = "Chave errada")
  bad <- gen_validate_call("content", bad_key, check_capabilities = FALSE)
  expect_false(bad$valid)
  expect_true(any(vapply(bad$errors, function(e) identical(e$code, "prompt_override_key"), logical(1))))

  bad_blank <- base_extract
  bad_blank$prompt_overrides <- list(screenplay_extract = "   ")
  blank <- gen_validate_call("content", bad_blank, check_capabilities = FALSE)
  expect_false(blank$valid)
  expect_true(any(vapply(blank$errors, function(e) identical(e$code, "blank_text"), logical(1))))

  bad_mode <- list(
    content_type = "screenplay_analyze",
    source = "ai",
    screenplay = list(schema_version = 1L, mode = "develop"),
    ai = list(service = "openai", model = "gpt-4o-mini", content = list(list(input = "roteiro")))
  )
  m_res <- gen_validate_call("content", bad_mode, check_capabilities = FALSE)
  expect_false(m_res$valid)

  decoupage_ok <- list(
    content_type = "storyboard_decoupage",
    source = "ai",
    prompt_overrides = list(decoupage_authoring = "Regra A", decoupage_scene = "Regra B"),
    ai = list(service = "openai", model = "gpt-4o-mini", content = list(list(input = "roteiro")))
  )
  expect_true(gen_validate_call("content", decoupage_ok, check_capabilities = FALSE)$valid)
})
