screenplay_fixture <- function() {
  list(format = "genflow-screenplay", schema_version = 1L, id = "station", title = "The key",
    language = "en", characters = list(list(id = "lee", name = "Lee")), scenes = list(
      list(id = "platform", heading = list(location = "Platform", time_of_day = "Night"),
        elements = list(
          list(id = "arrives", type = "action", text = "A train stops.", origin = "adapted",
            source_ref = list(start_line = 1L, end_line = 1L)),
          list(id = "calls", type = "dialogue", speaker_id = "lee", delivery = "off_screen",
            text = "Wait for me.", origin = "source", source_ref = list(start_line = 3L, end_line = 4L)))),
      list(id = "yesterday", heading = list(setting = "interior", location = "Kitchen", time_note = "Yesterday"),
        elements = list(list(id = "remembers", type = "dialogue", speaker_id = "lee", delivery = "voice_over",
          text = "I still had the key.", origin = "source", source_ref = list(start_line = 5L, end_line = 5L))))))
}
screenplay_source <- "The train comes to a stop.\r\n\r\nLEE (O.S.) Wait for\r\nme.\r\nLEE (V.O.) I still had the key."
screenplay_paths <- function(report) vapply(report$errors, function(e) e$path, character(1))

test_that("a written screenplay keeps presentation order, dialogue modes and exact source lines", {
  document <- screenplay_fixture()
  json <- jsonlite::toJSON(document, auto_unbox = TRUE)
  expect_true(gen_check_schema(gen_screenplay_schema())$valid)
  expect_true(gen_validate_screenplay(json, screenplay_source)$valid)
  document$scenes <- rev(document$scenes)
  expect_true(gen_validate_screenplay(document, screenplay_source)$valid)
  expect_identical(vapply(document$scenes, function(s) s$id, character(1)), c("yesterday", "platform"))

  document$scenes[[2]]$elements[[2]]$text <- "Wait for him."
  expect_identical(screenplay_paths(gen_validate_screenplay(document, screenplay_source)), "/scenes/1/elements/1/text")
  expect_true(gen_validate_screenplay(document)$valid)
  document$scenes[[2]]$elements[[2]]$source_ref$end_line <- 99L
  expect_identical(screenplay_paths(gen_validate_screenplay(document, screenplay_source)), "/scenes/1/elements/1/source_ref/end_line")
  document$scenes[[2]]$elements[[2]]$source_ref$end_line <- 1L
  expect_identical(screenplay_paths(gen_validate_screenplay(document)), "/scenes/1/elements/1/source_ref/end_line")
})

test_that("the portable screenplay schema enforces type-specific fields at the JSON boundary", {
  document <- screenplay_fixture()
  document$scenes[[1]]$elements[[1]]$speaker_id <- "lee"
  document$scenes[[1]]$elements[[1]]$delivery <- "off_screen"
  document$scenes[[1]]$elements[[1]]$parenthetical <- "softly"
  document$scenes[[1]]$elements[[1]]$camera <- "close"
  document$scenes[[1]]$elements[[2]]$speaker_id <- NULL
  document$scenes[[1]]$elements[[2]]$origin <- "generated"
  document$scenes[[2]]$elements[[1]]$source_ref <- NULL
  result <- gen_validate_schema(document, gen_screenplay_schema())
  expect_setequal(screenplay_paths(result), c(paste0("/scenes/0/elements/0/", c("speaker_id", "delivery", "parenthetical", "camera")),
    "/scenes/0/elements/1/speaker_id", "/scenes/0/elements/1/source_ref", "/scenes/1/elements/0/source_ref"))

  document <- screenplay_fixture()
  document$format <- "genflow-storyboard"
  document$schema_version <- 2L
  expect_setequal(screenplay_paths(gen_validate_screenplay(document)), c("/format", "/schema_version"))
  expect_identical(gen_validate_screenplay("not json")$errors[[1]]$code, "invalid_json")
  expect_false(gen_validate_screenplay("[]")$valid)
})

test_that("screenplay identity covers the whole work and speakers must be declared", {
  document <- screenplay_fixture()
  document$scenes[[2]]$elements[[1]]$id <- "arrives"
  document$scenes[[1]]$id <- "lee"
  document$scenes[[2]]$elements[[1]]$speaker_id <- "ghost"
  result <- gen_validate_screenplay(document)
  expect_setequal(screenplay_paths(result), c("/scenes/0/id", "/scenes/1/elements/0/id", "/scenes/1/elements/0/speaker_id"))
  expect_setequal(vapply(result$errors, function(e) e$code, character(1)), c("screenplay_duplicate_id", "screenplay_unknown_speaker"))
})

test_that("silent and feature-length stories can use the same document", {
  document <- screenplay_fixture()
  document$characters <- list()
  document$scenes <- lapply(seq_len(100L), function(i) list(id = paste0("scene_", i), heading = gen_parse_json("{}"),
    elements = list(list(id = paste0("beat_", i), type = "action", text = "The lamp flickers.", origin = "generated"))))
  expect_true(gen_validate_screenplay(jsonlite::toJSON(document, auto_unbox = TRUE), "")$valid)
  document$characters <- gen_parse_json("{}")
  expect_identical(screenplay_paths(gen_validate_screenplay(document)), "/characters")
  document$characters <- list()
  document$scenes[[1]]$heading <- gen_parse_json("[]")
  expect_identical(screenplay_paths(gen_validate_screenplay(document)), "/scenes/0/heading")
})

test_that("the offline prompt transports the real schema, editor mode and source line numbers", {
  prompt <- gen_screenplay_prompt(screenplay_source, "preserve", "en")
  pieces <- strsplit(prompt, "\n## Author input\n\n", fixed = TRUE)[[1]]
  contract <- strsplit(pieces[[1]], "\n## Output schema\n\n", fixed = TRUE)[[1]]
  expect_identical(jsonlite::parse_json(contract[[2]], simplifyVector = FALSE), gen_screenplay_schema())
  input <- jsonlite::parse_json(pieces[[2]], simplifyVector = FALSE)
  expect_identical(input$mode, "preserve")
  expect_identical(input$source_lines[[2]], "")
  expect_length(input$source_lines, 5L)
  expect_error(gen_screenplay_prompt("  ", "preserve"), "requires source")
  expect_error(gen_screenplay_prompt(language = "not a tag"), "language tag")
  expect_match(gen_screenplay_prompt(), '"source_lines":[]', fixed = TRUE)
})

test_that("conditional schema rules reject malformed branches and obey JSON Schema applicability", {
  expect_false(gen_check_schema(list(allOf = list()))$valid)
  expect_false(gen_check_schema(list(allOf = list(rule = TRUE)))$valid)
  expect_false(gen_check_schema(list("if" = list(type = "bad")))$valid)
  expect_true(gen_validate_schema(list(), TRUE)$valid)
  expect_false(gen_validate_schema(NULL, FALSE)$valid)
  expect_true(gen_validate_schema("x", list("then" = FALSE))$valid)
  expect_true(gen_validate_schema(5L, list("if" = list(type = "string"), "then" = FALSE))$valid)
  expect_false(gen_validate_schema("x", list("if" = list(type = "string"), "then" = FALSE))$valid)
  expect_false(gen_validate_schema(5L, list(allOf = list(TRUE, FALSE)))$valid)
})

test_that("extraction and editorial review validate provenance and the selected scene", {
  base <- screenplay_fixture()
  expect_true(gen_validate_screenplay_result(base, "extract", source_text = screenplay_source)$valid)
  expect_false(gen_validate_screenplay_result(base, "extract")$valid)
  extract <- base
  extract$scenes[[1]]$elements[[1]]$origin <- "generated"
  extract$scenes[[1]]$elements[[1]]$source_ref <- NULL
  expect_false(gen_validate_screenplay_result(extract, "extract", source_text = screenplay_source)$valid)
  report <- list(format="genflow-screenplay-review", schema_version=1L, screenplay_id=base$id,
    findings=list(list(scene_id="platform", element_id="calls", issue="Why the hurry?", suggestion="Show the doors closing.")))
  expect_true(gen_validate_screenplay_result(report, "analyze", base, "platform")$valid)
  expect_false(gen_validate_screenplay_result(report, "analyze", base, "yesterday")$valid)
  expect_false(gen_validate_screenplay_result(report, "analyze", base, "missing")$valid)
  report$findings[[1]]$element_id <- "remembers"
  expect_false(gen_validate_screenplay_result(report, "analyze", base)$valid)
  report$findings <- list()
  expect_true(gen_validate_screenplay_result(report, "analyze", base)$valid)
  report$screenplay_id <- "other"
  expect_false(gen_validate_screenplay_result(report, "analyze", base)$valid)
  expect_match(gen_screenplay_edit_prompt(base, "analyze"), "continuity", fixed=TRUE)
  prompt_input <- function(source) {
    prompt <- gen_screenplay_edit_prompt(base, "analyze", source_text=source)
    jsonlite::parse_json(strsplit(prompt, "\n\nAuthor input\n\n", fixed=TRUE)[[1]][[2]], simplifyVector=FALSE)
  }
  expect_identical(prompt_input(screenplay_source)$source_text, screenplay_source)
  expect_null(prompt_input(NULL)$source_text)
})

test_that("editorial revisions keep dialogue, IDs, provenance and out-of-scope scenes", {
  base <- screenplay_fixture()
  revised <- base
  revised$scenes[[1]]$elements[[3]] <- list(id="doors", type="action", text="The doors shut.", origin="generated")
  expect_true(gen_validate_screenplay_result(revised, "develop", base, "platform")$valid)
  expect_false(gen_validate_screenplay_result(revised, "develop", base, "yesterday")$valid)
  revised$scenes[[1]]$elements[[2]]$text <- "Another line."
  expect_false(gen_validate_screenplay_result(revised, "develop", base)$valid)
  revised <- base
  revised$scenes[[1]]$elements[[1]]$id <- "renamed"
  expect_false(gen_validate_screenplay_result(revised, "develop", base)$valid)
  revised <- base
  revised$scenes[[1]]$elements[[1]]$source_ref$end_line <- 2L
  expect_false(gen_validate_screenplay_result(revised, "develop", base)$valid)
  expect_true(gen_validate_screenplay_result(revised, "develop", base, source_text=screenplay_source)$valid)
})

test_that("screenplay bindings and canonical output schemas survive workflow transfer", {
  cfg <- list(content_type="screenplay_analyze", source="ai", ai=list(service="openai", model="example",
    content=list(list(asset="base"))), screenplay=list(schema_version=1L))
  body <- list(schema_version=1L, nodes=list(list(id="edit",type="content",config=cfg)))
  bundle <- list(format="genflow-studio-definition",schema_version=1L,root=list(kind="workflow",name="Review",body=body),
    resources=list(),assets=list(list(key="base",kind="json",sha256=strrep("a",64))))
  checked <- gen_validate_structure(bundle, purpose="authoring", check_capabilities=FALSE, require_output=FALSE)
  expect_true(checked$valid, info=toString(checked$errors))
  expect_identical(checked$graph$schemas$edit$asset, gen_screenplay_output_schema("analyze"))
  expect_equal(gen_definition_references(body, "workflow")[[1]]$key,"base")
  cfg$screenplay$action <- "develop"
  expect_false(gen_validate_call("content", cfg, check_capabilities=FALSE)$valid)
})

test_that("changes are applied by stable ID and editing dialogue preserves truthful provenance", {
  base <- screenplay_fixture()
  target <- base$scenes[[1]]$elements[[2]]
  finding <- list(scene_id="platform",element_id=target$id,issue="Unclear",suggestion="Clarify the line")
  review <- list(format="genflow-screenplay-review",schema_version=1L,screenplay_id=base$id,findings=list(finding))
  expect_match(gen_screenplay_edit_prompt(base,"develop",review=review),"Clarify the line",fixed=TRUE)
  changes <- list(screenplay_id=base$id,edits=list(list(op="replace_text",scene_id="platform",element_id=target$id,text="The doors are closing."),
    list(op="insert_element",scene_id="platform",after_id=target$id,element=list(id="bells",type="sound",text="A bell rings."))))
  revised <- gen_apply_screenplay_changes(base,changes,screenplay_source)
  expect_identical(revised$scenes[[2]],base$scenes[[2]])
  expect_equal(revised$scenes[[1]]$elements[[2]]$origin,"adapted")
  expect_equal(revised$scenes[[1]]$elements[[3]]$origin,"generated")
  expect_true(gen_validate_screenplay_result(revised,"develop",base)$valid)
  changes$edits[[2]]$after_id <- "missing"
  expect_error(gen_apply_screenplay_changes(base,changes),class="genflow_validation_error")
  changes$edits <- list()
  expect_identical(gen_apply_screenplay_changes(base,changes),base)
})
