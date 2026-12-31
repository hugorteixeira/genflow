test_that("portable credentials use explicit selections, authenticated encryption and no session fallback", {
  path <- tempfile()
  dest <- tempfile()
  pass <- "phrase de teste 界 789"
  withr::local_envvar(c(ANTHROPIC_API_KEY = "session-only"))
  writeLines(c("OPENAI_API_KEY=old", "OPENAI_API_KEY='dummy_secret#1'",
    "FAL_API_KEY=not-selected", "GITHUB_PAT=other", "OLLAMA_BASE_URL=http://local",
    "REPLICATE_API_TOKEN=", "GROQ_API_KEY=other-key"), path)
  inventory <- gen_preview_credentials(path = path)
  expect_setequal(vapply(inventory$fields, "[[", "", "env"),
    c("FAL_API_KEY", "OPENAI_API_KEY", "GROQ_API_KEY"))
  expect_false(any(grepl("dummy_secret", unlist(inventory))))
  seal <- function() gen_export_credentials(c("OPENAI_API_KEY", "GROQ_API_KEY"), pass, path)
  archive <- seal()
  expect_false(identical(archive, seal()))
  expect_false(grepl("dummy_secret|OPENAI", archive))
  for (bad in c("GITHUB_PAT","OLLAMA_BASE_URL","ANTHROPIC_API_KEY","REPLICATE_API_TOKEN"))
    expect_error(gen_export_credentials(bad, pass, path), class = "genflow_error")
  expect_error(gen_export_credentials("OPENAI_API_KEY", "short", path), class = "genflow_error")
  expect_error(gen_preview_credentials(archive, paste0(pass, "!"), dest), class = "genflow_error")
  for (bad in c("GFCR1.000", paste0(archive, "!"), substring(archive, 2),
    paste0(substr(archive, 1, 88), if (substr(archive, 89, 89) == "A") "B" else "A", substring(archive, 90))))
    expect_error(gen_preview_credentials(bad, pass, dest), class = "genflow_error")
  expect_false(file.exists(dest))
  writeLines(c("# keep", "ABC=unrelated", "GROQ_API_KEY=prior"), dest)
  preview <- gen_preview_credentials(archive, pass, dest)
  expect_length(preview$fields, 2L)
  apply_archive <- function(field, overwrite = FALSE, rev = preview$revision) {
    gen_import_credentials(field, path = dest, archive = archive, password = pass,
      overwrite = overwrite, expected_revision = rev, set_session = FALSE)
  }
  expect_error(apply_archive("GROQ_API_KEY"), class = "genflow_error")
  expect_error(apply_archive("FAL_API_KEY"), class = "genflow_error")
  first <- apply_archive("OPENAI_API_KEY")
  expect_true(file.exists(first$backup_path))
  expect_identical(readLines(dest), c("# keep", "ABC=unrelated", "GROQ_API_KEY=prior",
    'OPENAI_API_KEY="dummy_secret#1"'))
  if (.Platform$OS.type != "windows") expect_equal(as.character(file.mode(dest)), "600")
  expect_error(apply_archive("GROQ_API_KEY", TRUE), class = "genflow_error")
  next_rev <- gen_preview_credentials(archive, pass, dest)$revision
  expect_identical(apply_archive("GROQ_API_KEY", TRUE, next_rev)$updated, "GROQ_API_KEY")
})

test_that("transfer adapter rejects extra paths and exposes only approved metadata", {
  origin <- tempfile()
  dest <- tempfile()
  writeLines("OPENAI_API_KEY=example", origin)
  run <- function(...) gen_credential_transfer(list(...), origin)
  info <- run(action = "list")
  expect_length(info$fields, 1)
  expect_error(run(action = "list", path = origin), class = "genflow_error")
  expect_error(run(action = "anything"), class = "genflow_error")
  password <- "example phrase 123"
  selection <- list("OPENAI_API_KEY")
  out <- run(action = "export", password = password, revision = info$revision, selection = selection)
  check <- gen_credential_transfer(list(action = "preview", password = password,
    archive = out$archive), dest)
  expect_false(check$fields[[1]]$exists)
  expect_equal(gen_credential_transfer(list(action = "import", password = password,
    archive = out$archive, selection = selection, revision = check$revision, overwrite = FALSE),
    dest), list(imported = 1L))
  expect_identical(readLines(origin), readLines(dest))
})

test_that("direct administrator updates are scoped, atomic and opt-in", {
  path <- tempfile()
  writeLines(c("OTHER=untouched", "FAL_API_KEY=old"), path)
  submit <- function(...) gen_credential_transfer(list(...), path, allow_save = TRUE)
  info <- submit(action = "fields")
  fields <- vapply(info$fields, "[[", "", "env")
  expect_true(all(c("FAL_API_KEY", "OPENAI_API_KEY") %in% fields))
  expect_false(any(c("PATH", "OPENAI_BASE_URL", "GITHUB_PAT") %in% fields))
  expect_identical(fields[vapply(info$fields, "[[", FALSE, "exists")], "FAL_API_KEY")
  values <- list(OPENAI_API_KEY = "new", FAL_API_KEY = "replace")
  req <- list(action = "save", values = values, revision = info$revision, overwrite = TRUE)
  expect_error(gen_credential_transfer(req, path), class = "genflow_error")
  for (bad in list(list(PATH = "/tmp"), list(FAL_API_KEY = "a\nb"), list(FAL_API_KEY = ""),
                   list(OPENAI_BASE_URL = "https://example.test"), list(FAL_API_KEY = list("a")))) {
    expect_error(submit(action = "save", values = c(list(GROQ_API_KEY = "not-saved"), bad),
      revision = info$revision, overwrite = TRUE), class = "genflow_error")
  }
  expect_error(submit(action = "save", values = values, revision = info$revision, overwrite = FALSE),
    class = "genflow_error")
  expect_identical(readLines(path), c("OTHER=untouched", "FAL_API_KEY=old"))
  expect_identical(do.call(submit, req), list(saved = 2L))
  expect_identical(readLines(path), c("OTHER=untouched", "FAL_API_KEY=replace", "OPENAI_API_KEY=new"))
  expect_error(do.call(submit, req), class = "genflow_error")
})

test_that("Shiny can preview and selectively apply encrypted fields", {
  dst <- tempfile()
  src <- tempfile()
  pw <- "synthetic-test-only"
  withr::local_options(list(genflow.renviron_path = dst))
  withr::local_envvar(c(FAL_API_KEY = NA))
  writeLines("FAL_API_KEY=from-source", src)
  f <- tempfile()
  writeBin(charToRaw(gen_export_credentials("FAL_API_KEY", pw, src)), f)
  shiny::testServer(function(input, output, session) {
    applied <- shiny::reactiveVal(FALSE)
    .gen_archive_ui(input, output, session, function() applied(TRUE))
  }, {
    session$setInputs(credentials_archive = 1L)
    session$setInputs(archive_mode = "import")
    session$setInputs(archive_file = data.frame(size=file.size(f),datapath=f), archive_pass = pw)
    session$setInputs(archive_preview = 1L)
    session$setInputs(archive_fields = "FAL_API_KEY", archive_apply = 1L)
    expect_true(applied())
    expect_equal(readLines(dst), "FAL_API_KEY=from-source")
  })
})
