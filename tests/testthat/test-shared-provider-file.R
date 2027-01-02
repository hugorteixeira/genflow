test_that("shared stores preserve the service group and reject concurrent edits", {
  skip_on_os("windows")
  dir <- withr::local_tempdir()
  Sys.chmod(dir, "2770", use_umask = FALSE)
  skip_if_not(as.character(file.info(dir)$mode) == "2770")
  path <- file.path(dir, "providers.Renviron")
  file.create(path)
  Sys.chmod(path, "0640", use_umask = FALSE)
  withr::local_envvar(GENFLOW_SHARED_CREDENTIALS_FILE = path)
  read_state <- function() gen_credential_transfer(list(action = "fields"), path, allow_save = TRUE)
  old <- read_state()$revision
  first <- gen_save_credentials(list(OPENAI_API_KEY = "first"), path,
    expected_revision = old, set_session = FALSE)
  expect_identical(as.character(file.info(path)$mode), "640")
  expect_identical(as.character(file.info(first$backup_path)$mode), "600")
  expect_identical(file.info(dir)$gid, file.info(path)$gid)
  replace <- list(action = "save", revision = read_state()$revision, overwrite = TRUE,
    values = list(OPENAI_API_KEY = "second", GROQ_API_KEY = "third"))
  expect_equal(gen_credential_transfer(replace, path, allow_save = TRUE)$saved, 2)
  expect_identical(as.character(file.info(path)$mode), "640")
  err <- tryCatch(gen_save_credentials(list(OPENAI_API_KEY = "wrong"), path,
    expected_revision = replace$revision, set_session = FALSE), error = identity)
  expect_identical(gen_diagnostic(err)$code, "credential_archive_conflict")
  expect_true("OPENAI_API_KEY=second" %in% readLines(path))
  gen_save_credentials(list(OPENAI_API_KEY = ""), path, set_session = FALSE)
  expect_true("GROQ_API_KEY=third" %in% readLines(path))
  expect_identical(as.character(file.info(path)$mode), "640")
  other <- file.path(dir, "personal")
  gen_save_credentials(list(OPENAI_API_KEY = "personal"), other, set_session = FALSE)
  expect_identical(as.character(file.info(other)$mode), "600")
  Sys.chmod(dir,"0700",use_umask = FALSE)
  before <- readLines(path)
  expect_error(gen_save_credentials(list(OPENAI_API_KEY = "wrong"), path, set_session = FALSE))
  expect_identical(readLines(path), before)
})

test_that("catalog refresh identifies missing provider keys before making requests", {
  directory <- withr::local_tempdir()
  withr::local_envvar(c(OPENAI_API_KEY = "", GROQ_API_KEY = "",
    GOOGLE_API_KEY = "", GEMINI_API_KEY = "", CLAUDE_API_KEY = "", ANTHROPIC_API_KEY = ""))
  local_mocked_bindings(.genflow_list_custom_provider_configs = function() list(), .package = "genflow")
  called <- FALSE
  local_mocked_bindings(GET = function(...) { called <<- TRUE; stop("unexpected request") }, .package = "httr")
  for (service in c("openai","anthropic","gemini","groq")) {
    target <- file.path(directory,paste0(service,".csv"))
    writeLines("unchanged",target)
    error <- tryCatch(suppressMessages(gen_update_models(service, directory,
      verbose=FALSE, fail_on_error=TRUE)), error = identity)
    d <- gen_diagnostic(error)
    expect_identical(d$code,"missing_credential",info=service)
    expect_identical(d$stage,"management")
    expect_identical(d$outcome,"not_started")
    expect_match(d$message, "API_KEY")
    expect_identical(readLines(target),"unchanged")
  }
  expect_false(called)
})
