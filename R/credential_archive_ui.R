# Local Shiny manager. Keep the password out of download URLs and bookmarks.
.gen_archive_ui <- function(input, output, session, refresh) {
  info <- reactiveVal(NULL)
  encrypted <- reactiveVal(NULL)
  setBookmarkExclude(c("archive_pass", "archive_repeat", "archive_file"))
  reset <- function() {
    info(NULL)
    encrypted(NULL)
    updateTextInput(session, "archive_pass", value = "")
    updateTextInput(session, "archive_repeat", value = "")
  }
  observeEvent(input$credentials_archive, {
    reset()
    showModal(modalDialog(
      title = "Transfer provider keys",
      radioButtons("archive_mode", NULL, c("Export" = "export", "Import" = "import"), inline = TRUE),
      conditionalPanel("input.archive_mode === 'import'",
        fileInput("archive_file", "Encrypted file", accept = ".gfcred")),
      passwordInput("archive_pass", "Archive password (at least 12 characters)"),
      conditionalPanel("input.archive_mode === 'export'",
        passwordInput("archive_repeat", "Repeat password")),
      conditionalPanel("input.archive_mode === 'import'",
        actionButton("archive_preview", "Preview keys")),
      uiOutput("archive_choices"),
      footer = tagList(actionButton("archive_close", "Close"),
        conditionalPanel("input.archive_mode === 'export'",
          downloadButton("archive_download", "Export .gfcred")),
        conditionalPanel("input.archive_mode === 'import'",
          actionButton("archive_apply", "Import selected", class = "btn-primary")))
    ))
    info(gen_preview_credentials())
  })
  observeEvent(input$archive_close, { reset(); removeModal() })
  observeEvent(input$archive_mode, {
    reset()
    if (identical(input$archive_mode, "export")) info(gen_preview_credentials())
  }, ignoreNULL = TRUE)
  observeEvent(input$archive_file, { if (identical(input$archive_mode, "import")) info(NULL) })
  observeEvent(input$archive_pass, { if (identical(input$archive_mode, "import")) info(NULL) },
    priority = 10)
  observeEvent(input$archive_preview, {
    info(NULL)
    f <- req(input$archive_file)
    tryCatch({
      stopifnot(nrow(f) == 1L, f$size <= 262146L)
      text <- sub("[\r\n]+$", "", rawToChar(readBin(f$datapath, "raw", n = 262147L)))
      preview <- gen_preview_credentials(text, input$archive_pass)
      encrypted(text)
      info(preview)
    }, error = function(e) showNotification("Invalid archive or password.", type = "error"))
  })
  output$archive_choices <- renderUI({
    entries <- req(info())$fields
    if (!length(entries)) return(tags$p("No saved provider keys available."))
    importing <- identical(input$archive_mode, "import")
    options <- vapply(entries, function(x) x$env, character(1))
    names(options) <- vapply(entries, function(x)
      paste(x$provider, x$env, if (importing && x$exists) "(replace)" else ""), character(1))
    tagList(actionLink("archive_all", "Select all"),
      checkboxGroupInput("archive_fields", "Keys to transfer", options),
      if (importing && any(vapply(entries, function(x) x$exists, logical(1))))
        checkboxInput("archive_overwrite", "Replace selected existing keys", FALSE))
  })
  observeEvent(input$archive_all, {
    updateCheckboxGroupInput(session, "archive_fields",
      selected = vapply(req(info())$fields, function(x) x$env, character(1)))
  })
  output$archive_download <- downloadHandler(
    filename = "genflow.gfcred", contentType = "application/octet-stream",
    content = function(file) {
      req(identical(input$archive_mode, "export"))
      if (is.null(input$archive_fields) || nchar(trimws(input$archive_pass)) < 12L ||
          !identical(input$archive_pass, input$archive_repeat)) {
        showNotification("Select keys and confirm a password of at least 12 characters.", type = "error")
        req(FALSE)
      }
      text <- gen_export_credentials(input$archive_fields, input$archive_pass,
        expected_revision = req(info())$revision)
      writeBin(charToRaw(text), file)
      reset()
      removeModal()
    })
  observeEvent(input$archive_apply, {
    req(identical(input$archive_mode, "import"))
    if (is.null(info()) || !length(input$archive_fields))
      return(showNotification("Preview the file and select keys first.", type = "warning"))
    tryCatch({
      gen_import_credentials(input$archive_fields, archive = encrypted(), password = input$archive_pass,
        expected_revision = info()$revision, overwrite = isTRUE(input$archive_overwrite))
      reset()
      removeModal()
      refresh()
      showNotification("Selected credentials imported.", type = "message")
    }, error = function(e) showNotification("Check the selection, replacements and file revision.", type = "error"))
  })
}
