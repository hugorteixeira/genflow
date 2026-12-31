.text_tools_contains_function <- function(value) {
  if (is.function(value)) {
    return(TRUE)
  }
  if (!is.list(value) || !length(value)) {
    return(FALSE)
  }
  any(vapply(value, .text_tools_contains_function, logical(1)))
}

.text_normalize_tools_payload <- function(value, argument = "`my_tools`") {
  if (is.function(value)) {
    value <- tryCatch(
      value(),
      error = function(e) {
        stop(
          argument,
          " failed while building tool definitions: ",
          conditionMessage(e),
          call. = FALSE
        )
      }
    )
  }
  if (is.character(value) && length(value) == 1L) {
    value <- tryCatch(
      jsonlite::fromJSON(value, simplifyVector = FALSE),
      error = function(e) {
        stop(
          argument,
          " must return a list or valid JSON tool definitions: ",
          conditionMessage(e),
          call. = FALSE
        )
      }
    )
  }
  if (is.null(value)) {
    return(NULL)
  }
  if (!is.list(value)) {
    stop(argument, " must contain tool definitions as a list or valid JSON.", call. = FALSE)
  }
  if (.text_tools_contains_function(value)) {
    stop(
      argument,
      " contains an R function. Tool payloads must contain serializable schema data only.",
      call. = FALSE
    )
  }
  value
}

.text_retry_sleep <- function(seconds) {
  Sys.sleep(seconds)
}

.text_is_hf_loading <- function(value) {
  is.character(value) &&
    length(value) == 1L &&
    startsWith(value, "HF_MODEL_LOADING:")
}

.HF_TEXT_DEFAULT_MODEL <- "mistralai/Mixtral-8x7B-Instruct-v0.1"

#' Internal: OpenAI chat completions call
#'
#' Calls the OpenAI Chat Completions API and returns either the textual
#' response, a tool/function-call result, or an error sentinel string.
#'
#' @param prompt Character; user prompt to send.
#' @param model Character; model identifier (defaults to `"gpt-5-mini"`).
#' @param temp_v Numeric; sampling temperature.
#' @param add_img Optional character; path to an image file to include (multimodal models).
#' @param tools Logical; whether to enable tool/function calling support.
#' @param my_tools Function; your function with tools definitions.
#' @param timeout_secs Numeric; total request timeout in seconds.
#' @return Character or object; text content, tool-call result, or an error sentinel string.
#' @keywords internal
#' @noRd
.gen_txt_openai <- function(prompt,
                            model,
                            temp_v,
                            reasoning,
                            add_img,
                            tools = FALSE,
                            my_tools = NULL,
                            plugins = NULL,
                            timeout_secs = 80,
                            max_output_tokens = NULL,
                              model_options = list()) {
  record <- .openai_record(model)
  use_responses <- !is.null(reasoning) || identical(record$endpoint, "responses")
  api_url <- if (use_responses) {
    "https://api.openai.com/v1/responses"
  } else {
    "https://api.openai.com/v1/chat/completions"
  }
  if (is.null(model)) {
    model <- "gpt-5-mini"
  }
  api_key <- Sys.getenv("OPENAI_API_KEY")
  if (is.null(api_key) || api_key == "") {
    .gen_stop("missing_credential", params=list(credential="OPENAI_API_KEY"),stage="preflight")
  }
  header_args <- list(
    Authorization = paste("Bearer", api_key),
    "Content-Type" = "application/json"
  )
  if (!is.null(reasoning)) {
    beta_header <- Sys.getenv("OPENAI_BETA_HEADER", "")
    if (!nzchar(beta_header)) {
      beta_header <- "reasoning=1"
    }
    header_args[["OpenAI-Beta"]] <- beta_header
  }
  headers <- do.call(httr::add_headers, header_args)
  # Build the user message, including an inline image when requested.
  initial_message <- list(role = "user", content = .gen_text_user_content(prompt, add_img))
  # Build the endpoint-specific request body.
  if (grepl("^o", model)) {
    temp_v <- 1
  }
  tools_payload <- if (isTRUE(tools)) {
    .text_normalize_tools_payload(my_tools)
  } else {
    NULL
  }
  if (use_responses) {
    input_payload <- list(list(role="user", content=c(
      list(list(type="input_text", text=prompt)), .gen_text_image_parts(add_img, "responses"))))
    body <- list(
      model = model,
      input = input_payload,
      temperature = temp_v
    )
    if (!is.null(reasoning)) body$reasoning <- list(effort = reasoning)
    if (isTRUE(tools)) {
      warning("OpenAI reasoning via the responses endpoint currently ignores `tools`.")
    }
  } else {
    body <- list(
      model = model,
      messages = list(initial_message)
    )
    if (isTRUE(tools)) {
      if (is.null(tools_payload)) {
        stop("`tools = TRUE` requires tool definitions in `my_tools`.", call. = FALSE)
      }
      body$tools <- tools_payload
      body$tool_choice <- "auto"
      body$temperature <- temp_v
    } else if (!grepl("search", model)) {
      body$temperature <- temp_v
    }
    if (!is.null(reasoning)) {
      body$reasoning <- list(effort = reasoning)
    }
  }


  # --- API call with httr::timeout() and tryCatch ---
  if (!.genflow_openai_sampling(model, reasoning)) body$temperature <- NULL
  if (!is.null(max_output_tokens)) {
    body[[if (use_responses) "max_output_tokens" else "max_completion_tokens"]] <- max_output_tokens
  }

  body <- .gen_model_payload(body, model_options)

  response <- tryCatch(
    {
      httr::POST(
        url = api_url,
        headers,
        body = toJSON(body, auto_unbox = TRUE, null = "null"),
        encode = "json",
        config = httr::timeout(timeout_secs)
      )
    },
    error = function(e) {
      err_msg <- conditionMessage(e)
      if (grepl("Timeout was reached|Operation timed out", err_msg, ignore.case = TRUE)) {
        warning(paste("HTTR timeout in .gen_txt_openai after", timeout_secs, "seconds:", err_msg))
        return(paste0("TIMEOUT_ERRORR_HTTR: API call exceeded ", timeout_secs, " seconds."))
      } else {
        warning(paste("HTTR error in .gen_txt_openai:", err_msg))
        return(paste0("HTTR_ERRORR: ", err_msg))
      }
    }
  )
  # --------------------------------------------------

  # Check whether 'response' is an error string
  if (is.character(response) && (startsWith(response, "TIMEOUT_ERRORR_HTTR:") || startsWith(response, "HTTR_ERRORR:"))) {
    return(response)
  }

  # --- Response processing (if no httr error) ---
  if (httr::http_status(response)$category != "Success") {
    return(.genflow_provider_failure(.gen_provider_http_error(httr::status_code(response),.gen_provider_body(response))))
  }

  result <- .gen_provider_json(response)
  if (use_responses) .genflow_responses_result(result) else .genflow_chat_result(result)
}
#' Internal: OpenRouter chat completions call
#'
#' Calls the OpenRouter-compatible Chat Completions API and returns either
#' the textual response, a tool-call result, or an error sentinel string.
#'
#' @param prompt Character; user prompt to send.
#' @param model Character; model identifier (defaults to a Mistral instruct model).
#' @param temp_v Numeric; sampling temperature.
#' @param add_img Optional character; path to an image file to include (multimodal models).
#' @param tools Logical; whether to enable tool/function calling support.
#' @param my_tools Function; your function with tools definitions.
#' @param timeout_secs Numeric; total request timeout in seconds.
#' @return Character or object; text content, tool-call result, or an error sentinel string.
#' @keywords internal
#' @noRd
.gen_txt_openrouter <- function(prompt,
                                model,
                                temp_v,
                                reasoning,
                                add_img,
                                tools = FALSE,
                                my_tools = NULL,
                                plugins = NULL,
                                timeout_secs = 80,
                              model_options = list(),attachments=list()) {
  # ... (initial code: default model, API key, URL, headers, initial_message, body) ...
  if (is.null(model)) {
    model <- "mistralai/mistral-7b-instruct"
  }
  api_key_openrouter <- Sys.getenv("OPENROUTER_API_KEY")
  if (is.null(api_key_openrouter) || api_key_openrouter == "") {
    .gen_stop("missing_credential", params=list(credential="OPENROUTER_API_KEY"),stage="preflight")
  }
  api_url <- "https://openrouter.ai/api/v1/chat/completions"
  your_app_url <- Sys.getenv("YOUR_APP_URL", "Voting_LLMs")
  your_app_name <- Sys.getenv("YOUR_APP_NAME", "Voting_LLMs")
  headers <- add_headers("Content-Type" = "application/json", "Authorization" = paste("Bearer", api_key_openrouter), "HTTP-Referer" = your_app_url, "X-Title" = your_app_name)
  # Build the user message, including an inline image when requested.
  initial_message <- list(role = "user", content = .gen_text_user_content(prompt, add_img))
  if(length(attachments)) initial_message$content <- c(list(list(type="text",text=prompt)),.gen_text_image_parts(add_img),attachments)
  # Build the request body and optional tool definitions.
  body <- list(
    model = model,
    messages = list(initial_message),
    temperature = temp_v
  )
  if (tools) {
    tools_payload <- NULL
    if (is.function(my_tools)) {
      tools_payload <- tryCatch(my_tools(), error = function(e) {
        warning("Error while building tools for OpenRouter: ", conditionMessage(e))
        NULL
      })
    } else if (!is.null(my_tools)) {
      tools_payload <- my_tools
    }
    if (!is.null(tools_payload)) {
      body$tools <- tools_payload
      body$tool_choice <- "auto"
    }
  }
  if (!is.null(plugins)) {
    body$plugins <- plugins
  }
  if (!is.null(reasoning)) {
    body$reasoning <- list(effort = reasoning)
  }


  # --- API call with httr::timeout() and tryCatch ---
  body <- .gen_model_payload(body, model_options)

  if(length(attachments)) {
    body$provider$require_parameters <- TRUE
    if(any(vapply(attachments,function(x) x$type=="file",logical(1)))) {
      body$plugins <- c(Filter(function(p) !identical(p$id,"file-parser"),body$plugins),list(list(id="file-parser",pdf=list(engine="native"))))
    }
  }
  response <- tryCatch(
    {
      httr::POST(
        url = api_url,
        headers,
        body = toJSON(body, auto_unbox = TRUE, null = "null"),
        encode = "json",
        config = httr::timeout(timeout_secs)
      )
    },
    error = function(e) {
      err_msg <- conditionMessage(e)
      if (grepl("Timeout was reached|Operation timed out", err_msg, ignore.case = TRUE)) {
        warning(paste("HTTR timeout in .gen_txt_openrouter after", timeout_secs, "seconds:", err_msg))
        return(paste0("TIMEOUT_ERRORR_HTTR: API call exceeded ", timeout_secs, " seconds."))
      } else {
        warning(paste("HTTR error in .gen_txt_openrouter:", err_msg))
        return(paste0("HTTR_ERRORR: ", err_msg))
      }
    }
  )
  # --------------------------------------------------

  # Check whether 'response' is an error string
  if (is.character(response) && (startsWith(response, "TIMEOUT_ERRORR_HTTR:") || startsWith(response, "HTTR_ERRORR:"))) {
    return(response)
  }

  # --- Response processing (if no httr error) ---
  # ... (check http_status, content, result$choices, tool_calls, content_filter) ...
  if (httr::http_status(response)$category != "Success") {
    return(.genflow_provider_failure(.gen_provider_http_error(httr::status_code(response),.gen_provider_body(response))))
  }
  result <- .gen_provider_json(response)
  .genflow_chat_result(result)
}

#' @keywords internal
#' @noRd
.groq_base_url <- function() .genflow_compat_base_url("groq")

#' @keywords internal
#' @noRd
.groq_api_key <- function() .genflow_compat_key("groq")

#' @keywords internal
#' @noRd
.groq_resolve_model <- function(model, timeout_secs = 10) .genflow_compat_model("groq", model, timeout_secs)

#' Internal: Groq OpenAI-compatible chat call
#'
#' Calls Groq's OpenAI-compatible chat endpoint and returns textual content,
#' tool-call payload, or an error sentinel string.
#'
#' @keywords internal
#' @noRd
.gen_txt_groq <- function(prompt, model, temp_v, reasoning, add_img,
                                 tools = FALSE, my_tools = NULL, plugins = NULL, timeout_secs = 80, model_options = list()) {
  .genflow_compat_text("groq", prompt, model, temp_v, reasoning, add_img, tools, my_tools, plugins, timeout_secs, model_options)
}

#' @keywords internal
#' @noRd
.cerebras_base_url <- function() .genflow_compat_base_url("cerebras")

#' @keywords internal
#' @noRd
.cerebras_api_key <- function() .genflow_compat_key("cerebras")

#' @keywords internal
#' @noRd
.cerebras_resolve_model <- function(model, timeout_secs = 10) .genflow_compat_model("cerebras", model, timeout_secs)

#' Internal: Cerebras OpenAI-compatible chat call
#'
#' Calls Cerebras' OpenAI-compatible chat endpoint and returns textual content,
#' tool-call payload, or an error sentinel string.
#'
#' @keywords internal
#' @noRd
.gen_txt_cerebras <- function(prompt, model, temp_v, reasoning, add_img,
                                 tools = FALSE, my_tools = NULL, plugins = NULL, timeout_secs = 80, model_options = list()) {
  .genflow_compat_text("cerebras", prompt, model, temp_v, reasoning, add_img, tools, my_tools, plugins, timeout_secs, model_options)
}

#' @keywords internal
#' @noRd
.together_base_url <- function() .genflow_compat_base_url("together")

#' @keywords internal
#' @noRd
.together_api_key <- function() .genflow_compat_key("together")

#' @keywords internal
#' @noRd
.together_resolve_model <- function(model, timeout_secs = 10) .genflow_compat_model("together", model, timeout_secs)

#' Internal: Together OpenAI-compatible chat call
#'
#' Calls Together's OpenAI-compatible chat endpoint and returns textual content,
#' tool-call payload, or an error sentinel string.
#'
#' @keywords internal
#' @noRd
.gen_txt_together <- function(prompt, model, temp_v, reasoning, add_img,
                                 tools = FALSE, my_tools = NULL, plugins = NULL, timeout_secs = 80, model_options = list()) {
  .genflow_compat_text("together", prompt, model, temp_v, reasoning, add_img, tools, my_tools, plugins, timeout_secs, model_options)
}

#' @keywords internal
#' @noRd
.sambanova_base_url <- function() .genflow_compat_base_url("sambanova")

#' @keywords internal
#' @noRd
.sambanova_api_key <- function() .genflow_compat_key("sambanova")

#' @keywords internal
#' @noRd
.sambanova_resolve_model <- function(model, timeout_secs = 10) .genflow_compat_model("sambanova", model, timeout_secs)

#' Internal: SambaNova OpenAI-compatible chat call
#'
#' Calls SambaNova's OpenAI-compatible chat endpoint and returns textual content,
#' tool-call payload, or an error sentinel string.
#'
#' @keywords internal
#' @noRd
.gen_txt_sambanova <- function(prompt, model, temp_v, reasoning, add_img,
                                 tools = FALSE, my_tools = NULL, plugins = NULL, timeout_secs = 80, model_options = list()) {
  .genflow_compat_text("sambanova", prompt, model, temp_v, reasoning, add_img, tools, my_tools, plugins, timeout_secs, model_options)
}

#' @keywords internal
#' @noRd
.openai_compat_resolve_model <- function(model,
                                         timeout_secs = 10,
                                         model_env_vars = character(),
                                         api_key = "",
                                         default_model = "local-model",
                                         base_url,
                                         base_urls = NULL,
                                         model_paths = c("/v1/models", "/models"),
                                         auth_header = "Authorization",
                                         auth_prefix = "Bearer",
                                         extra_headers = NULL,
                                         api_key_required = TRUE,
                                         discover_model = TRUE) {
  model_chr <- as.character(model %||% "")[1]
  model_chr <- trimws(model_chr)
  if (nzchar(model_chr) && !identical(model_chr, "gpt-5-mini")) {
    return(model_chr)
  }

  for (env_var in model_env_vars) {
    if (!nzchar(env_var)) {
      next
    }
    model_env <- trimws(Sys.getenv(env_var, ""))
    if (nzchar(model_env)) {
      return(model_env)
    }
  }

  if (isTRUE(api_key_required) && !nzchar(api_key)) {
    return(default_model)
  }

  if (!isTRUE(discover_model)) {
    return(default_model)
  }

  discovery_timeout <- if (is.numeric(timeout_secs) && length(timeout_secs) == 1 && !is.na(timeout_secs) && timeout_secs > 0) {
    min(timeout_secs, 10)
  } else {
    10
  }

  header_args <- list("Content-Type" = "application/json")
  if (!is.null(extra_headers) && length(extra_headers) > 0) {
    header_args <- c(header_args, extra_headers)
  }
  if (nzchar(auth_header) && nzchar(api_key)) {
    auth_value <- if (nzchar(auth_prefix)) paste(auth_prefix, api_key) else api_key
    header_args[[auth_header]] <- auth_value
  }
  headers <- do.call(httr::add_headers, header_args)

  base_url_candidates <- c(base_url, base_urls %||% character())
  base_url_candidates <- as.character(base_url_candidates)
  base_url_candidates <- trimws(base_url_candidates)
  base_url_candidates <- sub("/+$", "", base_url_candidates)
  base_url_candidates <- base_url_candidates[nzchar(base_url_candidates)]
  if (!length(base_url_candidates)) {
    return(default_model)
  }
  base_url_candidates <- unique(base_url_candidates)

  model_paths <- unique(as.character(model_paths))
  discovered_model <- ""
  for (base_candidate in base_url_candidates) {
    for (model_path in model_paths) {
      if (!nzchar(model_path)) {
        next
      }
      model_url <- if (grepl("^https?://", model_path, ignore.case = TRUE)) {
        model_path
      } else {
        paste0(base_candidate, model_path)
      }

      candidate <- tryCatch(
        {
          models_response <- httr::GET(
            url = model_url,
            headers,
            httr::timeout(discovery_timeout)
          )
          if (httr::status_code(models_response) != 200) {
            stop(
              "OpenAI-compatible model discovery returned HTTP ",
              httr::status_code(models_response),
              call. = FALSE
            )
          }

          models_content <- httr::content(models_response, as = "parsed", type = "application/json", encoding = "UTF-8")
          models <- models_content$data %||% models_content$models %||% models_content$result
          model_values <- character()
          if (is.data.frame(models) && nrow(models) > 0) {
            model_values <- as.character(models$id %||% models$model %||% models$name %||% "")
          } else if (is.list(models) && length(models) > 0) {
            model_values <- vapply(models, function(entry) {
              if (!is.list(entry)) {
                return("")
              }
              as.character(entry$id %||% entry$model %||% entry$name %||% "")
            }, character(1), USE.NAMES = FALSE)
          }
          model_values <- unique(trimws(model_values[!is.na(model_values) & nzchar(model_values)]))
          if (length(model_values) == 0) {
            ""
          } else {
            model_values[[1]]
          }
        },
        error = function(e) ""
      )

      if (nzchar(candidate)) {
        discovered_model <- candidate
        break
      }
    }
    if (nzchar(discovered_model)) {
      break
    }
  }

  if (nzchar(discovered_model)) discovered_model else default_model
}

#' @keywords internal
#' @noRd
.gen_txt_openai_compatible <- function(provider_label,
                                       prompt,
                                       model,
                                       temp_v,
                                       reasoning,
                                       add_img,
                                       tools = FALSE,
                                       my_tools = NULL,
                                       plugins = NULL,
                                       timeout_secs = 80,
                                       base_url,
                                       api_key,
                                       chat_path = "/v1/chat/completions",
                                       auth_header = "Authorization",
                                       auth_prefix = "Bearer",
                                       extra_headers = NULL,
                                       max_tokens = NULL,
                                       api_key_required = TRUE,
                                       warn_ignored_reasoning = TRUE,
                                       warn_ignored_plugins = TRUE,
                                       reasoning_field = NULL,
                                       plugins_field = NULL,
                                       model_options = list()) {
  if (isTRUE(api_key_required) && !nzchar(api_key)) {
    .gen_stop("missing_credential",params=list(credential=provider_label),stage="preflight")
  }

  if (!is.null(reasoning) && is.null(reasoning_field) && isTRUE(warn_ignored_reasoning)) {
    warning("`reasoning` is currently ignored for service = '", tolower(provider_label), "'.")
  }
  if (!is.null(plugins) && is.null(plugins_field) && isTRUE(warn_ignored_plugins)) {
    warning("`plugins` is currently ignored for service = '", tolower(provider_label), "'.")
  }

  api_url <- if (grepl("^https?://", chat_path, ignore.case = TRUE)) {
    chat_path
  } else {
    paste0(base_url, chat_path)
  }

  initial_message <- list(role = "user", content = .gen_text_user_content(prompt, add_img))

  body <- list(
    model = model,
    messages = list(initial_message),
    temperature = temp_v
  )
  if (!is.null(max_tokens) && length(max_tokens) == 1 && is.finite(suppressWarnings(as.numeric(max_tokens)))) {
    body$max_tokens <- as.integer(max_tokens)
  }
  if (!is.null(reasoning) && !is.null(reasoning_field) && nzchar(reasoning_field)) {
    body[[reasoning_field]] <- reasoning
  }
  if (!is.null(plugins) && !is.null(plugins_field) && nzchar(plugins_field)) {
    body[[plugins_field]] <- plugins
  }
  if (isTRUE(tools)) {
    tools_payload <- NULL
    if (is.function(my_tools)) {
      tools_payload <- tryCatch(my_tools(), error = function(e) {
        warning("Error while building tools for ", provider_label, ": ", conditionMessage(e))
        NULL
      })
    } else if (!is.null(my_tools)) {
      tools_payload <- my_tools
    }
    if (!is.null(tools_payload)) {
      body$tools <- tools_payload
      body$tool_choice <- "auto"
    }
  }

  header_args <- list("Content-Type" = "application/json")
  if (!is.null(extra_headers) && length(extra_headers) > 0) {
    header_args <- c(header_args, extra_headers)
  }
  if (nzchar(auth_header) && nzchar(api_key)) {
    auth_value <- if (nzchar(auth_prefix)) paste(auth_prefix, api_key) else api_key
    header_args[[auth_header]] <- auth_value
  }
  headers <- do.call(httr::add_headers, header_args)

  body <- .gen_model_payload(body, model_options)

  response <- tryCatch(
    {
      httr::POST(
        url = api_url,
        headers,
        body = toJSON(body, auto_unbox = TRUE, null = "null"),
        encode = "json",
        config = httr::timeout(timeout_secs)
      )
    },
    error = function(e) {
      err_msg <- conditionMessage(e)
      if (grepl("Timeout was reached|Operation timed out", err_msg, ignore.case = TRUE)) {
        warning(paste("HTTR timeout in", paste0(".gen_txt_", tolower(provider_label)), "after", timeout_secs, "seconds:", err_msg))
        return(paste0("TIMEOUT_ERRORR_HTTR: API call exceeded ", timeout_secs, " seconds."))
      }
      warning(paste("HTTR error in", paste0(".gen_txt_", tolower(provider_label)), ":", err_msg))
      paste0("HTTR_ERRORR: ", err_msg)
    }
  )

  if (is.character(response) && (startsWith(response, "TIMEOUT_ERRORR_HTTR:") || startsWith(response, "HTTR_ERRORR:"))) {
    return(response)
  }

  if (httr::http_status(response)$category != "Success") {
    return(.genflow_provider_failure(.gen_provider_http_error(httr::status_code(response),.gen_provider_body(response))))
  }

  result <- .gen_provider_json(response)

  .genflow_chat_result(result)
}

#' @keywords internal
#' @noRd
.custom_openai_provider_resolve_model <- function(provider_cfg, model, timeout_secs = 10) {
  model_env_vars <- character()
  if (nzchar(as.character(provider_cfg$model_env %||% "")[1])) {
    model_env_vars <- as.character(provider_cfg$model_env)[1]
  }
  api_key <- ""
  api_key_env <- as.character(provider_cfg$api_key_env %||% "")[1]
  if (nzchar(api_key_env)) {
    api_key <- trimws(Sys.getenv(api_key_env, ""))
  }
  base_urls <- as.character(provider_cfg$base_urls %||% character())
  base_url <- if (length(base_urls)) base_urls[[1]] else ""
  .openai_compat_resolve_model(
    model = model,
    timeout_secs = timeout_secs,
    model_env_vars = model_env_vars,
    api_key = api_key,
    default_model = as.character(provider_cfg$default_model %||% "local-model")[1],
    base_url = base_url,
    base_urls = base_urls,
    model_paths = provider_cfg$model_paths %||% c("/v1/models", "/models"),
    auth_header = as.character(provider_cfg$auth_header %||% "Authorization")[1],
    auth_prefix = as.character(provider_cfg$auth_prefix %||% "Bearer")[1],
    extra_headers = provider_cfg$extra_headers %||% list(),
    api_key_required = isTRUE(provider_cfg$api_key_required),
    discover_model = FALSE
  )
}

#' @keywords internal
#' @noRd
.gen_txt_custom_openai_provider <- function(provider_cfg,
                                            prompt,
                                            model,
                                            temp_v,
                                            reasoning,
                                            add_img,
                                            tools = FALSE,
                                            my_tools = NULL,
                                            plugins = NULL,
                                            timeout_secs = 80,
                                            model_options = list()) {
  provider_id <- as.character(provider_cfg$id %||% "")[1]
  provider_label <- as.character(provider_cfg$label %||% provider_id %||% "Custom")[1]

  api_key <- ""
  api_key_env <- as.character(provider_cfg$api_key_env %||% "")[1]
  if (nzchar(api_key_env)) {
    api_key <- trimws(Sys.getenv(api_key_env, ""))
  }

  supports_tools <- isTRUE(provider_cfg$supports_tools)
  supports_vision <- isTRUE(provider_cfg$supports_vision)
  supports_reasoning <- isTRUE(provider_cfg$supports_reasoning)
  supports_plugins <- isTRUE(provider_cfg$supports_plugins)

  reasoning_field <- as.character(provider_cfg$reasoning_field %||% "")[1]
  plugins_field <- as.character(provider_cfg$plugins_field %||% "")[1]
  if (!nzchar(reasoning_field)) {
    reasoning_field <- NULL
  }
  if (!nzchar(plugins_field)) {
    plugins_field <- NULL
  }

  if (!supports_vision && !is.null(add_img)) {
    .gen_stop("image_not_supported", path="/args/add_img", stage="preflight")
  }
  if (!supports_tools && (isTRUE(tools) || !is.null(my_tools))) {
    warning("`tools` is not supported for service = '", provider_id, "'. Ignoring tools.")
    tools <- FALSE
    my_tools <- NULL
  }
  if (!supports_reasoning && !is.null(reasoning)) {
    warning("`reasoning` is not supported for service = '", provider_id, "'. Ignoring reasoning.")
    reasoning <- NULL
  }
  if (!supports_plugins && !is.null(plugins)) {
    warning("`plugins` is not supported for service = '", provider_id, "'. Ignoring plugins.")
    plugins <- NULL
  }

  model <- .custom_openai_provider_resolve_model(provider_cfg, model, timeout_secs = timeout_secs)

  base_urls <- as.character(provider_cfg$base_urls %||% character())
  if (!length(base_urls)) {
    return("API_ERRORR: Custom provider has no base URL configured.")
  }
  chat_paths <- as.character(provider_cfg$chat_paths %||% c("/v1/chat/completions"))
  chat_paths <- chat_paths[nzchar(chat_paths)]
  if (!length(chat_paths)) {
    chat_paths <- c("/v1/chat/completions")
  }

  last_error <- paste0("API_ERRORR: Unable to get a valid response from custom provider '", provider_id, "'.")
  for (base_url in base_urls) {
    for (chat_path in chat_paths) {
      response <- .gen_txt_openai_compatible(
        provider_label = provider_label,
        prompt = prompt,
        model = model,
        temp_v = temp_v,
        reasoning = reasoning,
        add_img = add_img,
        tools = tools,
        my_tools = my_tools,
        plugins = plugins,
        timeout_secs = timeout_secs,
        base_url = base_url,
        api_key = api_key,
        chat_path = chat_path,
        auth_header = as.character(provider_cfg$auth_header %||% "Authorization")[1],
        auth_prefix = as.character(provider_cfg$auth_prefix %||% "Bearer")[1],
        extra_headers = provider_cfg$extra_headers %||% list(),
        max_tokens = provider_cfg$max_tokens %||% NULL,
        api_key_required = isTRUE(provider_cfg$api_key_required),
        warn_ignored_reasoning = !supports_reasoning,
        warn_ignored_plugins = !supports_plugins,
        reasoning_field = reasoning_field,
        plugins_field = plugins_field,
        model_options = model_options
      )

      if (.genflow_try_next_route(response)) {
        last_error <- response
        next
      }
      return(response)
    }
  }

  last_error
}

#' @keywords internal
#' @noRd
.nebius_base_url <- function() .genflow_compat_base_url("nebius")

#' @keywords internal
#' @noRd
.nebius_api_key <- function() .genflow_compat_key("nebius")

#' @keywords internal
#' @noRd
.nebius_resolve_model <- function(model, timeout_secs = 10) .genflow_compat_model("nebius", model, timeout_secs)

#' @keywords internal
#' @noRd
.gen_txt_nebius <- function(prompt, model, temp_v, reasoning, add_img,
                                 tools = FALSE, my_tools = NULL, plugins = NULL, timeout_secs = 80, model_options = list()) {
  .genflow_compat_text("nebius", prompt, model, temp_v, reasoning, add_img, tools, my_tools, plugins, timeout_secs, model_options)
}

#' @keywords internal
#' @noRd
.deepseek_base_url <- function() .genflow_compat_base_url("deepseek")

#' @keywords internal
#' @noRd
.deepseek_api_key <- function() .genflow_compat_key("deepseek")

#' @keywords internal
#' @noRd
.deepseek_resolve_model <- function(model, timeout_secs = 10) .genflow_compat_model("deepseek", model, timeout_secs)

#' @keywords internal
#' @noRd
.gen_txt_deepseek <- function(prompt, model, temp_v, reasoning, add_img,
                                 tools = FALSE, my_tools = NULL, plugins = NULL, timeout_secs = 80, model_options = list()) {
  .genflow_compat_text("deepseek", prompt, model, temp_v, reasoning, add_img, tools, my_tools, plugins, timeout_secs, model_options)
}

#' @keywords internal
#' @noRd
.perplexity_base_url <- function() .genflow_compat_base_url("perplexity")

#' @keywords internal
#' @noRd
.perplexity_api_key <- function() .genflow_compat_key("perplexity")

#' @keywords internal
#' @noRd
.perplexity_resolve_model <- function(model, timeout_secs = 10) .genflow_compat_model("perplexity", model, timeout_secs)

#' @keywords internal
#' @noRd
.gen_txt_perplexity <- function(prompt, model, temp_v, reasoning, add_img,
                                 tools = FALSE, my_tools = NULL, plugins = NULL, timeout_secs = 80, model_options = list()) {
  .genflow_compat_text("perplexity", prompt, model, temp_v, reasoning, add_img, tools, my_tools, plugins, timeout_secs, model_options)
}

#' @keywords internal
#' @noRd
.fireworks_base_url <- function() .genflow_compat_base_url("fireworks")

#' @keywords internal
#' @noRd
.fireworks_api_key <- function() .genflow_compat_key("fireworks")

#' @keywords internal
#' @noRd
.fireworks_resolve_model <- function(model, timeout_secs = 10) .genflow_compat_model("fireworks", model, timeout_secs)

#' @keywords internal
#' @noRd
.gen_txt_fireworks <- function(prompt, model, temp_v, reasoning, add_img,
                                 tools = FALSE, my_tools = NULL, plugins = NULL, timeout_secs = 80, model_options = list()) {
  .genflow_compat_text("fireworks", prompt, model, temp_v, reasoning, add_img, tools, my_tools, plugins, timeout_secs, model_options)
}

#' @keywords internal
#' @noRd
.deepinfra_base_url <- function() .genflow_compat_base_url("deepinfra")

#' @keywords internal
#' @noRd
.deepinfra_api_key <- function() .genflow_compat_key("deepinfra")

#' @keywords internal
#' @noRd
.deepinfra_resolve_model <- function(model, timeout_secs = 10) .genflow_compat_model("deepinfra", model, timeout_secs)

#' @keywords internal
#' @noRd
.gen_txt_deepinfra <- function(prompt, model, temp_v, reasoning, add_img,
                                 tools = FALSE, my_tools = NULL, plugins = NULL, timeout_secs = 80, model_options = list()) {
  .genflow_compat_text("deepinfra", prompt, model, temp_v, reasoning, add_img, tools, my_tools, plugins, timeout_secs, model_options)
}

#' @keywords internal
#' @noRd
.hyperbolic_base_url <- function() .genflow_compat_base_url("hyperbolic")

#' @keywords internal
#' @noRd
.hyperbolic_api_key <- function() .genflow_compat_key("hyperbolic")

#' @keywords internal
#' @noRd
.hyperbolic_resolve_model <- function(model, timeout_secs = 10) .genflow_compat_model("hyperbolic", model, timeout_secs)

#' @keywords internal
#' @noRd
.gen_txt_hyperbolic <- function(prompt, model, temp_v, reasoning, add_img,
                                 tools = FALSE, my_tools = NULL, plugins = NULL, timeout_secs = 80, model_options = list()) {
  .genflow_compat_text("hyperbolic", prompt, model, temp_v, reasoning, add_img, tools, my_tools, plugins, timeout_secs, model_options)
}

.GEMINI_TEXT_DEFAULT_MODEL <- "gemini-3.6-flash"

#' @keywords internal
#' @noRd
.gemini_api_key <- function() {
  # Google documents GOOGLE_API_KEY as taking precedence when both aliases are
  # present.
  key <- trimws(Sys.getenv("GOOGLE_API_KEY", ""))
  if (!nzchar(key)) {
    key <- trimws(Sys.getenv("GEMINI_API_KEY", ""))
  }
  key
}

#' @keywords internal
#' @noRd
.gemini_resolve_model <- function(model) {
  model_chr <- trimws(as.character(model %||% "")[1])
  if (nzchar(model_chr) && !identical(model_chr, "gpt-5-mini")) {
    return(sub("^models/", "", model_chr))
  }

  configured <- trimws(Sys.getenv("GEMINI_MODEL", ""))
  if (!nzchar(configured)) {
    configured <- trimws(Sys.getenv("GOOGLE_MODEL", ""))
  }
  if (nzchar(configured)) {
    return(sub("^models/", "", configured))
  }
  .GEMINI_TEXT_DEFAULT_MODEL
}

#' @keywords internal
#' @noRd
.gemini_image_mime_type <- function(path) {
  ext <- tolower(tools::file_ext(path %||% ""))
  mime <- switch(ext,
    "jpg" = "image/jpeg",
    "jpeg" = "image/jpeg",
    "png" = "image/png",
    "webp" = "image/webp",
    "heic" = "image/heic",
    "heif" = "image/heif",
    ""
  )
  if (!nzchar(mime)) {
    stop(
      "Gemini inline images must be JPEG, PNG, WebP, HEIC, or HEIF.",
      call. = FALSE
    )
  }
  mime
}

#' @keywords internal
#' @noRd
.gemini_format_tools <- function(tools_payload) {
  if (is.null(tools_payload)) {
    return(NULL)
  }
  if (!is.list(tools_payload)) {
    stop("Gemini tool definitions must be a list.", call. = FALSE)
  }

  # Preserve a caller-supplied Gemini Tool object.
  if (!is.null(tools_payload$functionDeclarations)) {
    return(list(tools_payload))
  }
  if (length(tools_payload) &&
      all(vapply(tools_payload, function(x) {
        is.list(x) && !is.null(x$functionDeclarations)
      }, logical(1)))) {
    return(tools_payload)
  }

  single_named <- !is.null(names(tools_payload)) &&
    any(nzchar(names(tools_payload))) &&
    ("name" %in% names(tools_payload) || "function" %in% names(tools_payload))
  tools_list <- if (single_named) list(tools_payload) else tools_payload

  declarations <- lapply(tools_list, function(tool) {
    if (is.data.frame(tool)) {
      tool <- as.list(tool[1, , drop = FALSE])
    }
    if (!is.list(tool)) {
      return(NULL)
    }
    fn <- if (identical(tool$type %||% "", "function") &&
              is.list(tool[["function"]])) {
      tool[["function"]]
    } else {
      tool
    }
    name <- trimws(as.character(fn$name %||% "")[1])
    if (!nzchar(name)) {
      return(NULL)
    }
    list(
      name = name,
      description = as.character(fn$description %||% "")[1],
      parameters = fn$parameters %||%
        fn$input_schema %||%
        list(type = "object", properties = list())
    )
  })
  declarations <- Filter(Negate(is.null), declarations)
  if (!length(declarations)) {
    stop(
      "No valid Gemini function declarations were found in `tools`.",
      call. = FALSE
    )
  }
  list(list(functionDeclarations = declarations))
}

#' @keywords internal
#' @noRd
.gemini_response_parts <- function(result) {
  candidates <- result$candidates
  if (is.null(candidates) || !length(candidates)) {
    return(list())
  }
  candidate <- if (is.data.frame(candidates)) {
    as.list(candidates[1, , drop = FALSE])
  } else {
    candidates[[1]]
  }
  parts <- candidate$content$parts %||% list()
  if (is.data.frame(parts) && nrow(parts)) {
    parts <- lapply(seq_len(nrow(parts)), function(i) {
      as.list(parts[i, , drop = FALSE])
    })
  }
  if (!is.list(parts)) list() else parts
}

#' Internal: Gemini generateContent call
#'
#' Calls Google's Gemini `generateContent` endpoint and returns text, the raw
#' response for function calls, or a normalized error sentinel.
#'
#' @keywords internal
#' @noRd
.gen_txt_gemini <- function(prompt,
                            model,
                            temp_v,
                            reasoning,
                            add_img,
                            tools = FALSE,
                            my_tools = NULL,
                            plugins = NULL,
                            timeout_secs = 80,attachments=list()) {
  api_key <- .gemini_api_key()
  if (!nzchar(api_key)) {
    .gen_stop("missing_credential",params=list(credential="GOOGLE_API_KEY ou GEMINI_API_KEY"),stage="preflight")
  }
  model <- .gemini_resolve_model(model)

  if (!is.null(reasoning)) {
    warning("`reasoning` is currently ignored for service = 'gemini'.")
  }
  if (!is.null(plugins)) {
    warning("`plugins` is currently ignored for service = 'gemini'.")
  }

  parts <- c(.gen_text_image_parts(add_img, "gemini"),attachments, list(list(text=prompt)))
  body <- list(
    contents = list(list(role = "user", parts = parts)),
    generationConfig = list(temperature = temp_v)
  )
  if (isTRUE(tools)) {
    body$tools <- .gemini_format_tools(my_tools)
  }

  api_url <- paste0(
    "https://generativelanguage.googleapis.com/v1beta/models/",
    utils::URLencode(model, reserved = TRUE),
    ":generateContent"
  )
  response <- tryCatch(
    httr::POST(
      url = api_url,
      httr::add_headers(
        "Content-Type" = "application/json",
        "x-goog-api-key" = api_key
      ),
      body = body,
      encode = "json",
      config = httr::timeout(timeout_secs)
    ),
    error = function(e) {
      detail <- conditionMessage(e)
      if (grepl("Timeout was reached|Operation timed out", detail, ignore.case = TRUE)) {
        return(paste0(
          "TIMEOUT_ERRORR_HTTR: Gemini API call exceeded ",
          timeout_secs,
          " seconds."
        ))
      }
      paste0("HTTR_ERRORR: ", detail)
    }
  )
  if (is.character(response)) {
    return(response)
  }

  if (httr::http_status(response)$category != "Success") {
    return(.genflow_provider_failure(.gen_provider_http_error(httr::status_code(response),.gen_provider_body(response))))
  }

  result <- .gen_provider_json(response)

  parts <- .gemini_response_parts(result)
  has_function_call <- any(vapply(parts, function(part) {
    is.list(part) && !is.null(part$functionCall %||% part$function_call)
  }, logical(1)))
  if (has_function_call) {
    return(.genflow_provider_success(result, .genflow_response_metadata(result)))
  }

  text <- vapply(parts, function(part) {
    if (!is.list(part)) return("")
    value <- as.character(part$text %||% "")[1]
    if (is.na(value)) "" else value
  }, character(1))
  text <- text[nzchar(text)]
  if (length(text)) {
    return(.genflow_provider_success(paste(text, collapse = ""), .genflow_response_metadata(result)))
  }

  block_reason <- as.character(result$promptFeedback$blockReason %||% "")[1]
  candidates <- result$candidates %||% list()
  finish_reason <- if (length(candidates) && is.list(candidates[[1]])) {
    as.character(candidates[[1]]$finishReason %||% "")[1]
  } else {
    ""
  }
  if (nzchar(block_reason) ||
      toupper(finish_reason) %in% c("SAFETY", "BLOCKLIST", "PROHIBITED_CONTENT")) {
    return(paste0(
      "CONTENT_FILTERED: Response blocked by Gemini",
      if (nzchar(block_reason)) paste0(" (", block_reason, ")") else "."
    ))
  }
  "API_RESPONSE_ERRORR: No text or function call found in Gemini response."
}

#' @keywords internal
#' @noRd
.anthropic_base_url <- function() {
  base_url <- Sys.getenv("ANTHROPIC_BASE_URL", "https://api.anthropic.com")
  base_url <- trimws(base_url)
  if (!nzchar(base_url)) {
    base_url <- "https://api.anthropic.com"
  }
  sub("/+$", "", base_url)
}

#' @keywords internal
#' @noRd
.anthropic_api_key <- function() {
  api_key <- trimws(Sys.getenv("ANTHROPIC_API_KEY", ""))
  if (!nzchar(api_key)) {
    api_key <- trimws(Sys.getenv("CLAUDE_API_KEY", ""))
  }
  api_key
}

#' @keywords internal
#' @noRd
.anthropic_api_version <- function() {
  api_version <- trimws(Sys.getenv("ANTHROPIC_API_VERSION", "2023-06-01"))
  if (!nzchar(api_version)) {
    api_version <- "2023-06-01"
  }
  api_version
}

#' @keywords internal
#' @noRd
.anthropic_resolve_model <- function(model, timeout_secs = 10) {
  model_chr <- as.character(model %||% "")[1]
  model_chr <- trimws(model_chr)
  if (nzchar(model_chr) && !identical(model_chr, "gpt-5-mini")) {
    return(model_chr)
  }

  model_env <- trimws(Sys.getenv("ANTHROPIC_MODEL", ""))
  if (!nzchar(model_env)) {
    model_env <- trimws(Sys.getenv("CLAUDE_MODEL", ""))
  }
  if (nzchar(model_env)) {
    return(model_env)
  }

  api_key <- .anthropic_api_key()
  if (!nzchar(api_key)) {
    return("claude-3-5-sonnet-latest")
  }

  discovery_timeout <- if (is.numeric(timeout_secs) && length(timeout_secs) == 1 && !is.na(timeout_secs) && timeout_secs > 0) {
    min(timeout_secs, 10)
  } else {
    10
  }

  base_url <- .anthropic_base_url()
  headers <- httr::add_headers(
    "Content-Type" = "application/json",
    "x-api-key" = api_key,
    "anthropic-version" = .anthropic_api_version()
  )

  discovered_model <- tryCatch(
    {
      models_response <- httr::GET(
        url = paste0(base_url, "/v1/models"),
        headers,
        httr::timeout(discovery_timeout)
      )
      if (httr::status_code(models_response) != 200) {
        stop(
          "Anthropic model discovery returned HTTP ",
          httr::status_code(models_response),
          call. = FALSE
        )
      }

      models_content <- httr::content(models_response, as = "parsed", type = "application/json", encoding = "UTF-8")
      models <- models_content$data %||% models_content$models
      model_values <- character()
      if (is.data.frame(models) && nrow(models) > 0) {
        model_values <- as.character(models$id %||% models$model %||% models$name %||% "")
      } else if (is.list(models) && length(models) > 0) {
        model_values <- vapply(models, function(entry) {
          if (!is.list(entry)) {
            return("")
          }
          as.character(entry$id %||% entry$model %||% entry$name %||% "")
        }, character(1), USE.NAMES = FALSE)
      }
      model_values <- unique(trimws(model_values[!is.na(model_values) & nzchar(model_values)]))
      if (length(model_values) == 0) {
        ""
      } else {
        model_values[[1]]
      }
    },
    error = function(e) ""
  )

  if (nzchar(discovered_model)) discovered_model else "claude-3-5-sonnet-latest"
}

#' @keywords internal
#' @noRd
.anthropic_media_type <- function(path) {
  ext <- tolower(tools::file_ext(path %||% ""))
  switch(ext,
    "jpg" = "image/jpeg",
    "jpeg" = "image/jpeg",
    "png" = "image/png",
    "webp" = "image/webp",
    "gif" = "image/gif",
    "image/jpeg"
  )
}

#' @keywords internal
#' @noRd
.anthropic_format_tools <- function(tools_payload) {
  if (is.null(tools_payload) || !is.list(tools_payload)) {
    return(NULL)
  }

  single_named <- !is.null(names(tools_payload)) &&
    any(nzchar(names(tools_payload))) &&
    ("name" %in% names(tools_payload) || "function" %in% names(tools_payload))
  tools_list <- if (single_named) list(tools_payload) else tools_payload

  normalize_single <- function(tool) {
    if (is.data.frame(tool)) {
      tool <- as.list(tool[1, , drop = FALSE])
    }
    if (!is.list(tool)) {
      return(NULL)
    }

    tool_fn <- tool[["function"]]
    if (!is.null(tool$type) && identical(tool$type, "function") && is.list(tool_fn)) {
      fn <- tool_fn
      name <- as.character(fn$name %||% "")[1]
      if (!nzchar(name)) {
        return(NULL)
      }
      description <- as.character(fn$description %||% "")[1]
      input_schema <- fn$parameters %||% fn$input_schema %||% list(type = "object", properties = list())
      return(list(name = name, description = description, input_schema = input_schema))
    }

    name <- as.character(tool$name %||% "")[1]
    if (!nzchar(name)) {
      return(NULL)
    }
    description <- as.character(tool$description %||% "")[1]
    input_schema <- tool$input_schema %||% tool$parameters %||% list(type = "object", properties = list())
    list(name = name, description = description, input_schema = input_schema)
  }

  formatted <- lapply(tools_list, normalize_single)
  formatted <- Filter(Negate(is.null), formatted)
  if (!length(formatted)) NULL else formatted
}

#' Internal: Anthropic Messages API call
#'
#' Calls Anthropic's `/v1/messages` endpoint and returns textual content,
#' tool-use payload, or an error sentinel string.
#'
#' @keywords internal
#' @noRd
.gen_txt_anthropic <- function(prompt,
                               model,
                               temp_v,
                               reasoning,
                               add_img,
                               tools = FALSE,
                               my_tools = NULL,
                               plugins = NULL,
                               timeout_secs = 80) {
  base_url <- .anthropic_base_url()
  api_key <- .anthropic_api_key()
  if (!nzchar(api_key)) {
    .gen_stop("missing_credential", params=list(credential="ANTHROPIC_API_KEY"),stage="preflight")
  }
  model <- .anthropic_resolve_model(model, timeout_secs = timeout_secs)
  api_url <- paste0(base_url, "/v1/messages")

  if (!is.null(reasoning)) {
    warning("`reasoning` is currently ignored for service = 'anthropic'.")
  }
  if (!is.null(plugins)) {
    warning("`plugins` is currently ignored for service = 'anthropic'.")
  }

  user_blocks <- c(list(list(type="text", text=prompt)), .gen_text_image_parts(add_img, "anthropic"))

  body <- list(
    model = model,
    max_tokens = 4096,
    temperature = temp_v,
    messages = list(
      list(
        role = "user",
        content = user_blocks
      )
    )
  )

  if (isTRUE(tools)) {
    tools_payload <- NULL
    if (is.function(my_tools)) {
      tools_payload <- tryCatch(my_tools(), error = function(e) {
        warning("Error while building tools for Anthropic: ", conditionMessage(e))
        NULL
      })
    } else if (!is.null(my_tools)) {
      tools_payload <- my_tools
    }

    formatted_tools <- .anthropic_format_tools(tools_payload)
    if (!is.null(formatted_tools)) {
      body$tools <- formatted_tools
      body$tool_choice <- list(type = "auto")
    } else if (!is.null(tools_payload)) {
      warning("No valid Anthropic-compatible tool schema found; `tools` ignored.")
    }
  }

  headers <- httr::add_headers(
    "Content-Type" = "application/json",
    "x-api-key" = api_key,
    "anthropic-version" = .anthropic_api_version()
  )

  response <- tryCatch(
    {
      httr::POST(
        url = api_url,
        headers,
        body = toJSON(body, auto_unbox = TRUE, null = "null"),
        encode = "json",
        config = httr::timeout(timeout_secs)
      )
    },
    error = function(e) {
      err_msg <- conditionMessage(e)
      if (grepl("Timeout was reached|Operation timed out", err_msg, ignore.case = TRUE)) {
        warning(paste("HTTR timeout in .gen_txt_anthropic after", timeout_secs, "seconds:", err_msg))
        return(paste0("TIMEOUT_ERRORR_HTTR: API call exceeded ", timeout_secs, " seconds."))
      }
      warning(paste("HTTR error in .gen_txt_anthropic:", err_msg))
      paste0("HTTR_ERRORR: ", err_msg)
    }
  )

  if (is.character(response) && (startsWith(response, "TIMEOUT_ERRORR_HTTR:") || startsWith(response, "HTTR_ERRORR:"))) {
    return(response)
  }

  if (httr::http_status(response)$category != "Success") {
    return(.genflow_provider_failure(.gen_provider_http_error(httr::status_code(response),.gen_provider_body(response))))
  }

  result <- .gen_provider_json(response)

  blocks <- result$content
  if (is.null(blocks)) {
    blocks <- list()
  }
  if (is.data.frame(blocks) && nrow(blocks) > 0) {
    blocks <- split(blocks, seq_len(nrow(blocks)))
  }
  if (!is.list(blocks)) {
    blocks <- list()
  }

  has_tool_use <- FALSE
  text_parts <- character()
  for (block in blocks) {
    if (is.data.frame(block)) {
      block <- as.list(block[1, , drop = FALSE])
    }
    if (!is.list(block)) {
      next
    }
    block_type <- tolower(as.character(block$type %||% "")[1])
    if (identical(block_type, "tool_use")) {
      has_tool_use <- TRUE
    } else if (identical(block_type, "text")) {
      block_text <- as.character(block$text %||% "")[1]
      if (nzchar(block_text)) {
        text_parts <- c(text_parts, block_text)
      }
    }
  }

  if (has_tool_use || identical(result$stop_reason, "tool_use")) {
    return(.genflow_provider_success(result, .genflow_response_metadata(result)))
  }

  if (length(text_parts) > 0) {
    return(.genflow_provider_success(paste(text_parts, collapse = "\n"), .genflow_response_metadata(result)))
  }

  stop_reason <- tolower(as.character(result$stop_reason %||% ""))
  if (stop_reason %in% c("refusal", "safety")) {
    warning("Content blocked by filter (Anthropic/model).")
    return("CONTENT_FILTERED: Response blocked by content filter.")
  }

  warning("Unexpected Anthropic API response. Stop reason: ", stop_reason)
  "API_RESPONSE_ERRORR: No valid content or tool_use found."
}

#' @keywords internal
#' @noRd
.text_local_url <- function(value, field) {
  value <- as.character(value %||% "")[1]
  if (is.na(value)) {
    value <- ""
  }
  value <- sub("/+$", "", trimws(value))
  if (!nzchar(value) || !grepl("^https?://", value, ignore.case = TRUE)) {
    stop("`", field, "` must be a non-empty http(s) URL.", call. = FALSE)
  }
  value
}

.ollama_base_url <- function(base_url = NULL, config = NULL) {
  explicit <- as.character(base_url %||% "")[1]
  if (is.na(explicit)) {
    explicit <- ""
  }
  resolved <- if (nzchar(trimws(explicit))) {
    explicit
  } else {
    .genflow_local_setting(
      field = "ollama_base_url",
      env = "OLLAMA_BASE_URL",
      default = "http://127.0.0.1:11434",
      config = config
    )
  }
  .text_local_url(resolved, "base_url")
}

#' @keywords internal
#' @noRd
.ollama_resolve_model <- function(model,
                                  timeout_secs = 10,
                                  base_url = NULL,
                                  config = NULL) {
  model_chr <- as.character(model %||% "")[1]
  if (is.na(model_chr)) {
    model_chr <- ""
  }
  model_chr <- trimws(model_chr)
  if (nzchar(model_chr) && !identical(model_chr, "gpt-5-mini")) {
    return(model_chr)
  }

  configured_model <- .genflow_local_setting(
    field = "ollama_model",
    env = "OLLAMA_MODEL",
    default = "",
    config = config
  )
  if (nzchar(configured_model)) {
    return(configured_model)
  }

  discovery_timeout <- if (is.numeric(timeout_secs) && length(timeout_secs) == 1 && !is.na(timeout_secs) && timeout_secs > 0) {
    min(timeout_secs, 10)
  } else {
    10
  }
  base_url <- .ollama_base_url(base_url = base_url, config = config)

  discovered_model <- tryCatch(
    {
      tags_response <- httr::GET(
        url = paste0(base_url, "/api/tags"),
        httr::timeout(discovery_timeout)
      )
      if (httr::status_code(tags_response) != 200) {
        stop(
          "Ollama model discovery returned HTTP ",
          httr::status_code(tags_response),
          call. = FALSE
        )
      }

      tags_content <- httr::content(tags_response, as = "parsed", type = "application/json", encoding = "UTF-8")
      models <- tags_content$models
      model_values <- character()
      if (is.data.frame(models) && nrow(models) > 0) {
        model_values <- as.character(models$name %||% models$model %||% "")
      } else if (is.list(models) && length(models) > 0) {
        model_values <- vapply(models, function(entry) {
          if (!is.list(entry)) {
            return("")
          }
          as.character(entry$name %||% entry$model %||% "")
        }, character(1), USE.NAMES = FALSE)
      }
      model_values <- model_values[!is.na(model_values) & nzchar(model_values)]
      if (length(model_values) == 0) {
        ""
      } else {
        model_values[[1]]
      }
    },
    error = function(e) ""
  )

  if (nzchar(discovered_model)) discovered_model else "llama3.2"
}

#' Internal: Ollama chat call
#'
#' Calls a local Ollama server (`/api/chat`) and returns textual content
#' or an error sentinel string.
#'
#' @keywords internal
#' @noRd
.gen_txt_ollama <- function(prompt,
                            model,
                            temp_v,
                            reasoning,
                            add_img,
                            tools = FALSE,
                            my_tools = NULL,
                            plugins = NULL,
                            timeout_secs = 80,
                            base_url = NULL,
                            config = NULL) {
  base_url <- .ollama_base_url(base_url = base_url, config = config)
  model <- .ollama_resolve_model(
    model,
    timeout_secs = timeout_secs,
    base_url = base_url,
    config = config
  )
  api_url <- paste0(base_url, "/api/chat")

  if (!is.null(reasoning)) {
    warning("`reasoning` is currently ignored for service = 'ollama'.")
  }
  if (!is.null(plugins)) {
    warning("`plugins` is currently ignored for service = 'ollama'.")
  }
  if (isTRUE(tools) || !is.null(my_tools)) {
    warning("`tools` is currently ignored for service = 'ollama'.")
  }

  message_payload <- list(role = "user", content = prompt)
  if (length(add_img)) message_payload$images <- .gen_text_image_parts(add_img, "ollama")

  body <- list(
    model = model,
    messages = list(message_payload),
    stream = FALSE
  )
  if (!is.null(temp_v) && is.numeric(temp_v) && length(temp_v) == 1 && !is.na(temp_v)) {
    body$options <- list(temperature = temp_v)
  }

  response <- tryCatch(
    {
      httr::POST(
        url = api_url,
        httr::add_headers("Content-Type" = "application/json"),
        body = toJSON(body, auto_unbox = TRUE, null = "null"),
        encode = "raw",
        config = httr::timeout(timeout_secs)
      )
    },
    error = function(e) {
      err_msg <- conditionMessage(e)
      if (grepl("Timeout was reached|Operation timed out", err_msg, ignore.case = TRUE)) {
        warning(paste("HTTR timeout in .gen_txt_ollama after", timeout_secs, "seconds:", err_msg))
        return(paste0("TIMEOUT_ERRORR_HTTR: API call exceeded ", timeout_secs, " seconds."))
      }
      warning(paste("HTTR error in .gen_txt_ollama:", err_msg))
      paste0("HTTR_ERRORR: ", err_msg)
    }
  )

  if (is.character(response) && (startsWith(response, "TIMEOUT_ERRORR_HTTR:") || startsWith(response, "HTTR_ERRORR:"))) {
    return(response)
  }

  if (httr::http_status(response)$category != "Success") {
    return(.genflow_provider_failure(.gen_provider_http_error(httr::status_code(response),.gen_provider_body(response))))
  }

  result <- .gen_provider_json(response)

  if (!is.null(result$error)) return(.genflow_provider_failure(.gen_provider_http_error(400L,result)))

  message_content <- result$message$content %||% result$response
  if (!is.null(message_content) && nzchar(trimws(paste(message_content, collapse = "")))) {
    return(.genflow_provider_success(message_content, .genflow_response_metadata(result)))
  }

  warning("Unexpected Ollama API response; no message content found.")
  "API_RESPONSE_ERRORR: No valid content found in Ollama response."
}

#' @keywords internal
#' @noRd
.llamacpp_base_url <- function(base_url = NULL, config = NULL) {
  explicit <- as.character(base_url %||% "")[1]
  if (is.na(explicit)) {
    explicit <- ""
  }
  resolved <- if (nzchar(trimws(explicit))) {
    explicit
  } else {
    .genflow_local_setting(
      field = "llamacpp_base_url",
      env = c("LLAMACPP_BASE_URL", "LLAMA_CPP_BASE_URL"),
      default = "http://127.0.0.1:8080",
      config = config
    )
  }
  base_url <- .text_local_url(resolved, "base_url")
  # Accept env values with trailing /v1 and normalize to service root.
  base_url <- sub("/v1$", "", base_url, ignore.case = TRUE)
  base_url
}

#' @keywords internal
#' @noRd
.llamacpp_base_url_candidates <- function(base_url = NULL, config = NULL) {
  primary <- .llamacpp_base_url(base_url = base_url, config = config)
  candidates <- c(primary)

  # Common local llama.cpp ports. Keep primary first, then fallback.
  if (grepl("^https?://(127\\.0\\.0\\.1|localhost):8080$", primary, ignore.case = TRUE)) {
    candidates <- c(candidates, sub(":8080$", ":8081", primary))
  } else if (grepl("^https?://(127\\.0\\.0\\.1|localhost):8081$", primary, ignore.case = TRUE)) {
    candidates <- c(candidates, sub(":8081$", ":8080", primary))
  } else {
    candidates <- c(candidates, "http://127.0.0.1:8080", "http://127.0.0.1:8081")
  }

  candidates <- trimws(as.character(candidates))
  candidates <- sub("/+$", "", candidates)
  candidates <- candidates[nzchar(candidates)]
  unique(candidates)
}

#' @keywords internal
#' @noRd
.llamacpp_api_key <- function() {
  api_key <- trimws(Sys.getenv("LLAMACPP_API_KEY", ""))
  if (!nzchar(api_key)) {
    api_key <- trimws(Sys.getenv("LLAMA_CPP_API_KEY", ""))
  }
  api_key
}

#' @keywords internal
#' @noRd
.llamacpp_resolve_model <- function(model,
                                    timeout_secs = 10,
                                    base_url = NULL,
                                    config = NULL) {
  model_chr <- as.character(model %||% "")[1]
  if (is.na(model_chr)) {
    model_chr <- ""
  }
  model_chr <- trimws(model_chr)
  if (nzchar(model_chr) && !identical(model_chr, "gpt-5-mini")) {
    return(model_chr)
  }

  configured_model <- .genflow_local_setting(
    field = "llamacpp_model",
    env = c("LLAMACPP_MODEL", "LLAMA_CPP_MODEL"),
    default = "",
    config = config
  )
  if (nzchar(configured_model)) {
    return(configured_model)
  }

  discovery_timeout <- if (is.numeric(timeout_secs) && length(timeout_secs) == 1 && !is.na(timeout_secs) && timeout_secs > 0) {
    min(timeout_secs, 10)
  } else {
    10
  }
  base_urls <- .llamacpp_base_url_candidates(
    base_url = base_url,
    config = config
  )
  api_key <- .llamacpp_api_key()

  header_args <- list("Content-Type" = "application/json")
  if (nzchar(api_key)) {
    header_args[["Authorization"]] <- paste("Bearer", api_key)
  }
  headers <- do.call(httr::add_headers, header_args)

  model_paths <- c("/v1/models", "/models")
  discovered_model <- ""
  for (base_url in base_urls) {
    for (model_path in model_paths) {
      candidate <- tryCatch(
        {
          models_response <- httr::GET(
            url = paste0(base_url, model_path),
            headers,
            httr::timeout(discovery_timeout)
          )
          if (httr::status_code(models_response) != 200) {
            stop(
              "llama-cpp model discovery returned HTTP ",
              httr::status_code(models_response),
              call. = FALSE
            )
          }

          models_content <- httr::content(models_response, as = "parsed", type = "application/json", encoding = "UTF-8")
          models <- models_content$data %||% models_content$models
          model_values <- character()
          if (is.data.frame(models) && nrow(models) > 0) {
            model_values <- as.character(models$id %||% models$model %||% models$name %||% "")
          } else if (is.list(models) && length(models) > 0) {
            model_values <- vapply(models, function(entry) {
              if (!is.list(entry)) {
                return("")
              }
              as.character(entry$id %||% entry$model %||% entry$name %||% "")
            }, character(1), USE.NAMES = FALSE)
          }
          model_values <- unique(trimws(model_values[!is.na(model_values) & nzchar(model_values)]))
          if (length(model_values) == 0) {
            ""
          } else {
            model_values[[1]]
          }
        },
        error = function(e) ""
      )
      if (nzchar(candidate)) {
        discovered_model <- candidate
        break
      }
    }
    if (nzchar(discovered_model)) {
      break
    }
  }

  if (nzchar(discovered_model)) discovered_model else "local-model"
}

#' Internal: llama.cpp OpenAI-compatible chat call
#'
#' Calls a local llama.cpp-compatible server (`/v1/chat/completions` or
#' `/chat/completions`) and
#' returns textual content, tool-call payload, or an error sentinel string.
#'
#' @keywords internal
#' @noRd
.gen_txt_llamacpp <- function(prompt,
                              model,
                              temp_v,
                              reasoning,
                              add_img,
                              tools = FALSE,
                              my_tools = NULL,
                              plugins = NULL,
                              timeout_secs = 80,
                              base_url = NULL,
                              config = NULL,
                              model_options = list()) {
  base_url_candidates <- .llamacpp_base_url_candidates(
    base_url = base_url,
    config = config
  )
  api_key <- .llamacpp_api_key()
  model <- .llamacpp_resolve_model(
    model,
    timeout_secs = timeout_secs,
    base_url = base_url_candidates[[1]],
    config = config
  )
  chat_paths <- c("/v1/chat/completions", "/chat/completions")

  if (!is.null(reasoning)) {
    warning("`reasoning` is currently ignored for service = 'llamacpp'.")
  }
  if (!is.null(plugins)) {
    warning("`plugins` is currently ignored for service = 'llamacpp'.")
  }

  initial_message <- list(role = "user", content = .gen_text_user_content(prompt, add_img))

  body <- list(
    model = model,
    messages = list(initial_message),
    temperature = temp_v
  )
  if (isTRUE(tools)) {
    tools_payload <- NULL
    if (is.function(my_tools)) {
      tools_payload <- tryCatch(my_tools(), error = function(e) {
        warning("Error while building tools for llama-cpp: ", conditionMessage(e))
        NULL
      })
    } else if (!is.null(my_tools)) {
      tools_payload <- my_tools
    }
    if (!is.null(tools_payload)) {
      body$tools <- tools_payload
      body$tool_choice <- "auto"
    }
  }

  header_args <- list("Content-Type" = "application/json")
  if (nzchar(api_key)) {
    header_args[["Authorization"]] <- paste("Bearer", api_key)
  }
  headers <- do.call(httr::add_headers, header_args)
  body <- .gen_model_payload(body, model_options)

  last_error <- "API_ERRORR: Could not connect to a compatible llama-cpp chat endpoint."

  for (base_url in base_url_candidates) {
    for (chat_path in chat_paths) {
      api_url <- paste0(base_url, chat_path)
      response <- tryCatch(
        {
          httr::POST(
            url = api_url,
            headers,
            body = toJSON(body, auto_unbox = TRUE, null = "null"),
            encode = "json",
            config = httr::timeout(timeout_secs)
          )
        },
        error = function(e) {
          err_msg <- conditionMessage(e)
          if (grepl("Timeout was reached|Operation timed out", err_msg, ignore.case = TRUE)) {
            return(paste0("TIMEOUT_ERRORR_HTTR: API call exceeded ", timeout_secs, " seconds."))
          }
          paste0("HTTR_ERRORR: ", err_msg)
        }
      )

      if (is.character(response) && (startsWith(response, "TIMEOUT_ERRORR_HTTR:") || startsWith(response, "HTTR_ERRORR:"))) {
        if (!.genflow_try_next_route(response)) return(response)
        last_error <- response
        next
      }

      if (http_status(response)$category != "Success") {
        last_error <- .genflow_provider_failure(.gen_provider_http_error(httr::status_code(response),.gen_provider_body(response)))
        if (!.genflow_try_next_route(last_error)) return(last_error)
        next
      }

      result <- .gen_provider_json(response)

      return(.genflow_chat_result(result))
    }
  }

  last_error
}

#' @keywords internal
#' @noRd
.unsloth_base_url <- function(base_url = NULL, config = NULL) {
  explicit <- as.character(base_url %||% "")[1]
  if (is.na(explicit)) {
    explicit <- ""
  }
  resolved <- if (nzchar(trimws(explicit))) {
    explicit
  } else {
    .genflow_local_setting(
      field = "unsloth_base_url",
      env = c("UNSLOTH_BASE_URL", "UNSLOTH_STUDIO_BASE_URL"),
      default = "http://127.0.0.1:8888",
      config = config
    )
  }
  base_url <- .text_local_url(resolved, "base_url")
  # Accept env values with trailing /v1 and normalize to service root.
  base_url <- sub("/v1$", "", base_url, ignore.case = TRUE)
  base_url
}

#' @keywords internal
#' @noRd
.unsloth_base_url_candidates <- function(base_url = NULL, config = NULL) {
  primary <- .unsloth_base_url(base_url = base_url, config = config)
  candidates <- trimws(as.character(primary))
  candidates <- sub("/+$", "", candidates)
  unique(candidates[nzchar(candidates)])
}

#' @keywords internal
#' @noRd
.unsloth_api_key <- function() {
  .genflow_first_env(c(
    "UNSLOTH_API_KEY",
    "UNSLOTH_STUDIO_AUTH_TOKEN",
    "UNSLOTH_STUDIO_API_KEY"
  ))
}

#' @keywords internal
#' @noRd
.unsloth_resolve_model <- function(model,
                                   timeout_secs = 10,
                                   base_url = NULL,
                                   config = NULL) {
  model_chr <- as.character(model %||% "")[1]
  if (is.na(model_chr)) {
    model_chr <- ""
  }
  model_chr <- trimws(model_chr)
  if (nzchar(model_chr) && !identical(model_chr, "gpt-5-mini")) {
    return(model_chr)
  }

  configured_model <- .genflow_local_setting(
    field = "unsloth_model",
    env = c("UNSLOTH_MODEL", "UNSLOTH_STUDIO_MODEL"),
    default = "",
    config = config
  )
  if (nzchar(configured_model)) {
    return(configured_model)
  }

  discovery_timeout <- if (is.numeric(timeout_secs) && length(timeout_secs) == 1 && !is.na(timeout_secs) && timeout_secs > 0) {
    min(timeout_secs, 10)
  } else {
    10
  }
  base_urls <- .unsloth_base_url_candidates(
    base_url = base_url,
    config = config
  )
  api_key <- .unsloth_api_key()

  header_args <- list("Content-Type" = "application/json")
  if (nzchar(api_key)) {
    header_args[["Authorization"]] <- paste("Bearer", api_key)
  }
  headers <- do.call(httr::add_headers, header_args)

  model_paths <- c("/v1/models", "/models")
  discovered_model <- ""
  for (candidate_base in base_urls) {
    for (model_path in model_paths) {
      candidate <- tryCatch(
        {
          models_response <- httr::GET(
            url = paste0(candidate_base, model_path),
            headers,
            httr::timeout(discovery_timeout)
          )
          if (httr::status_code(models_response) != 200) {
            stop(
              "Unsloth model discovery returned HTTP ",
              httr::status_code(models_response),
              call. = FALSE
            )
          }

          models_content <- httr::content(models_response, as = "parsed", type = "application/json", encoding = "UTF-8")
          models <- models_content$data %||% models_content$models
          model_values <- character()
          if (is.data.frame(models) && nrow(models) > 0) {
            model_values <- as.character(models$id %||% models$model %||% models$name %||% "")
          } else if (is.list(models) && length(models) > 0) {
            model_values <- vapply(models, function(entry) {
              if (!is.list(entry)) {
                return("")
              }
              as.character(entry$id %||% entry$model %||% entry$name %||% "")
            }, character(1), USE.NAMES = FALSE)
          }
          model_values <- unique(trimws(model_values[!is.na(model_values) & nzchar(model_values)]))
          if (length(model_values) == 0) {
            ""
          } else {
            model_values[[1]]
          }
        },
        error = function(e) ""
      )
      if (nzchar(candidate)) {
        discovered_model <- candidate
        break
      }
    }
    if (nzchar(discovered_model)) {
      break
    }
  }

  if (nzchar(discovered_model)) discovered_model else "default"
}

#' Internal: Unsloth Studio OpenAI-compatible local chat call
#'
#' Calls a local Unsloth Studio server (`/v1/chat/completions` or
#' `/chat/completions`) and returns textual content, tool-call payload, or an
#' error sentinel string.
#'
#' @keywords internal
#' @noRd
.gen_txt_unsloth <- function(prompt,
                             model,
                             temp_v,
                             reasoning,
                             add_img,
                             tools = FALSE,
                             my_tools = NULL,
                             plugins = NULL,
                             timeout_secs = 80,
                             base_url = NULL,
                             config = NULL,
                             model_options = list()) {
  base_url_candidates <- .unsloth_base_url_candidates(
    base_url = base_url,
    config = config
  )
  api_key <- .unsloth_api_key()
  model <- .unsloth_resolve_model(
    model,
    timeout_secs = timeout_secs,
    base_url = base_url_candidates[[1]],
    config = config
  )
  chat_paths <- c("/v1/chat/completions", "/chat/completions")

  if (!is.null(plugins)) {
    warning("`plugins` is currently ignored for service = 'unsloth'.")
  }

  initial_message <- list(role = "user", content = .gen_text_user_content(prompt, add_img))

  body <- list(
    model = model,
    messages = list(initial_message),
    temperature = temp_v,
    stream = FALSE
  )
  if (!is.null(reasoning)) {
    body$reasoning_effort <- reasoning
  }
  if (isTRUE(tools)) {
    tools_payload <- NULL
    if (is.function(my_tools)) {
      tools_payload <- tryCatch(my_tools(), error = function(e) {
        warning("Error while building tools for Unsloth: ", conditionMessage(e))
        NULL
      })
    } else if (!is.null(my_tools)) {
      tools_payload <- my_tools
    }
    if (!is.null(tools_payload)) {
      body$tools <- tools_payload
      body$tool_choice <- "auto"
    }
  }

  header_args <- list("Content-Type" = "application/json")
  if (nzchar(api_key)) {
    header_args[["Authorization"]] <- paste("Bearer", api_key)
  }
  headers <- do.call(httr::add_headers, header_args)
  body <- .gen_model_payload(body, model_options)

  last_error <- "API_ERRORR: Could not connect to a compatible Unsloth chat endpoint."

  for (candidate_base in base_url_candidates) {
    for (chat_path in chat_paths) {
      api_url <- paste0(candidate_base, chat_path)
      response <- tryCatch(
        {
          httr::POST(
            url = api_url,
            headers,
            body = toJSON(body, auto_unbox = TRUE, null = "null"),
            encode = "json",
            config = httr::timeout(timeout_secs)
          )
        },
        error = function(e) {
          err_msg <- conditionMessage(e)
          if (grepl("Timeout was reached|Operation timed out", err_msg, ignore.case = TRUE)) {
            return(paste0("TIMEOUT_ERRORR_HTTR: API call exceeded ", timeout_secs, " seconds."))
          }
          paste0("HTTR_ERRORR: ", err_msg)
        }
      )

      if (is.character(response) && (startsWith(response, "TIMEOUT_ERRORR_HTTR:") || startsWith(response, "HTTR_ERRORR:"))) {
        if (!.genflow_try_next_route(response)) return(response)
        last_error <- response
        next
      }

      if (http_status(response)$category != "Success") {
        last_error <- .genflow_provider_failure(.gen_provider_http_error(httr::status_code(response), .gen_provider_body(response)))
        if (!.genflow_try_next_route(last_error)) return(last_error)
        next
      }

      result <- .gen_provider_json(response)

      return(.genflow_chat_result(result))
    }
  }

  last_error
}

#' Internal: HuggingFace TGI chat call
#'
#' Calls a HuggingFace Inference (TGI) OpenAI-compatible chat endpoint and
#' returns the textual response, a tool-call result, or an error sentinel string.
#'
#' @param prompt Character; user prompt to send.
#' @param model Character; model identifier (default varies per deployment).
#' @param temp_v Numeric; sampling temperature.
#' @param add_img Optional character; path to an image file to include (if supported).
#' @param tools Logical; whether to enable tool/function calling support (if supported).
#' @param my_tools Function; your function with tools definitions.
#' @param timeout_secs Numeric; total request timeout in seconds.
#' @return Character or object; text content, tool-call result, or an error sentinel string.
#' @keywords internal
#' @noRd
.gen_txt_hf <- function(prompt,
                        model,
                        temp_v,
                        reasoning,
                        add_img,
                        tools = FALSE,
                        my_tools = NULL,
                        plugins = NULL,
                        timeout_secs = 80) {
  # --- Configuration ---
  if (is.null(model) || !length(model) || is.na(model[[1]]) || !nzchar(trimws(as.character(model[[1]])))) {
    model <- .HF_TEXT_DEFAULT_MODEL
  }
  api_key_hf <- Sys.getenv("HUGGINGFACE_API_TOKEN")
  if (is.null(api_key_hf) || api_key_hf == "") {
    .gen_stop("missing_credential", params=list(credential="HUGGINGFACE_API_TOKEN"),stage="preflight")
  }
  # Using the TGI OpenAI-compatible endpoint format
  api_url <- "https://router.huggingface.co" # Base URL
  # Check if the model supports the chat completions endpoint
  # Some models might only support /generate or require a specific task endpoint
  # Assuming /v1/chat/completions is supported by the chosen model
  api_url <- paste0(api_url, "/v1/chat/completions")

  headers <- add_headers(
    "Authorization" = paste("Bearer", api_key_hf),
    "Content-Type" = "application/json"
  )

  user_content <- .gen_text_user_content(prompt, add_img)

  max_t <- 4096 # A common default max_tokens

  body <- list(
    model = model, # May not be strictly needed if it's in the URL, but often included
    messages = list(
      list(role = "user", content = user_content)
    ),
    temperature = temp_v,
    max_tokens = max_t,
    stream = FALSE
  )
  if (!is.null(reasoning)) {
    body$reasoning <- list(effort = reasoning)
  }
  if (tools) {
    tool_declarations <- tryCatch(
      {
        if (is.function(my_tools)) {
          my_tools()
        } else {
          my_tools
        }
      },
      error = function(e) {
        warning("Could not get function declarations for HuggingFace TGI. Tools disabled.")
        return(NULL)
      }
    )
    if (!is.null(tool_declarations)) {
      body$tools <- tool_declarations
      body$tool_choice <- "auto"
    } else {
      tools <- FALSE
    }
  }
  # Add tools if requested
  if (tools && !is.null(body$tools)) {
    # Body already has tools and tool_choice added above
  } else {
    body$tools <- NULL
    body$tool_choice <- NULL
  }

  # TGI might prefer top_p or other sampling parameters
  if (temp_v <= 0.01) {
    body$temperature <- NULL
    body$top_p <- 0.9 # Example
  }

  json_body <- toJSON(body, auto_unbox = TRUE, null = "null")

  # --- API call with timeout and error handling ---
  response <- tryCatch(
    {
      httr::POST(
        url = api_url,
        headers,
        body = json_body,
        encode = "json",
        config = httr::timeout(timeout_secs)
      )
    },
    error = function(e) {
      err_msg <- conditionMessage(e)
      # HF Inference API might return 503 if model is loading
      if (grepl("Service Unavailable|503", err_msg, ignore.case = TRUE)) {
        warning(paste("HuggingFace model potentially loading (503):", model, "-", err_msg))
        return(paste0("HF_MODEL_LOADING: Model may be loading (503 error). ", err_msg))
      } else if (grepl("Timeout was reached|Operation timed out", err_msg, ignore.case = TRUE)) {
        warning(paste("HTTR timeout in .gen_txt_hf after", timeout_secs, "seconds:", err_msg))
        return(paste0("TIMEOUT_ERRORR_HTTR: API call exceeded ", timeout_secs, " seconds."))
      } else {
        warning(paste("HTTR error in .gen_txt_hf:", err_msg))
        return(paste0("HTTR_ERRORR: ", err_msg))
      }
    }
  )

  # --- Response Processing ---
  if (is.character(response) && (startsWith(response, "TIMEOUT_ERRORR_HTTR:") || startsWith(response, "HTTR_ERRORR:") || startsWith(response, "HF_MODEL_LOADING:"))) {
    return(response)
  }

  if (identical(httr::status_code(response), 503L)) {
    loading <- .gen_provider_body(response)
    if (is.numeric(loading$estimated_time) && length(loading$estimated_time)==1L && is.finite(loading$estimated_time))
      return(.genflow_provider_failure("HF_MODEL_LOADING",code="HF_MODEL_LOADING",outcome="failed",retryable=TRUE))
  }

  if (httr::http_status(response)$category != "Success") {
    return(.genflow_provider_failure(.gen_provider_http_error(httr::status_code(response),.gen_provider_body(response))))
  }

  result <- .gen_provider_json(response)

  .genflow_chat_result(result)
}

#' Generate text via multiple providers
#'
#' High-level helper to send a prompt (and optional additional content and image)
#' to a selected provider/model using a unified interface. Handles timeouts,
#' retries on empty results, basic token estimation, and optional persistence of
#' requests and responses through `.save_response`.
#'
#' @param context Character or object; main prompt or context. Non-character values
#'   are stringified.
#' @param res_context Logical; whether to persist the original `context` alongside
#'   the response when saving.
#' @param add Optional; additional content to append to `context`. Accepts character
#'   strings, file paths (`.txt`/`.csv`), data frames, matrices, or lists.
#' @param add_img Optional image input for multimodal text models. For OpenAI
#'   use [gen_model_choices()] with operation `text.generate` and input `add_img`
#'   to find models with the `vision` tag.
#' @param context_video,context_audio,pdf Optional video, audio or PDF inputs.
#'   Use only on routes which explicitly support the corresponding input role
#'   in [gen_model_routes()].
#' @param directory Character; directory to save responses and metadata. Defaults
#'   to `tools::R_user_dir("agent_models", which = "data")` when `NULL`.
#' @param label Optional character; label for the saved response. Defaults to a
#'   sanitized derivation of `context`.
#' @param service Character; provider identifier (e.g. `"openai"`,
#'   `"openrouter"`, `"anthropic"`, `"groq"`, `"cerebras"`, `"together"`,
#'   `"sambanova"`, `"nebius"`, `"deepseek"`, `"perplexity"`, `"fireworks"`,
#'   `"deepinfra"`, `"hyperbolic"`, `"gemini"`, `"hf"`, `"ollama"`,
#'   `"llamacpp"`, `"unsloth"`), or a custom id configured with
#'   [set_provider_openai_compat()].
#' @param model Character; model identifier for the chosen `service`.
#' @param temp Numeric sampling temperature. The OpenAI adapter omits this
#'   field when [gen_capabilities()] reports `sampling_temperature = FALSE`.
#' @param reasoning Optional reasoning effort. Accepted levels depend on the
#'   model. Leave unset to use the provider default. OpenAI models restricted
#'   to Responses use that endpoint even when this argument is unset.
#' @param tools Logical, list, or JSON object. Use `TRUE` with definitions in
#'   `my_tools`, or pass tool definitions directly as a list/JSON object.
#' @param plugins Optional list or JSON string describing provider-specific
#'   plugins/extensions to include in the request.
#' @param my_tools Function or list containing tool definitions. Used when
#'   `tools = TRUE`.
#' @param timeout_api Numeric; request timeout (seconds) passed to the provider
#'   call.
#' @param base_url Optional explicit base URL for local Ollama or llama-cpp
#'   services. Explicit values take precedence over environment variables,
#'   local inference configuration, and built-in defaults.
#' @param null_repeat Logical; retry empty responses and Hugging Face loading
#'   responses within `retry_delays` and `retry_deadline`. Exhaustion returns
#'   a structured error result.
#' @param persist Logical; whether to save the response artifact and generation
#'   statistics. Set to `FALSE` when another package owns result persistence.
#' @param retry_delays Finite non-negative waits, in seconds, before additional
#'   attempts. `numeric()` disables retries. Default: `c(2, 5, 10)`.
#' @param retry_deadline Optional positive limit in seconds for the inference
#'   attempts and waits, after model resolution. Each attempt's timeout is
#'   bounded by the remaining time. NULL uses only the attempt count limit.
#' @param max_output_tokens Optional positive integer cap on generated tokens,
#'   including reasoning tokens. Currently supported by `service = "openai"`;
#'   other services reject an explicit cap rather than silently ignoring it.
#'   NULL retains the provider default. A cap may produce truncated output.
#' @param model_options Named object of model-specific options. Validated against
#'   `parameter_schema`; unsupported transports reject options before inference.
#' @param parameter_schema Portable snapshot from [gen_resolve_parameter_schema()].
#'   Nonempty options without a snapshot resolve the current registered schema.
#' @param ... Reserved for future provider-specific arguments. Supplying values
#'   currently raises an error instead of silently ignoring them.
#' @return A list with elements: `response_value`, `label`, `label_cat`,
#'   `service`, `model`, `temp`, `duration`, `status_api`, `status_msg`,
#'   `tokens_sent`, `tokens_received`, `schema_version`, `inference_status`,
#'   `persistence`, `error`, and `usage`. `status_api` is ERROR if requested
#'   persistence fails even when `inference_status` is SUCCESS. Provider token
#'   usage, when available, is separate from legacy token estimates.
#' @examples
#' \dontrun{
#' gen_txt(
#'   context = "Summarize this paragraph:",
#'   add = "Large language models can help with many tasks...",
#'   service = "openai",
#'   model = "gpt-4o-mini",
#'   temp = 0.3
#' )
#' }
#' @export
gen_txt <- function(context, ...) {
  if (missing(context)) return(gen_txt.default(...))
  UseMethod("gen_txt")
}

#' @rdname gen_txt
#' @method gen_txt default
#' @export
gen_txt.default <- function(
  context,
  res_context = .gen_default("gen_txt", "res_context", 2L),
  add = .gen_default("gen_txt", "add", 2L),
  add_img = .gen_default("gen_txt", "add_img", 2L),
  directory = .gen_default("gen_txt", "directory", 2L),
  label = .gen_default("gen_txt", "label", 2L),
  service = .gen_default("gen_txt", "service", 2L),
  model = .gen_default("gen_txt", "model", 2L),
  temp = .gen_default("gen_txt", "temp", 2L),
  reasoning = .gen_default("gen_txt", "reasoning", 2L),
  tools = .gen_default("gen_txt", "tools", 2L),
  plugins = .gen_default("gen_txt", "plugins", 2L),
  my_tools = .gen_default("gen_txt", "my_tools", 2L),
  timeout_api = .gen_default("gen_txt", "timeout_api", 2L),
  base_url = .gen_default("gen_txt", "base_url", 2L),
  null_repeat = .gen_default("gen_txt", "null_repeat", 2L),
  persist = .gen_default("gen_txt", "persist", 2L),
  retry_delays = .gen_default("gen_txt", "retry_delays", 2L),
  retry_deadline = .gen_default("gen_txt", "retry_deadline", 2L),
  max_output_tokens = .gen_default("gen_txt", "max_output_tokens", 2L),
  model_options = .gen_default("gen_txt", "model_options", 2L),
  parameter_schema = .gen_default("gen_txt", "parameter_schema", 2L),
  context_video = NULL, context_audio = NULL, pdf = NULL,
  ...
) {
  withCallingHandlers({
  model_was_default <- missing(model)
  .gen_internal_validate("gen_txt", version = 2L)
  paths <- Filter(Negate(is.null),list(context_video=context_video,context_audio=context_audio,pdf=pdf))
  attachments <- list()
  add_img <- .gen_text_image_uris(add_img, timeout_api)
  if (!length(add_img)) add_img <- NULL
  if (isTRUE(persist) && is.null(directory)) directory <- .genflow_default_dir("texts")
  service_lower <- service
  if (!is.null(max_output_tokens)) max_output_tokens <- as.integer(max_output_tokens)

  custom_provider_cfg <- .genflow_get_custom_provider(service)

  model_is_empty <- is.null(model) ||
    !length(model) ||
    is.na(model[[1]]) ||
    !nzchar(trimws(as.character(model[[1]])))
  if (identical(service_lower, "hf") &&
      (isTRUE(model_was_default) || model_is_empty || identical(as.character(model[[1]]), "gpt-5-mini"))) {
    model <- .HF_TEXT_DEFAULT_MODEL
  }
  if (identical(service_lower, "gemini") &&
      (isTRUE(model_was_default) || model_is_empty ||
       identical(as.character(model[[1]]), "gpt-5-mini"))) {
    model <- .gemini_resolve_model(NULL)
  }
  if (identical(service_lower, "qwencloud") &&
      (isTRUE(model_was_default) || model_is_empty ||
       identical(as.character(model[[1]]), "gpt-5-mini"))) {
    model <- .qwencloud_resolve_model(NULL)
  }
  if(length(paths)) {
    match <- gen_model_match(service,model,"text.generate",names(paths))
    if(!match$compatible) stop(match$reason,call.=FALSE)
    attachments <- .gen_text_attachments(paths,service,timeout_api)
  }
  if (!is.null(custom_provider_cfg)) {
    model <- .custom_openai_provider_resolve_model(custom_provider_cfg, model, timeout_secs = timeout_api)
  } else {
    resolver <- .genflow_provider_registry()[[service]]$model_resolver
    if (!is.null(resolver)) {
      args <- list(model = model)
      if (service != "gemini") args$timeout_secs <- timeout_api
      if (service %in% c("ollama", "llamacpp", "unsloth")) args["base_url"] <- list(base_url)
      model <- do.call(get(resolver, envir = asNamespace("genflow")), args)
    }
  }
  temp_v <- temp
  reasoning_v <- reasoning

  if (is.null(tools)) {
    tools_flag <- FALSE
    tools_payload <- NULL
  } else if (is.logical(tools)) {
    if (length(tools) != 1L || is.na(tools)) {
      stop("`tools` must be one TRUE/FALSE value, a list, or valid JSON.", call. = FALSE)
    }
    tools_flag <- isTRUE(tools)
    tools_payload <- if (tools_flag) my_tools else NULL
  } else {
    tools_flag <- TRUE
    tools_payload <- tools
  }
  if (tools_flag) {
    tools_payload <- .text_normalize_tools_payload(
      tools_payload,
      argument = if (isTRUE(tools)) "`my_tools`" else "`tools`"
    )
    if (is.null(tools_payload)) {
      stop("`tools = TRUE` requires serializable tool definitions in `my_tools`.", call. = FALSE)
    }
  }

  plugins_payload <- NULL
  if (!is.null(plugins)) {
    candidate <- plugins
    if (is.character(candidate) && length(candidate) == 1) {
      parsed <- tryCatch(fromJSON(candidate, simplifyVector = FALSE), error = function(e) NULL)
      if (!is.null(parsed)) {
        candidate <- parsed
      } else {
        stop("`plugins` must be a list or valid JSON describing plugins.", call. = FALSE)
      }
    }
    if (!is.list(candidate)) {
      stop("`plugins` must be a list or valid JSON describing plugins.", call. = FALSE)
    }
    plugins_payload <- candidate
  }

  prompt <- .genflow_prepare_prompt(context, add)
  tokens_sent <- tryCatch(.estimate_tokens(prompt), error = function(e) NA_integer_)

  # Wrapper that dispatches to provider-specific functions.
  .do_call <- function(service, prompt, model, temp_v, reasoning, add_img, tools,
                       my_tools, plugins, timeout_api, base_url) {
    custom_cfg <- .genflow_get_custom_provider(service)
    if (!is.null(custom_cfg)) {
      return(.gen_txt_custom_openai_provider(
        provider_cfg = custom_cfg,
        prompt = prompt,
        model = model,
        temp_v = temp_v,
        reasoning = reasoning,
        add_img = add_img,
        tools = tools,
        my_tools = my_tools,
        plugins = plugins,
        timeout_secs = timeout_api,
        model_options = model_options
      ))
    }
    spec <- .genflow_provider_registry()[[service]]
    if (is.null(spec$text_function)) return(.genflow_provider_failure(paste0("SERVICE_NOT_IMPLEMENTED: ", service)))
    args <- list(prompt = prompt, model = model, temp_v = temp_v, reasoning = reasoning,
                 add_img = add_img, tools = tools, my_tools = my_tools,
                 plugins = plugins, timeout_secs = timeout_api)
    if (service %in% c("ollama", "llamacpp", "unsloth")) args["base_url"] <- list(base_url)
    if (!is.null(max_output_tokens)) args$max_output_tokens <- max_output_tokens
    if (length(attachments)) args$attachments <- attachments
    if (length(model_options)) args$model_options <- model_options
    do.call(get(spec$text_function, envir = asNamespace("genflow")), args)

  }

  sent_at <- Sys.time()
  attempts <- 0L
  invoke <- function() {
    remaining <- if (is.null(retry_deadline)) Inf else
      retry_deadline - as.numeric(difftime(Sys.time(), sent_at, units = "secs"))
    if (remaining <= 0) return(.genflow_provider_failure("DEADLINE_EXCEEDED", retryable = FALSE))
    attempts <<- attempts + 1L
    tryCatch(.genflow_provider_result(.do_call(
      service, prompt, model, temp_v, reasoning_v, add_img, tools_flag,
      tools_payload, plugins_payload, min(timeout_api, remaining), base_url
    )), error = function(e) .genflow_provider_failure(if (!is.null(e$diagnostic)) e else paste0("HTTR_ERRORR: ", conditionMessage(e))))
  }
  provider_result <- invoke()
  retryable <- function(result) !is.null(result$error) &&
    (identical(result$error$code, "EMPTY_OR_NULL_RESPONSE") ||
     identical(result$error$code, "HF_MODEL_LOADING"))
  if (isTRUE(null_repeat)) {
    for (delay in retry_delays) {
      if (!retryable(provider_result)) break
      elapsed <- as.numeric(difftime(Sys.time(), sent_at, units = "secs"))
      if (!is.null(retry_deadline) && elapsed + delay >= retry_deadline) break
      .text_retry_sleep(delay)
      provider_result <- invoke()
    }
  }
  duration_response <- as.numeric(difftime(Sys.time(), sent_at, units = "secs"))
  error <- provider_result$error
  response_value <- if (is.null(error)) provider_result$value else error$message
  status <- if (is.null(error)) "SUCCESS" else "ERROR"
  tokens_received <- if (is.null(error)) tryCatch(
    .estimate_tokens(if (is.character(response_value)) response_value else
      jsonlite::toJSON(response_value, auto_unbox = TRUE)), error = function(e) NA_integer_
  ) else NA_integer_
  label_base <- label %||% substr(gsub("[^A-Za-z0-9_.-]", "_", deparse(substitute(context))), 1, 50)
  label_cat <- .sanitize_filename(label_base)
  saved_file <- NA_character_
  persistence <- list(status = "not_requested", path = NULL)
  if (isTRUE(persist)) {
    persistence <- tryCatch({
      saved_file <- .save_response(response_value, context, res_context, label_base,
        label_cat, service, model, temp_v, duration_response, directory, status,
        tokens_sent, tokens_received)
      .genflow_persistence(saved_file)
    }, error = function(e) .genflow_persistence(error = e))
  }
  result <- list(response_value = response_value, label = label_base, label_cat = label_cat,
                service = service, model = model, temp = temp_v, duration = duration_response,
                status_api = status, status_msg = if (is.null(error)) "OK" else error$message,
                tokens_sent = tokens_sent, tokens_received = tokens_received,
                saved_file = saved_file, attempts = attempts)
  result <- .genflow_merge_fields(result, provider_result$metadata)
  if (!is.null(parameter_schema)) result$parameters <- list(model_options = model_options, parameter_schema = parameter_schema)
  .genflow_complete_result(result, inference_status = status, persistence = persistence, error = error)
  }, error = .gen_boundary_error)
}

#' @rdname gen_txt
#' @method gen_txt genflow_agent
#' @details For a `genflow_agent`, supply `context_override` through `...` to
#'   replace the saved context for one call.
#' @export
gen_txt.genflow_agent <- function(context, ...) {
  withCallingHandlers({
  agent <- context
  overrides <- list(...)
  formals_default <- formals(gen_txt.default)
  agent_args <- .genflow_prepare_agent_args(
    agent = agent,
    overrides = overrides,
    target_formals = formals_default,
    required = "context",
    override_aliases = c(context_override = "context"),
    override_label = "gen_txt()"
  )
  do.call(gen_txt.default, agent_args, quote = TRUE)
  }, error = .gen_boundary_error)
}
