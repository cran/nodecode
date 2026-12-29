#' Construct a Chat Message or Function Tool Definition
#'
#' Helper constructors producing OpenAI-compatible message and function-tool
#' lists for [nodecode_chat()], [nodecode_chat_stream()], and
#' [nodecode_conversation()].
#'
#' @param role Character scalar role: `"system"`, `"user"`, `"assistant"`, or
#'   `"tool"`.
#' @param content Character scalar (or multimodal content list) for the message.
#' @param name Optional participant or tool name.
#' @param tool_call_id Optional tool call ID when `role = "tool"`.
#' @param tool_calls Optional list of tool call objects when `role = "assistant"`.
#' @param description Character scalar describing what a tool does.
#' @param parameters Optional JSON Schema list describing tool parameters.
#'
#' @return A named list suitable for JSON serialization.
#' @export
#' @examples
#' msg <- nodecode_message("user", "Summarize CVE-2026-0001 mitigation steps.")
#' tool <- nodecode_tool(
#'   name = "lookup_port",
#'   description = "Look up standard service name for a TCP port.",
#'   parameters = list(
#'     type = "object",
#'     properties = list(port = list(type = "integer")),
#'     required = list("port")
#'   )
#' )
#' str(msg)
#' str(tool)
nodecode_message <- function(role,
                             content = "",
                             name = NULL,
                             tool_call_id = NULL,
                             tool_calls = NULL) {
  role <- trimws(as_scalar_chr(role, ""))
  if (!nzchar(role)) {
    stop("`role` must be a non-empty character scalar.", call. = FALSE)
  }
  msg <- list(role = role, content = content)
  if (!is.null(name)) msg$name <- as_scalar_chr(name)
  if (!is.null(tool_call_id)) msg$tool_call_id <- as_scalar_chr(tool_call_id)
  if (!is.null(tool_calls)) msg$tool_calls <- tool_calls
  msg
}

#' @rdname nodecode_message
#' @export
nodecode_tool <- function(name, description, parameters = NULL) {
  name <- trimws(as_scalar_chr(name, ""))
  if (!nzchar(name)) {
    stop("`name` must be a non-empty character scalar.", call. = FALSE)
  }
  fn <- list(
    name = name,
    description = as_scalar_chr(description, "")
  )
  if (!is.null(parameters)) {
    fn$parameters <- parameters
  }
  list(type = "function", `function` = fn)
}

normalize_messages <- function(messages, system = NULL) {
  out <- list()
  if (!is.null(system) && nzchar(as_scalar_chr(system, ""))) {
    out[[length(out) + 1L]] <- nodecode_message("system", as_scalar_chr(system))
  }
  if (is.character(messages) && length(messages) == 1L) {
    out[[length(out) + 1L]] <- nodecode_message("user", messages)
    return(out)
  }
  if (is.list(messages) && !is.null(messages$role)) {
    out[[length(out) + 1L]] <- messages
    return(out)
  }
  if (!is.list(messages) || length(messages) == 0L) {
    stop("`messages` must be a character prompt or a non-empty list of messages.", call. = FALSE)
  }
  for (m in messages) {
    if (!is.list(m) || is.null(m$role)) {
      stop("Each element of `messages` must be a list with a `role` field.", call. = FALSE)
    }
    out[[length(out) + 1L]] <- m
  }
  out
}

build_chat_payload <- function(messages,
                               model = NODECODE_MODEL_CYBER_V1,
                               system = NULL,
                               stream = FALSE,
                               max_tokens = NULL,
                               temperature = NULL,
                               top_p = NULL,
                               stop = NULL,
                               tools = NULL,
                               tool_choice = NULL,
                               response_format = NULL,
                               seed = NULL,
                               stream_options = NULL,
                               extra_body = NULL) {
  payload <- list(
    model = if (nzchar(as_scalar_chr(model, ""))) model else NODECODE_MODEL_CYBER_V1,
    messages = normalize_messages(messages, system = system),
    stream = isTRUE(stream)
  )
  if (!is.null(max_tokens)) payload$max_tokens <- as.integer(max_tokens)
  if (!is.null(temperature)) payload$temperature <- as.numeric(temperature)
  if (!is.null(top_p)) payload$top_p <- as.numeric(top_p)
  if (!is.null(stop)) payload$stop <- if (length(stop) == 1L) as_scalar_chr(stop) else as.list(as.character(stop))
  if (!is.null(tools)) payload$tools <- tools
  if (!is.null(tool_choice)) payload$tool_choice <- tool_choice
  if (!is.null(response_format)) payload$response_format <- response_format
  if (!is.null(seed)) payload$seed <- as.integer(seed)
  if (!is.null(stream_options)) payload$stream_options <- stream_options
  if (is.list(extra_body) && length(extra_body) > 0L) {
    for (nm in names(extra_body)) {
      payload[[nm]] <- extra_body[[nm]]
    }
  }
  payload
}

as_chat_response <- function(raw) {
  structure(
    list(
      id = as_scalar_chr(raw$id, ""),
      object = as_scalar_chr(raw$object, "chat.completion"),
      created = as_scalar_int(raw$created, NA_integer_),
      model = as_scalar_chr(raw$model, ""),
      choices = if (is.list(raw$choices)) raw$choices else list(),
      usage = if (is.list(raw$usage)) raw$usage else NULL,
      raw = raw
    ),
    class = "nodecode_chat_response"
  )
}

#' Send a Chat Completion Request to the Nodecode API
#'
#' Calls `POST /v1/chat/completions` using Cyber v1 ([NODECODE_MODEL_CYBER_V1])
#' by default. Cyber v1 reasons before answering, and `max_tokens` covers both
#' reasoning and final output tokens.
#'
#' @param client A [nodecode_client()] instance.
#' @param messages Either a single character user prompt or a list of message
#'   lists created with [nodecode_message()].
#' @param model Character scalar model ID (defaults to [NODECODE_MODEL_CYBER_V1]).
#' @param system Optional character scalar prepended as a `"system"` message.
#' @param max_tokens Optional integer maximum tokens (covers reasoning + answer).
#' @param temperature Optional numeric sampling temperature.
#' @param top_p Optional numeric nucleus sampling threshold.
#' @param stop Optional character vector of stop sequences.
#' @param tools Optional list of tool schemas created with [nodecode_tool()].
#' @param tool_choice Optional tool selection directive (`"auto"`, `"none"`,
#'   `"required"`, or a tool object).
#' @param response_format Optional structured output schema list.
#' @param seed Optional integer random seed.
#' @param extra_body Optional named list of extra JSON body fields merged into
#'   the request payload.
#'
#' @return An object of S3 class `"nodecode_chat_response"`. Extract fields
#'   with [nodecode_text()], [nodecode_reasoning()], [nodecode_tool_calls()],
#'   and [nodecode_token_usage()].
#' @export
#' @examples
#' if (nzchar(Sys.getenv("NODECODE_API_KEY"))) {
#'   client <- nodecode_client()
#'   resp <- nodecode_chat(client, "Explain TCP SYN scanning in two bullets.", max_tokens = 400L)
#'   cat(nodecode_text(resp), "\n")
#' }
nodecode_chat <- function(client,
                          messages,
                          model = NODECODE_MODEL_CYBER_V1,
                          system = NULL,
                          max_tokens = NULL,
                          temperature = NULL,
                          top_p = NULL,
                          stop = NULL,
                          tools = NULL,
                          tool_choice = NULL,
                          response_format = NULL,
                          seed = NULL,
                          extra_body = NULL) {
  payload <- build_chat_payload(
    messages = messages,
    model = model,
    system = system,
    stream = FALSE,
    max_tokens = max_tokens,
    temperature = temperature,
    top_p = top_p,
    stop = stop,
    tools = tools,
    tool_choice = tool_choice,
    response_format = response_format,
    seed = seed,
    extra_body = extra_body
  )
  raw <- client_request_json(client, "POST", "/chat/completions", payload = payload)
  as_chat_response(raw)
}

#' Extract Content, Reasoning, Tool Calls, or Usage from a Chat Response
#'
#' Accessor helpers for `"nodecode_chat_response"` objects returned by
#' [nodecode_chat()] and [nodecode_chat_stream()].
#'
#' @param response A `"nodecode_chat_response"` object.
#' @param choice Integer scalar 1-based choice index (default `1L`).
#'
#' @return
#' - `nodecode_text()`: Character scalar assistant content (empty string if absent).
#' - `nodecode_reasoning()`: Character scalar reasoning trace (`reasoning_content`
#'   or `reasoning`, empty string if absent).
#' - `nodecode_tool_calls()`: List of tool call objects (empty list if none).
#' - `nodecode_token_usage()`: Named list of token usage counts (or `NULL`).
#' @export
#' @examples
#' mock_client <- nodecode_client(
#'   api_key = "test",
#'   transport = function(req) {
#'     list(
#'       status = 200L,
#'       headers = list(),
#'       body = charToRaw(paste0(
#'         '{"id":"cmpl_1","model":"nodecode-cyber-v1",',
#'         '"choices":[{"index":0,"finish_reason":"stop",',
#'         '"message":{"role":"assistant","reasoning_content":"Check headers.",',
#'         '"content":"Set Strict-Transport-Security."}}],',
#'         '"usage":{"prompt_tokens":120,"completion_tokens":18}}'
#'       ))
#'     )
#'   }
#' )
#' resp <- nodecode_chat(mock_client, "HSTS advice?")
#' nodecode_reasoning(resp)
#' nodecode_text(resp)
nodecode_text <- function(response, choice = 1L) {
  if (!inherits(response, "nodecode_chat_response")) {
    stop("`response` must be a `nodecode_chat_response`.", call. = FALSE)
  }
  if (length(response$choices) < choice) {
    return("")
  }
  msg <- response$choices[[choice]]$message
  if (is.list(msg)) as_scalar_chr(msg$content, "") else ""
}

#' @rdname nodecode_text
#' @export
nodecode_reasoning <- function(response, choice = 1L) {
  if (!inherits(response, "nodecode_chat_response")) {
    stop("`response` must be a `nodecode_chat_response`.", call. = FALSE)
  }
  if (length(response$choices) < choice) {
    return("")
  }
  msg <- response$choices[[choice]]$message
  if (!is.list(msg)) {
    return("")
  }
  val <- as_scalar_chr(msg$reasoning_content, "")
  if (!nzchar(val)) {
    val <- as_scalar_chr(msg$reasoning, "")
  }
  val
}

#' @rdname nodecode_text
#' @export
nodecode_tool_calls <- function(response, choice = 1L) {
  if (!inherits(response, "nodecode_chat_response")) {
    stop("`response` must be a `nodecode_chat_response`.", call. = FALSE)
  }
  if (length(response$choices) < choice) {
    return(list())
  }
  msg <- response$choices[[choice]]$message
  if (is.list(msg) && is.list(msg$tool_calls)) msg$tool_calls else list()
}

#' @rdname nodecode_text
#' @export
nodecode_token_usage <- function(response) {
  if (!inherits(response, "nodecode_chat_response")) {
    stop("`response` must be a `nodecode_chat_response`.", call. = FALSE)
  }
  response$usage
}

#' @export
print.nodecode_chat_response <- function(x, ...) {
  txt <- nodecode_text(x)
  reas <- nodecode_reasoning(x)
  tc <- nodecode_tool_calls(x)
  cat("<nodecode_chat_response> model=", x$model, "\n", sep = "")
  if (is.list(x$usage)) {
    cached <- if (is.list(x$usage$prompt_tokens_details)) {
      as_scalar_int(x$usage$prompt_tokens_details$cached_tokens, 0L)
    } else {
      0L
    }
    cat(sprintf(
      "  tokens: prompt=%d (cached=%d), completion=%d\n",
      as_scalar_int(x$usage$prompt_tokens, 0L),
      cached,
      as_scalar_int(x$usage$completion_tokens, 0L)
    ))
  }
  if (nzchar(reas)) {
    cat("  reasoning:", nchar(reas), "chars\n")
  }
  if (length(tc) > 0L) {
    cat("  tool_calls:", length(tc), "\n")
  }
  preview <- if (nchar(txt) > 160L) paste0(substr(txt, 1L, 157L), "...") else txt
  cat("  content:", preview, "\n")
  invisible(x)
}

#' Parse Server-Sent Events ('SSE') Stream Text
#'
#' Decodes standard `text/event-stream` lines into parsed JSON event objects,
#' ignoring SSE comments (`:keep-alive`) and stopping at `[DONE]`.
#'
#' @param text Character scalar containing raw SSE text.
#'
#' @return A list of parsed JSON objects (one per non-`[DONE]` SSE event).
#' @export
#' @examples
#' sse <- paste(
#'   ": keepalive",
#'   'data: {"id":"c1","choices":[{"index":0,"delta":{"content":"Hi"}}]}',
#'   "",
#'   "data: [DONE]",
#'   "",
#'   sep = "\n"
#' )
#' events <- nodecode_parse_sse(sse)
#' length(events)
nodecode_parse_sse <- function(text) {
  text <- as_scalar_chr(text, "")
  if (!nzchar(text)) {
    return(list())
  }
  lines <- strsplit(gsub("\r\n", "\n", text, fixed = TRUE), "\n", fixed = TRUE)[[1L]]
  events <- list()
  data_lines <- character(0)

  flush_event <- function() {
    if (length(data_lines) == 0L) {
      return(FALSE)
    }
    payload <- trimws(paste(data_lines, collapse = "\n"))
    data_lines <<- character(0)
    if (!nzchar(payload)) {
      return(FALSE)
    }
    if (identical(payload, "[DONE]")) {
      return(TRUE)
    }
    parsed <- tryCatch(
      jsonlite::fromJSON(payload, simplifyVector = FALSE),
      error = function(e) NULL
    )
    if (!is.null(parsed)) {
      events[[length(events) + 1L]] <<- parsed
    }
    FALSE
  }

  for (ln in lines) {
    if (!nzchar(ln)) {
      if (flush_event()) break
      next
    }
    if (startsWith(ln, ":")) {
      next
    }
    if (startsWith(ln, "data:")) {
      val <- substring(ln, 6L)
      if (startsWith(val, " ")) {
        val <- substring(val, 2L)
      }
      data_lines <- c(data_lines, val)
    }
  }
  if (length(data_lines) > 0L) {
    flush_event()
  }
  events
}

#' Stream a Chat Completion via Server-Sent Events ('SSE')
#'
#' Sends a streaming `POST /v1/chat/completions` request (`stream = TRUE`),
#' invokes `callback(chunk)` for each decoded SSE chunk as it arrives, and
#' returns an assembled `"nodecode_chat_response"` combining streamed content,
#' reasoning trace, tool calls, and final token usage.
#'
#' @inheritParams nodecode_chat
#' @param callback Optional function `function(chunk)` called once per decoded
#'   SSE JSON chunk.
#' @param include_usage Logical scalar; if `TRUE` (default), sets
#'   `stream_options = list(include_usage = TRUE)`.
#'
#' @return An assembled object of S3 class `"nodecode_chat_response"`.
#' @export
#' @examples
#' if (nzchar(Sys.getenv("NODECODE_API_KEY"))) {
#'   client <- nodecode_client()
#'   resp <- nodecode_chat_stream(
#'     client,
#'     "List three SSH hardening checks.",
#'     max_tokens = 300L,
#'     callback = function(ch) {
#'       txt <- ch$choices[[1L]]$delta$content
#'       if (!is.null(txt)) cat(txt)
#'     }
#'   )
#' }
nodecode_chat_stream <- function(client,
                                 messages,
                                 callback = NULL,
                                 model = NODECODE_MODEL_CYBER_V1,
                                 system = NULL,
                                 max_tokens = NULL,
                                 temperature = NULL,
                                 top_p = NULL,
                                 stop = NULL,
                                 tools = NULL,
                                 tool_choice = NULL,
                                 response_format = NULL,
                                 seed = NULL,
                                 include_usage = TRUE,
                                 extra_body = NULL) {
  client <- assert_client(client)
  if (!is.null(callback) && !is.function(callback)) {
    stop("`callback` must be NULL or a function.", call. = FALSE)
  }

  stream_options <- if (isTRUE(include_usage)) list(include_usage = TRUE) else NULL
  payload <- build_chat_payload(
    messages = messages,
    model = model,
    system = system,
    stream = TRUE,
    max_tokens = max_tokens,
    temperature = temperature,
    top_p = top_p,
    stop = stop,
    tools = tools,
    tool_choice = tool_choice,
    response_format = response_format,
    seed = seed,
    stream_options = stream_options,
    extra_body = extra_body
  )

  url <- paste0(client$base_url, "/chat/completions")
  body_raw <- to_json_bytes(payload)
  hdrs <- build_client_headers(
    client,
    accept = "text/event-stream",
    has_body = TRUE
  )

  state <- new.env(parent = emptyenv())
  state$buffer <- ""
  state$data_lines <- character(0)
  state$done <- FALSE
  state$id <- ""
  state$created <- NA_integer_
  state$model <- model
  state$content <- character(0)
  state$reasoning <- character(0)
  state$finish_reason <- NULL
  state$usage <- NULL
  state$tool_calls <- list()
  state$raw_chunks <- list()
  state$error_bytes <- raw(0)

  process_chunk <- function(ev) {
    state$raw_chunks[[length(state$raw_chunks) + 1L]] <- ev
    if (!is.null(ev$id) && !nzchar(state$id)) state$id <- as_scalar_chr(ev$id, "")
    if (!is.null(ev$created) && is.na(state$created)) state$created <- as_scalar_int(ev$created, NA_integer_)
    if (!is.null(ev$model) && nzchar(as_scalar_chr(ev$model, ""))) state$model <- as_scalar_chr(ev$model, state$model)
    if (is.list(ev$usage)) state$usage <- ev$usage

    if (is.list(ev$choices) && length(ev$choices) > 0L) {
      ch <- ev$choices[[1L]]
      if (!is.null(ch$finish_reason)) {
        state$finish_reason <- as_scalar_chr(ch$finish_reason, "")
      }
      delta <- ch$delta
      if (is.list(delta)) {
        if (!is.null(delta$content)) {
          state$content <- c(state$content, as_scalar_chr(delta$content, ""))
        }
        r_piece <- as_scalar_chr(delta$reasoning_content, "")
        if (!nzchar(r_piece)) {
          r_piece <- as_scalar_chr(delta$reasoning, "")
        }
        if (nzchar(r_piece)) {
          state$reasoning <- c(state$reasoning, r_piece)
        }
        if (is.list(delta$tool_calls)) {
          for (tc in delta$tool_calls) {
            idx <- as_scalar_int(tc$index, 0L) + 1L
            key <- as.character(idx)
            cur <- state$tool_calls[[key]]
            if (is.null(cur)) {
              cur <- list(
                id = "",
                type = "function",
                `function` = list(name = "", arguments = "")
              )
            }
            if (!is.null(tc$id) && nzchar(as_scalar_chr(tc$id, ""))) cur$id <- as_scalar_chr(tc$id, "")
            if (!is.null(tc$type) && nzchar(as_scalar_chr(tc$type, ""))) cur$type <- as_scalar_chr(tc$type, "function")
            if (is.list(tc[["function"]])) {
              fn <- tc[["function"]]
              if (!is.null(fn$name)) cur[["function"]]$name <- paste0(cur[["function"]]$name, as_scalar_chr(fn$name, ""))
              if (!is.null(fn$arguments)) cur[["function"]]$arguments <- paste0(cur[["function"]]$arguments, as_scalar_chr(fn$arguments, ""))
            }
            state$tool_calls[[key]] <- cur
          }
        }
      }
    }
    if (is.function(callback)) {
      callback(ev)
    }
  }

  flush_sse <- function() {
    if (length(state$data_lines) == 0L) {
      return(invisible(NULL))
    }
    ev_txt <- trimws(paste(state$data_lines, collapse = "\n"))
    state$data_lines <- character(0)
    if (!nzchar(ev_txt)) {
      return(invisible(NULL))
    }
    if (identical(ev_txt, "[DONE]")) {
      state$done <- TRUE
      return(invisible(NULL))
    }
    ev <- tryCatch(
      jsonlite::fromJSON(ev_txt, simplifyVector = FALSE),
      error = function(e) NULL
    )
    if (is.list(ev)) {
      process_chunk(ev)
    }
    invisible(NULL)
  }

  on_raw_chunk <- function(x) {
    if (length(x) == 0L) {
      return(invisible(NULL))
    }
    state$error_bytes <- c(state$error_bytes, x)
    txt <- gsub("\r\n", "\n", rawToChar(x), fixed = TRUE)
    state$buffer <- paste0(state$buffer, txt)
    repeat {
      pos <- regexpr("\n", state$buffer, fixed = TRUE)[[1L]]
      if (pos < 0L) break
      ln <- substr(state$buffer, 1L, pos - 1L)
      state$buffer <- substring(state$buffer, pos + 1L)
      if (!nzchar(ln)) {
        flush_sse()
        if (isTRUE(state$done)) break
      } else if (startsWith(ln, ":")) {
        next
      } else if (startsWith(ln, "data:")) {
        val <- substring(ln, 6L)
        if (startsWith(val, " ")) val <- substring(val, 2L)
        state$data_lines <- c(state$data_lines, val)
      }
    }
    invisible(NULL)
  }

  if (is.function(client$transport)) {
    req <- list(
      url = url,
      method = "POST",
      headers = hdrs,
      body = body_raw,
      timeout = client$timeout,
      stream = TRUE,
      on_chunk = on_raw_chunk
    )
    resp <- tryCatch(
      client$transport(req),
      error = function(e) {
        stop(new_nodecode_transport_error(conditionMessage(e), url = url, cause = e))
      }
    )
    status <- as.integer(resp$status)
    req_id <- extract_header(resp$headers, "x-request-id")
    if (status < 200L || status >= 300L) {
      err_body <- if (!is.null(resp$body)) resp$body else state$error_bytes
      stop(decode_api_error(status, err_body, request_id = req_id))
    }
    if (!is.null(resp$body) && length(state$raw_chunks) == 0L) {
      b <- if (is.raw(resp$body)) resp$body else charToRaw(as_scalar_chr(resp$body, ""))
      on_raw_chunk(b)
    }
  } else {
    h <- curl::new_handle()
    curl::handle_setheaders(h, .list = hdrs)
    curl::handle_setopt(
      h,
      customrequest = "POST",
      postfields = body_raw,
      postfieldsize = length(body_raw),
      timeout = as.integer(ceiling(client$timeout))
    )
    res <- tryCatch(
      curl::curl_fetch_stream(url, fun = on_raw_chunk, handle = h),
      error = function(e) {
        stop(new_nodecode_transport_error(conditionMessage(e), url = url, cause = e))
      }
    )
    status <- as.integer(res$status_code)
    req_id <- extract_header(res$headers, "x-request-id")
    if (status < 200L || status >= 300L) {
      stop(decode_api_error(status, state$error_bytes, request_id = req_id))
    }
  }

  if (nzchar(state$buffer)) {
    on_raw_chunk(charToRaw("\n"))
  }
  flush_sse()

  tool_calls_out <- unname(state$tool_calls)
  msg <- list(
    role = "assistant",
    content = paste(state$content, collapse = "")
  )
  if (length(state$reasoning) > 0L) {
    msg$reasoning_content <- paste(state$reasoning, collapse = "")
  }
  if (length(tool_calls_out) > 0L) {
    msg$tool_calls <- tool_calls_out
  }

  as_chat_response(list(
    id = state$id,
    object = "chat.completion",
    created = state$created,
    model = state$model,
    choices = list(list(
      index = 0L,
      finish_reason = state$finish_reason,
      message = msg
    )),
    usage = state$usage,
    chunks = state$raw_chunks
  ))
}

#' Multi-Turn Conversation State with Prefix-Cache Tracking
#'
#' Creates and advances an immutable multi-turn conversation object that
#' preserves message prefixes for Cyber v1 prompt caching and accumulates token
#' and cache usage across turns.
#'
#' @param client A [nodecode_client()] instance.
#' @param model Character scalar model ID (defaults to [NODECODE_MODEL_CYBER_V1]).
#' @param system Optional system prompt string.
#' @param conv A `"nodecode_conversation"` object.
#' @param prompt Character scalar user message for the next turn.
#' @param stream Logical scalar; if `TRUE`, uses [nodecode_chat_stream()].
#' @param callback Optional streaming callback passed to [nodecode_chat_stream()].
#' @param ... Additional arguments forwarded to [nodecode_chat()] or
#'   [nodecode_chat_stream()].
#'
#' @return An object of S3 class `"nodecode_conversation"` containing `client`,
#'   `model`, `messages`, `turns`, `last_response`, and `total_usage`.
#' @export
#' @examples
#' client <- nodecode_client(api_key = "")
#' conv <- nodecode_conversation(client, system = "Be concise.")
#' print(conv)
nodecode_conversation <- function(client,
                                  model = NODECODE_MODEL_CYBER_V1,
                                  system = NULL) {
  client <- assert_client(client)
  msgs <- list()
  if (!is.null(system) && nzchar(as_scalar_chr(system, ""))) {
    msgs[[1L]] <- nodecode_message("system", as_scalar_chr(system))
  }
  structure(
    list(
      client = client,
      model = model,
      messages = msgs,
      turns = 0L,
      last_response = NULL,
      total_usage = list(
        prompt_tokens = 0,
        cached_tokens = 0,
        completion_tokens = 0
      )
    ),
    class = "nodecode_conversation"
  )
}

#' @rdname nodecode_conversation
#' @export
nodecode_turn <- function(conv, prompt, stream = FALSE, callback = NULL, ...) {
  if (!inherits(conv, "nodecode_conversation")) {
    stop("`conv` must be a `nodecode_conversation`.", call. = FALSE)
  }
  user_msg <- nodecode_message("user", as_scalar_chr(prompt, ""))
  next_msgs <- c(conv$messages, list(user_msg))

  resp <- if (isTRUE(stream)) {
    nodecode_chat_stream(
      client = conv$client,
      messages = next_msgs,
      callback = callback,
      model = conv$model,
      ...
    )
  } else {
    nodecode_chat(
      client = conv$client,
      messages = next_msgs,
      model = conv$model,
      ...
    )
  }

  asst_msg <- nodecode_message(
    role = "assistant",
    content = nodecode_text(resp),
    tool_calls = if (length(nodecode_tool_calls(resp)) > 0L) nodecode_tool_calls(resp) else NULL
  )
  next_msgs <- c(next_msgs, list(asst_msg))

  tot <- conv$total_usage
  u <- resp$usage
  if (is.list(u)) {
    tot$prompt_tokens <- tot$prompt_tokens + as_scalar_num(u$prompt_tokens, 0)
    tot$completion_tokens <- tot$completion_tokens + as_scalar_num(u$completion_tokens, 0)
    c_tok <- if (is.list(u$prompt_tokens_details)) {
      as_scalar_num(u$prompt_tokens_details$cached_tokens, 0)
    } else {
      as_scalar_num(u$cached_tokens, 0)
    }
    tot$cached_tokens <- tot$cached_tokens + c_tok
  }

  conv$messages <- next_msgs
  conv$turns <- conv$turns + 1L
  conv$last_response <- resp
  conv$total_usage <- tot
  conv
}

#' @export
print.nodecode_conversation <- function(x, ...) {
  est <- nodecode_estimate_cost(x)
  cat("<nodecode_conversation> model=", x$model, " turns=", x$turns, "\n", sep = "")
  cat(sprintf(
    "  tokens: prompt=%.0f (cached=%.0f), completion=%.0f\n",
    x$total_usage$prompt_tokens,
    x$total_usage$cached_tokens,
    x$total_usage$completion_tokens
  ))
  if (!is.na(est$cache_hit_rate)) {
    cat(sprintf("  cache_hit_rate: %.1f%% | est_cost: $%.5f\n",
                100 * est$cache_hit_rate, est$total_usd))
  }
  invisible(x)
}
