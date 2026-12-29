#' Streamable HTTP 'Model Context Protocol' ('MCP') Client
#'
#' JSON-RPC 2.0 client for Streamable HTTP 'MCP' servers, targeting
#' `https://nodecode.ai/mcp` ([NODECODE_MCP_URL]) by default. Supports both
#' `application/json` and `text/event-stream` responses, `Mcp-Session-Id`
#' propagation, and optional Bearer authentication.
#'
#' @param url Character scalar MCP endpoint URL (defaults to [NODECODE_MCP_URL]).
#' @param api_key Optional Bearer API key (`sk-nc-...`). Unlike [nodecode_client()],
#'   defaults to `""` unless explicitly passed so public MCP discovery methods
#'   such as `list_models` can run unauthenticated.
#' @param client_name Character scalar `clientInfo.name` sent during `initialize`.
#' @param client_version Character scalar `clientInfo.version` (defaults to the
#'   installed `nodecode` package version).
#' @param protocol_version Character scalar MCP protocol revision (default
#'   `"2025-03-26"`).
#' @param timeout Numeric scalar timeout in seconds (default `30`).
#' @param headers Optional named list of extra HTTP headers.
#' @param transport Optional transport function `function(req)` for offline tests.
#' @param mcp A `"nodecode_mcp_client"` object.
#' @param method Character scalar JSON-RPC method name.
#' @param params Optional named list of JSON-RPC params.
#' @param name Character scalar MCP tool name for `nodecode_mcp_call_tool()`.
#' @param arguments Named list of tool arguments for `nodecode_mcp_call_tool()`.
#'
#' @return
#' - `nodecode_mcp_client()`: An S3 `"nodecode_mcp_client"` object.
#' - `nodecode_mcp_request()`, `nodecode_mcp_initialize()`,
#'   `nodecode_mcp_list_tools()`, `nodecode_mcp_call_tool()`: The decoded
#'   JSON-RPC `result` list.
#' - `nodecode_mcp_notify()`: Invisibly returns `NULL`.
#' @export
#' @examples
#' mcp <- nodecode_mcp_client()
#' print(mcp)
nodecode_mcp_client <- function(url = NODECODE_MCP_URL,
                                api_key = "",
                                client_name = "nodecode-r",
                                client_version = NULL,
                                protocol_version = "2025-03-26",
                                timeout = 30,
                                headers = list(),
                                transport = NULL) {
  if (is.null(client_version)) {
    client_version <- tryCatch(
      as.character(utils::packageVersion("nodecode")),
      error = function(e) "0.1.0"
    )
  }
  state <- new.env(parent = emptyenv())
  state$session_id <- ""
  state$next_id <- 0L

  structure(
    list(
      url = trimws(as_scalar_chr(url, NODECODE_MCP_URL)),
      api_key = trimws(as_scalar_chr(api_key, "")),
      client_name = as_scalar_chr(client_name, "nodecode-r"),
      client_version = as_scalar_chr(client_version, "0.1.0"),
      protocol_version = as_scalar_chr(protocol_version, "2025-03-26"),
      timeout = as.numeric(timeout),
      headers = if (is.list(headers)) headers else list(),
      transport = transport,
      state = state
    ),
    class = "nodecode_mcp_client"
  )
}

#' @export
print.nodecode_mcp_client <- function(x, ...) {
  cat("<nodecode_mcp_client>\n")
  cat("  url:       ", x$url, "\n", sep = "")
  cat("  protocol:  ", x$protocol_version, "\n", sep = "")
  cat("  session_id:", if (nzchar(x$state$session_id)) "<active>" else "<none>", "\n")
  invisible(x)
}

mcp_decode_envelope <- function(env) {
  if (!is.list(env)) {
    stop(new_nodecode_mcp_error("Expected JSON-RPC object in MCP response."))
  }
  if (!is.null(env$error)) {
    err <- env$error
    code <- if (is.list(err)) err$code else NULL
    msg <- if (is.list(err)) as_scalar_chr(err$message, "unknown error") else as_scalar_chr(err, "unknown error")
    prefix <- if (!is.null(code)) sprintf("MCP error (%s): ", as.character(code)) else "MCP error: "
    stop(new_nodecode_mcp_error(
      message = paste0(prefix, msg),
      code = code,
      data = if (is.list(err)) err$data else NULL
    ))
  }
  if (!("result" %in% names(env))) {
    stop(new_nodecode_mcp_error("MCP JSON-RPC response missing `result`."))
  }
  env$result
}

mcp_post_jsonrpc <- function(mcp, payload, expected_id = NULL) {
  if (!inherits(mcp, "nodecode_mcp_client")) {
    stop("`mcp` must be a `nodecode_mcp_client`.", call. = FALSE)
  }
  hdrs <- list(
    `Content-Type` = "application/json",
    Accept = "application/json, text/event-stream",
    `User-Agent` = paste0(mcp$client_name, "/", mcp$client_version)
  )
  if (nzchar(mcp$api_key)) {
    hdrs[["Authorization"]] <- paste("Bearer", mcp$api_key)
  }
  if (nzchar(mcp$state$session_id)) {
    hdrs[["Mcp-Session-Id"]] <- mcp$state$session_id
  }
  if (length(mcp$headers) > 0L) {
    for (nm in names(mcp$headers)) {
      hdrs[[nm]] <- as_scalar_chr(mcp$headers[[nm]])
    }
  }

  resp <- perform_http(
    url = mcp$url,
    method = "POST",
    headers = hdrs,
    body_raw = to_json_bytes(payload),
    timeout = mcp$timeout,
    max_retries = 0L,
    transport = mcp$transport
  )

  new_sid <- extract_header(resp$headers, "mcp-session-id")
  if (nzchar(new_sid)) {
    mcp$state$session_id <- new_sid
  }

  status <- as.integer(resp$status)
  body_txt <- if (is.raw(resp$body)) {
    if (length(resp$body) > 0L) rawToChar(resp$body) else ""
  } else {
    paste(as.character(resp$body), collapse = "\n")
  }

  if (status < 200L || status >= 300L) {
    stop(new_nodecode_mcp_error(
      message = sprintf("MCP HTTP error (status %d): %s", status, trimws(body_txt)),
      status_code = status,
      raw_body = body_txt
    ))
  }

  if (is.null(expected_id) || identical(status, 202L) || !nzchar(trimws(body_txt))) {
    return(invisible(NULL))
  }

  ct <- tolower(extract_header(resp$headers, "content-type"))
  if (grepl("text/event-stream", ct, fixed = TRUE)) {
    events <- nodecode_parse_sse(body_txt)
    if (length(events) == 0L) {
      stop(new_nodecode_mcp_error("Empty SSE response from MCP server.", raw_body = body_txt))
    }
    matched <- NULL
    for (ev in events) {
      if (!is.null(ev$id) && identical(as.character(ev$id), as.character(expected_id))) {
        matched <- ev
        break
      }
    }
    if (is.null(matched)) {
      matched <- events[[length(events)]]
    }
    return(mcp_decode_envelope(matched))
  }

  env <- tryCatch(
    jsonlite::fromJSON(body_txt, simplifyVector = FALSE),
    error = function(e) {
      stop(new_nodecode_mcp_error(
        paste0("Failed to parse MCP JSON response: ", conditionMessage(e)),
        raw_body = body_txt
      ))
    }
  )
  mcp_decode_envelope(env)
}

#' @rdname nodecode_mcp_client
#' @export
nodecode_mcp_request <- function(mcp, method, params = NULL) {
  mcp$state$next_id <- mcp$state$next_id + 1L
  req_id <- mcp$state$next_id
  payload <- list(jsonrpc = "2.0", id = req_id, method = as_scalar_chr(method))
  if (!is.null(params)) {
    payload$params <- params
  }
  mcp_post_jsonrpc(mcp, payload, expected_id = req_id)
}

#' @rdname nodecode_mcp_client
#' @export
nodecode_mcp_notify <- function(mcp, method, params = NULL) {
  payload <- list(jsonrpc = "2.0", method = as_scalar_chr(method))
  if (!is.null(params)) {
    payload$params <- params
  }
  mcp_post_jsonrpc(mcp, payload, expected_id = NULL)
  invisible(NULL)
}

#' @rdname nodecode_mcp_client
#' @export
nodecode_mcp_initialize <- function(mcp) {
  res <- nodecode_mcp_request(
    mcp,
    method = "initialize",
    params = list(
      protocolVersion = mcp$protocol_version,
      capabilities = stats::setNames(list(), character(0)),
      clientInfo = list(
        name = mcp$client_name,
        version = mcp$client_version
      )
    )
  )
  tryCatch(
    nodecode_mcp_notify(mcp, "notifications/initialized"),
    error = function(e) NULL
  )
  res
}

#' @rdname nodecode_mcp_client
#' @export
nodecode_mcp_list_tools <- function(mcp) {
  nodecode_mcp_request(mcp, method = "tools/list")
}

#' @rdname nodecode_mcp_client
#' @export
nodecode_mcp_call_tool <- function(mcp, name, arguments = list()) {
  name <- trimws(as_scalar_chr(name, ""))
  if (!nzchar(name)) {
    stop("`name` must be a non-empty character scalar.", call. = FALSE)
  }
  args_obj <- if (length(arguments) == 0L) {
    stats::setNames(list(), character(0))
  } else {
    arguments
  }
  nodecode_mcp_request(
    mcp,
    method = "tools/call",
    params = list(name = name, arguments = args_obj)
  )
}
