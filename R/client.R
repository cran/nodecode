#' Create a Nodecode Inference API Client
#'
#' Constructs a reusable client for the 'Nodecode' inference API
#' (`https://api.nodecode.ai/v1`). By default the API key is read from the
#' `NODECODE_API_KEY` environment variable. Model listing (`nodecode_models()`
#' and `nodecode_model()`) works without an API key.
#'
#' @param api_key Character scalar API key (`sk-nc-...`), or `NULL` to read
#'   `Sys.getenv("NODECODE_API_KEY")`.
#' @param base_url Character scalar base URL (defaults to [NODECODE_BASE_URL]).
#' @param timeout Numeric scalar request timeout in seconds (default `120`).
#' @param max_retries Integer scalar number of retries for transient HTTP 429
#'   or 5xx responses (default `0L`, no automatic retry).
#' @param user_agent Optional custom `User-Agent` header string.
#' @param transport Optional function `function(req)` overriding HTTP execution
#'   for offline testing. For standard requests it must return a list with
#'   `status`, `headers`, and `body` (`raw` or `character`). For streaming
#'   requests (`isTRUE(req$stream)`), it may call `req$on_chunk(raw_vec)` and
#'   return `list(status = 200L, headers = list())`.
#'
#' @return An object of S3 class `"nodecode_client"`.
#' @export
#' @examples
#' client <- nodecode_client(api_key = "")
#' print(client)
nodecode_client <- function(api_key = NULL,
                            base_url = NODECODE_BASE_URL,
                            timeout = 120,
                            max_retries = 0L,
                            user_agent = NULL,
                            transport = NULL) {
  resolved_key <- if (is.null(api_key)) {
    Sys.getenv("NODECODE_API_KEY", unset = "")
  } else {
    as_scalar_chr(api_key, "")
  }
  resolved_key <- trimws(resolved_key)

  base_url <- trimws(as_scalar_chr(base_url, NODECODE_BASE_URL))
  base_url <- sub("/+$", "", base_url)
  if (!nzchar(base_url)) {
    base_url <- NODECODE_BASE_URL
  }

  timeout <- as.numeric(timeout)
  if (length(timeout) != 1L || is.na(timeout) || timeout <= 0) {
    stop("`timeout` must be a positive numeric scalar.", call. = FALSE)
  }

  max_retries <- as.integer(max_retries)
  if (length(max_retries) != 1L || is.na(max_retries) || max_retries < 0L) {
    stop("`max_retries` must be a non-negative integer scalar.", call. = FALSE)
  }

  if (is.null(user_agent)) {
    ver <- tryCatch(
      as.character(utils::packageVersion("nodecode")),
      error = function(e) "0.1.0"
    )
    user_agent <- paste0("nodecode-r/", ver)
  } else {
    user_agent <- as_scalar_chr(user_agent, "nodecode-r/0.1.0")
  }

  if (!is.null(transport) && !is.function(transport)) {
    stop("`transport` must be NULL or a function.", call. = FALSE)
  }

  structure(
    list(
      api_key = resolved_key,
      base_url = base_url,
      timeout = timeout,
      max_retries = max_retries,
      user_agent = user_agent,
      transport = transport
    ),
    class = "nodecode_client"
  )
}

#' @export
print.nodecode_client <- function(x, ...) {
  key_state <- if (nzchar(x$api_key)) "<set (redacted)>" else "<unset>"
  cat("<nodecode_client>\n")
  cat("  base_url:   ", x$base_url, "\n", sep = "")
  cat("  api_key:    ", key_state, "\n", sep = "")
  cat("  timeout:    ", x$timeout, "s\n", sep = "")
  cat("  max_retries:", x$max_retries, "\n", sep = " ")
  invisible(x)
}

assert_client <- function(client) {
  if (!inherits(client, "nodecode_client")) {
    stop("`client` must be a `nodecode_client` created by `nodecode_client()`.", call. = FALSE)
  }
  client
}

as_scalar_chr <- function(x, default = "") {
  if (is.null(x) || length(x) == 0L) {
    return(default)
  }
  val <- as.character(x[[1L]])
  if (is.na(val)) default else val
}

as_scalar_num <- function(x, default = NA_real_) {
  if (is.null(x) || length(x) == 0L) {
    return(default)
  }
  val <- suppressWarnings(as.numeric(x[[1L]]))
  if (length(val) == 0L || is.na(val)) default else val
}

as_scalar_int <- function(x, default = NA_integer_) {
  if (is.null(x) || length(x) == 0L) {
    return(default)
  }
  val <- suppressWarnings(as.integer(x[[1L]]))
  if (length(val) == 0L || is.na(val)) default else val
}

build_client_headers <- function(client,
                                 accept = "application/json",
                                 has_body = FALSE,
                                 extra_headers = NULL) {
  hdrs <- list(
    Accept = accept,
    `User-Agent` = client$user_agent
  )
  if (isTRUE(has_body)) {
    hdrs[["Content-Type"]] <- "application/json"
  }
  if (nzchar(client$api_key)) {
    hdrs[["Authorization"]] <- paste("Bearer", client$api_key)
  }
  if (is.list(extra_headers) && length(extra_headers) > 0L) {
    for (nm in names(extra_headers)) {
      hdrs[[nm]] <- as_scalar_chr(extra_headers[[nm]])
    }
  }
  hdrs
}

extract_header <- function(headers, name) {
  if (is.null(headers) || length(headers) == 0L) {
    return("")
  }
  target <- tolower(name)
  if (is.raw(headers)) {
    parsed <- curl::parse_headers_list(headers)
    idx <- which(tolower(names(parsed)) == target)
    if (length(idx) > 0L) {
      return(as_scalar_chr(parsed[[idx[[1L]]]], ""))
    }
    return("")
  }
  if (is.list(headers) || is.character(headers)) {
    nms <- tolower(names(headers))
    idx <- which(nms == target)
    if (length(idx) > 0L) {
      return(as_scalar_chr(headers[[idx[[1L]]]], ""))
    }
  }
  ""
}

to_json_bytes <- function(payload) {
  if (is.null(payload)) {
    return(NULL)
  }
  txt <- jsonlite::toJSON(
    payload,
    auto_unbox = TRUE,
    null = "null",
    digits = NA
  )
  charToRaw(enc2utf8(as.character(txt)))
}

perform_http <- function(url,
                         method = "GET",
                         headers = list(),
                         body_raw = NULL,
                         timeout = 120,
                         max_retries = 0L,
                         transport = NULL) {
  attempt <- 0L
  repeat {
    attempt <- attempt + 1L
    req <- list(
      url = url,
      method = toupper(method),
      headers = headers,
      body = body_raw,
      timeout = timeout,
      stream = FALSE
    )

    resp <- if (is.function(transport)) {
      tryCatch(
        transport(req),
        error = function(e) {
          stop(new_nodecode_transport_error(conditionMessage(e), url = url, cause = e))
        }
      )
    } else {
      h <- curl::new_handle()
      curl::handle_setheaders(h, .list = headers)
      opts <- list(
        customrequest = toupper(method),
        timeout = as.integer(ceiling(timeout))
      )
      if (!is.null(body_raw)) {
        opts$postfields <- body_raw
        opts$postfieldsize <- length(body_raw)
      }
      curl::handle_setopt(h, .list = opts)
      res <- tryCatch(
        curl::curl_fetch_memory(url, handle = h),
        error = function(e) {
          stop(new_nodecode_transport_error(conditionMessage(e), url = url, cause = e))
        }
      )
      list(
        status = as.integer(res$status_code),
        headers = curl::parse_headers_list(res$headers),
        body = res$content
      )
    }

    status <- as.integer(resp$status)
    retryable <- status %in% c(429L, 502L, 503L, 504L)
    if (!retryable || attempt > (max_retries + 1L)) {
      return(resp)
    }
    backoff <- min(8, 0.5 * (2^(attempt - 1L)))
    Sys.sleep(backoff)
  }
}

client_request_json <- function(client, method, path, payload = NULL) {
  client <- assert_client(client)
  url <- paste0(client$base_url, path)
  body_raw <- to_json_bytes(payload)
  hdrs <- build_client_headers(
    client,
    accept = "application/json",
    has_body = !is.null(body_raw)
  )

  resp <- perform_http(
    url = url,
    method = method,
    headers = hdrs,
    body_raw = body_raw,
    timeout = client$timeout,
    max_retries = client$max_retries,
    transport = client$transport
  )

  status <- as.integer(resp$status)
  req_id <- extract_header(resp$headers, "x-request-id")
  if (status < 200L || status >= 300L) {
    stop(decode_api_error(status, resp$body, request_id = req_id))
  }

  raw_txt <- if (is.raw(resp$body)) {
    rawToChar(resp$body)
  } else {
    paste(as.character(resp$body), collapse = "\n")
  }
  parsed <- tryCatch(
    jsonlite::fromJSON(raw_txt, simplifyVector = FALSE),
    error = function(e) {
      stop(new_nodecode_transport_error(
        paste0("failed to decode JSON from ", path, ": ", conditionMessage(e)),
        url = url,
        cause = e
      ))
    }
  )
  if (!is.list(parsed)) {
    stop(new_nodecode_transport_error(
      paste0("expected JSON object from ", path),
      url = url
    ))
  }
  parsed
}
