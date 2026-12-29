#' Typed Error Conditions for the Nodecode Client
#'
#' Predicate functions for inspecting structured error conditions raised by
#' HTTP API calls, transport failures, and Streamable HTTP MCP requests.
#'
#' @param x An R object, typically an error condition caught via [tryCatch()].
#'
#' @return A logical scalar (`TRUE` or `FALSE`).
#' @examples
#' err <- tryCatch(
#'   nodecode_models(nodecode_client(
#'     api_key = "",
#'     transport = function(req) {
#'       list(
#'         status = 402L,
#'         headers = list("x-request-id" = "req_demo"),
#'         body = charToRaw('{"error":{"code":"insufficient_balance","message":"Top up required"}}')
#'       )
#'     }
#'   )),
#'   error = function(e) e
#' )
#' is_nodecode_api_error(err)
#' is_nodecode_insufficient_balance(err)
#' @name nodecode_errors
NULL

#' @rdname nodecode_errors
#' @export
is_nodecode_api_error <- function(x) {
  inherits(x, "nodecode_api_error")
}

#' @rdname nodecode_errors
#' @export
is_nodecode_insufficient_balance <- function(x) {
  is_nodecode_api_error(x) && (
    identical(as.integer(x$status_code), 402L) ||
      isTRUE(x$code %in% c("insufficient_balance", "topup_required"))
  )
}

#' @rdname nodecode_errors
#' @export
is_nodecode_rate_limited <- function(x) {
  is_nodecode_api_error(x) && identical(as.integer(x$status_code), 429L)
}

#' @rdname nodecode_errors
#' @export
is_nodecode_unauthorized <- function(x) {
  is_nodecode_api_error(x) && identical(as.integer(x$status_code), 401L)
}

#' @rdname nodecode_errors
#' @export
is_nodecode_transport_error <- function(x) {
  inherits(x, "nodecode_transport_error")
}

#' @rdname nodecode_errors
#' @export
is_nodecode_mcp_error <- function(x) {
  inherits(x, "nodecode_mcp_error")
}

new_nodecode_api_error <- function(status_code,
                                   message = "",
                                   error_type = "",
                                   code = "",
                                   param = "",
                                   request_id = "",
                                   refill = NULL,
                                   raw_body = "",
                                   call = NULL) {
  status_code <- as.integer(status_code)
  head <- sprintf("nodecode api error (status %d", status_code)
  if (nzchar(code)) {
    head <- paste0(head, ", code ", code)
  }
  head <- paste0(head, ")")
  detail <- if (nzchar(message)) message else raw_body
  full_msg <- if (nzchar(detail)) paste0(head, ": ", detail) else head

  structure(
    list(
      message = full_msg,
      call = call,
      status_code = status_code,
      api_message = message,
      error_type = error_type,
      code = code,
      param = param,
      request_id = request_id,
      refill = refill,
      raw_body = raw_body
    ),
    class = c("nodecode_api_error", "nodecode_error", "error", "condition")
  )
}

new_nodecode_transport_error <- function(message, url = "", cause = NULL, call = NULL) {
  structure(
    list(
      message = paste0("nodecode transport error: ", message),
      call = call,
      url = url,
      cause = cause
    ),
    class = c("nodecode_transport_error", "nodecode_error", "error", "condition")
  )
}

new_nodecode_mcp_error <- function(message,
                                   code = NULL,
                                   status_code = NULL,
                                   data = NULL,
                                   raw_body = "",
                                   call = NULL) {
  structure(
    list(
      message = message,
      call = call,
      code = code,
      status_code = status_code,
      data = data,
      raw_body = raw_body
    ),
    class = c("nodecode_mcp_error", "nodecode_error", "error", "condition")
  )
}

parse_refill_info <- function(x) {
  if (!is.list(x)) {
    return(NULL)
  }
  list(
    url = as_scalar_chr(x$url, ""),
    method = as_scalar_chr(x$method, ""),
    auth = as_scalar_chr(x$auth, ""),
    balance_url = if (is.null(x$balance_url)) NULL else as_scalar_chr(x$balance_url),
    coins_url = if (is.null(x$coins_url)) NULL else as_scalar_chr(x$coins_url),
    openapi_url = if (is.null(x$openapi_url)) NULL else as_scalar_chr(x$openapi_url),
    x402_topup_url = if (is.null(x$x402_topup_url)) NULL else as_scalar_chr(x$x402_topup_url),
    min_usd = if (is.null(x$min_usd)) NULL else as.numeric(x$min_usd)
  )
}

decode_api_error <- function(status_code, body_raw, request_id = "") {
  raw_txt <- ""
  if (is.raw(body_raw) && length(body_raw) > 0L) {
    lim <- min(length(body_raw), 1048576L)
    raw_txt <- trimws(rawToChar(body_raw[seq_len(lim)]))
  } else if (is.character(body_raw) && length(body_raw) > 0L) {
    raw_txt <- trimws(paste(body_raw, collapse = "\n"))
  }

  parsed <- NULL
  if (nzchar(raw_txt)) {
    parsed <- tryCatch(
      jsonlite::fromJSON(raw_txt, simplifyVector = FALSE),
      error = function(e) NULL
    )
  }

  message <- ""
  error_type <- ""
  code <- ""
  param <- ""
  req_id <- as_scalar_chr(request_id, "")
  refill <- NULL

  if (is.list(parsed)) {
    nested <- parsed$error
    if (is.list(nested)) {
      message <- as_scalar_chr(nested$message, "")
      error_type <- as_scalar_chr(nested$type, "")
      code <- as_scalar_chr(nested$code, "")
      param <- as_scalar_chr(nested$param, "")
      if (!is.null(nested$request_id) && nzchar(as_scalar_chr(nested$request_id, ""))) {
        req_id <- as_scalar_chr(nested$request_id, "")
      }
      if (is.list(nested$refill)) {
        refill <- parse_refill_info(nested$refill)
      }
    } else if (is.character(nested) || !is.null(parsed$message)) {
      if (is.character(nested)) {
        code <- as_scalar_chr(nested, "")
      }
      message <- as_scalar_chr(parsed$message, "")
    }
  }

  if (!nzchar(message)) {
    message <- paste("HTTP", as.integer(status_code))
  }

  new_nodecode_api_error(
    status_code = status_code,
    message = message,
    error_type = error_type,
    code = code,
    param = param,
    request_id = req_id,
    refill = refill,
    raw_body = raw_txt
  )
}
