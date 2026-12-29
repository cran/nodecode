#' List Hosted Nodecode Models and Live Pricing
#'
#' Queries `GET /v1/models` and returns live model specifications and pricing.
#' This endpoint works without an API key and incurs no cost.
#'
#' @param client A [nodecode_client()] instance (defaults to an unauthenticated
#'   client if `NODECODE_API_KEY` is unset).
#'
#' @return An object of S3 class `"nodecode_model_list"` with fields:
#'   - `models`: A `data.frame` of available models and pricing fields.
#'   - `data`: Raw parsed model list objects.
#'   - `onboarding`: Optional named list of agent onboarding URLs.
#' @export
#' @examples
#' if (nzchar(Sys.getenv("NODECODE_API_KEY"))) {
#'   nodecode_models()
#' }
nodecode_models <- function(client = nodecode_client()) {
  raw <- client_request_json(client, "GET", "/models")
  items <- if (is.list(raw$data)) raw$data else list()
  df <- models_to_df(items)
  structure(
    list(
      object = as_scalar_chr(raw$object, "list"),
      models = df,
      data = items,
      onboarding = if (is.list(raw$onboarding)) raw$onboarding else NULL
    ),
    class = "nodecode_model_list"
  )
}

models_to_df <- function(items) {
  if (length(items) == 0L) {
    return(data.frame(
      id = character(0),
      name = character(0),
      kind = character(0),
      context_length = integer(0),
      max_output_tokens = integer(0),
      input_per_million = numeric(0),
      cached_input_per_million = numeric(0),
      output_per_million = numeric(0),
      per_image = numeric(0),
      currency = character(0),
      stringsAsFactors = FALSE
    ))
  }

  get_pricing <- function(m, field) {
    if (is.list(m$pricing)) as_scalar_num(m$pricing[[field]], NA_real_) else NA_real_
  }
  get_currency <- function(m) {
    if (is.list(m$pricing)) as_scalar_chr(m$pricing$currency, "") else ""
  }

  data.frame(
    id = vapply(items, function(m) as_scalar_chr(m$id, ""), character(1)),
    name = vapply(items, function(m) as_scalar_chr(m$name, ""), character(1)),
    kind = vapply(items, function(m) as_scalar_chr(m$kind, ""), character(1)),
    context_length = vapply(items, function(m) as_scalar_int(m$context_length, NA_integer_), integer(1)),
    max_output_tokens = vapply(items, function(m) as_scalar_int(m$max_output_tokens, NA_integer_), integer(1)),
    input_per_million = vapply(items, get_pricing, numeric(1), field = "input_per_million"),
    cached_input_per_million = vapply(items, get_pricing, numeric(1), field = "cached_input_per_million"),
    output_per_million = vapply(items, get_pricing, numeric(1), field = "output_per_million"),
    per_image = vapply(items, get_pricing, numeric(1), field = "per_image"),
    currency = vapply(items, get_currency, character(1)),
    stringsAsFactors = FALSE
  )
}

#' @export
as.data.frame.nodecode_model_list <- function(x, ...) {
  x$models
}

#' @export
print.nodecode_model_list <- function(x, ...) {
  cat("<nodecode_model_list> (", nrow(x$models), " models)\n", sep = "")
  if (nrow(x$models) > 0L) {
    print(x$models[, c("id", "kind", "context_length", "input_per_million", "cached_input_per_million", "output_per_million"), drop = FALSE], row.names = FALSE)
  }
  invisible(x)
}

#' Fetch Metadata for One Nodecode Model
#'
#' Queries `GET /v1/models/{id}` for a single hosted model (works without an
#' API key).
#'
#' @param model_id Character scalar model ID (for example
#'   [NODECODE_MODEL_CYBER_V1]).
#' @param client A [nodecode_client()] instance.
#'
#' @return A named list describing the model and its pricing.
#' @export
#' @examples
#' if (nzchar(Sys.getenv("NODECODE_API_KEY"))) {
#'   nodecode_model(NODECODE_MODEL_CYBER_V1)
#' }
nodecode_model <- function(model_id, client = nodecode_client()) {
  model_id <- trimws(as_scalar_chr(model_id, ""))
  if (!nzchar(model_id)) {
    stop("`model_id` must be a non-empty character scalar.", call. = FALSE)
  }
  escaped <- utils::URLencode(model_id, reserved = TRUE)
  client_request_json(client, "GET", paste0("/models/", escaped))
}

#' Fetch Account Usage, Plan Allowance, and Prepaid Credit Balance
#'
#' Queries `GET /v1/usage` for the configured API key. Returns remaining
#' prepaid balances (in both micro-units and major currency units), active plan
#' allowance, and running concurrency slots.
#'
#' @param client A [nodecode_client()] instance configured with an API key.
#'
#' @return An object of S3 class `"nodecode_usage"` containing `plan`,
#'   `balances` (a `data.frame`), `pays`, `house`, and `raw`.
#' @export
#' @examples
#' if (nzchar(Sys.getenv("NODECODE_API_KEY"))) {
#'   nodecode_usage()
#' }
nodecode_usage <- function(client = nodecode_client()) {
  raw <- client_request_json(client, "GET", "/usage")
  bal_items <- if (is.list(raw$balance)) raw$balance else list()
  if (length(bal_items) == 0L) {
    balances <- data.frame(
      currency = character(0),
      micros = numeric(0),
      amount = numeric(0),
      stringsAsFactors = FALSE
    )
  } else {
    micros <- vapply(bal_items, function(b) as_scalar_num(b$micros, 0), numeric(1))
    balances <- data.frame(
      currency = vapply(bal_items, function(b) as_scalar_chr(b$currency, ""), character(1)),
      micros = micros,
      amount = micros / 1e6,
      stringsAsFactors = FALSE
    )
  }

  structure(
    list(
      object = as_scalar_chr(raw$object, "account.usage"),
      plan = if (is.list(raw$plan)) raw$plan else NULL,
      balances = balances,
      pays = as_scalar_chr(raw$pays, ""),
      house = if (is.list(raw$house)) raw$house else NULL,
      raw = raw
    ),
    class = "nodecode_usage"
  )
}

#' @export
print.nodecode_usage <- function(x, ...) {
  cat("<nodecode_usage>\n")
  if (nzchar(x$pays)) {
    cat("  pays:", x$pays, "\n")
  }
  if (!is.null(x$plan)) {
    cat(
      "  plan:", as_scalar_chr(x$plan$name, ""),
      sprintf("(used %.1f, left %.1f, running %d/%d)\n",
              as_scalar_num(x$plan$used, 0),
              as_scalar_num(x$plan$left, 0),
              as_scalar_int(x$plan$running, 0L),
              as_scalar_int(x$plan$threads, 0L))
    )
  }
  if (nrow(x$balances) > 0L) {
    for (i in seq_len(nrow(x$balances))) {
      cat(sprintf("  balance (%s): %.6f\n", x$balances$currency[[i]], x$balances$amount[[i]]))
    }
  }
  invisible(x)
}

#' Estimate USD Cost and Prompt-Cache Hit Rate from Token Usage
#'
#' Computes a transparent cost breakdown and prompt-cache hit ratio from a
#' [nodecode_chat()] response, a [nodecode_conversation()] object, or a raw
#' token-usage list. Uses published default pricing for Cyber v1
#' (`$0.33/M` uncached input, `$0.009/M` cached input, `$1.32/M` output, with
#' the `4x` cached-input multiplier above 262,144 prompt tokens) and Decide v1
#' (`$0.04/M` input, `$0.00/M` output).
#'
#' @param usage A `nodecode_chat_response`, `nodecode_conversation`, or named
#'   list containing `prompt_tokens`, `completion_tokens`, and optionally
#'   `prompt_tokens_details$cached_tokens` (or `cached_tokens`).
#' @param model Character scalar model ID (defaults to
#'   [NODECODE_MODEL_CYBER_V1]).
#' @param pricing Optional named list with custom rates `input_per_million`,
#'   `cached_input_per_million`, `output_per_million`, and optionally
#'   `long_context_over` and `long_context_cached_times`.
#'
#' @return A named list with `model`, `prompt_tokens`, `cached_tokens`,
#'   `uncached_tokens`, `completion_tokens`, `cache_hit_rate`,
#'   `uncached_input_usd`, `cached_input_usd`, `output_usd`, and `total_usd`.
#' @export
#' @examples
#' nodecode_estimate_cost(list(
#'   prompt_tokens = 100000L,
#'   completion_tokens = 2000L,
#'   prompt_tokens_details = list(cached_tokens = 90000L)
#' ))
nodecode_estimate_cost <- function(usage,
                                   model = NODECODE_MODEL_CYBER_V1,
                                   pricing = NULL) {
  if (inherits(usage, "nodecode_chat_response")) {
    if (nzchar(as_scalar_chr(usage$model, ""))) {
      model <- usage$model
    }
    usage <- usage$usage
  } else if (inherits(usage, "nodecode_conversation")) {
    model <- usage$model
    usage <- usage$total_usage
  }
  if (!is.list(usage)) {
    usage <- list()
  }

  prompt_tokens <- as_scalar_num(usage$prompt_tokens, 0)
  completion_tokens <- as_scalar_num(usage$completion_tokens, 0)
  cached_tokens <- if (is.list(usage$prompt_tokens_details) && !is.null(usage$prompt_tokens_details$cached_tokens)) {
    as_scalar_num(usage$prompt_tokens_details$cached_tokens, 0)
  } else {
    as_scalar_num(usage$cached_tokens, 0)
  }
  cached_tokens <- min(max(cached_tokens, 0), max(prompt_tokens, 0))
  uncached_tokens <- max(0, prompt_tokens - cached_tokens)

  rates <- if (is.list(pricing)) {
    pricing
  } else if (identical(model, NODECODE_MODEL_DECIDE_V1)) {
    list(
      input_per_million = 0.04,
      cached_input_per_million = 0.04,
      output_per_million = 0.0,
      long_context_over = Inf,
      long_context_cached_times = 1
    )
  } else {
    list(
      input_per_million = 0.33,
      cached_input_per_million = 0.009,
      output_per_million = 1.32,
      long_context_over = 262144,
      long_context_cached_times = 4
    )
  }

  cached_rate <- as_scalar_num(rates$cached_input_per_million, 0)
  over_thresh <- as_scalar_num(rates$long_context_over, Inf)
  mult <- as_scalar_num(rates$long_context_cached_times, 1)
  if (prompt_tokens > over_thresh) {
    cached_rate <- cached_rate * mult
  }

  uncached_usd <- (uncached_tokens / 1e6) * as_scalar_num(rates$input_per_million, 0)
  cached_usd <- (cached_tokens / 1e6) * cached_rate
  output_usd <- (completion_tokens / 1e6) * as_scalar_num(rates$output_per_million, 0)

  list(
    model = model,
    prompt_tokens = prompt_tokens,
    cached_tokens = cached_tokens,
    uncached_tokens = uncached_tokens,
    completion_tokens = completion_tokens,
    cache_hit_rate = if (prompt_tokens > 0) cached_tokens / prompt_tokens else NA_real_,
    uncached_input_usd = uncached_usd,
    cached_input_usd = cached_usd,
    output_usd = output_usd,
    total_usd = uncached_usd + cached_usd + output_usd
  )
}
