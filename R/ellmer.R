#' Create an 'ellmer' Chat Object Configured for Nodecode
#'
#' Optional interoperability helper that constructs an `ellmer::chat_openai()`
#' object pointed at the 'Nodecode' OpenAI-compatible inference API
#' (`https://api.nodecode.ai/v1`). Requires the optional `ellmer` package.
#'
#' @param system_prompt Optional character scalar system prompt.
#' @param model Character scalar model ID (defaults to [NODECODE_MODEL_CYBER_V1]).
#' @param base_url Character scalar base URL (defaults to [NODECODE_BASE_URL]).
#' @param api_key Character scalar API key, or `NULL` to read
#'   `Sys.getenv("NODECODE_API_KEY")`.
#' @param ... Additional arguments forwarded to `ellmer::chat_openai()`.
#'
#' @return An `ellmer` `Chat` object.
#' @export
#' @examples
#' if (requireNamespace("ellmer", quietly = TRUE) &&
#'     nzchar(Sys.getenv("NODECODE_API_KEY"))) {
#'   chat <- nodecode_ellmer_chat(system_prompt = "Be concise.")
#'   chat$chat("List two TLS cipher hygiene checks.")
#' }
nodecode_ellmer_chat <- function(system_prompt = NULL,
                                 model = NODECODE_MODEL_CYBER_V1,
                                 base_url = NODECODE_BASE_URL,
                                 api_key = NULL,
                                 ...) {
  if (!requireNamespace("ellmer", quietly = TRUE)) {
    stop(
      'Package `ellmer` is required for `nodecode_ellmer_chat()`. Install it with `install.packages("ellmer")`.',
      call. = FALSE
    )
  }
  key <- if (is.null(api_key)) {
    Sys.getenv("NODECODE_API_KEY", unset = "")
  } else {
    as_scalar_chr(api_key, "")
  }
  ellmer::chat_openai(
    system_prompt = system_prompt,
    base_url = base_url,
    api_key = key,
    model = model,
    ...
  )
}
