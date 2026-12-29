#' Nodecode API Constants
#'
#' Default endpoints and hosted model identifiers for the 'Nodecode' inference
#' API and Streamable HTTP 'MCP' server.
#'
#' @format Character scalars:
#' - `NODECODE_BASE_URL`: Default OpenAI-compatible inference base URL
#'   (`"https://api.nodecode.ai/v1"`).
#' - `NODECODE_MCP_URL`: Default Streamable HTTP MCP endpoint
#'   (`"https://nodecode.ai/mcp"`).
#' - `NODECODE_MODEL_CYBER_V1`: Cyber v1 security and reasoning chat model
#'   (`"nodecode-cyber-v1"`).
#' - `NODECODE_MODEL_DECIDE_V1`: Decide v1 classifier model
#'   (`"nodecode-decide-v1"`).
#' - `NODECODE_MODEL_IMAGE_V1`: Image v1 generation model
#'   (`"nodecode-image-v1"`).
#'
#' @return A character scalar giving the endpoint URL or hosted model ID.
#' @examples
#' NODECODE_BASE_URL
#' NODECODE_MODEL_CYBER_V1
#' @name nodecode_constants
NULL

#' @rdname nodecode_constants
#' @export
NODECODE_BASE_URL <- "https://api.nodecode.ai/v1"

#' @rdname nodecode_constants
#' @export
NODECODE_MCP_URL <- "https://nodecode.ai/mcp"

#' @rdname nodecode_constants
#' @export
NODECODE_MODEL_CYBER_V1 <- "nodecode-cyber-v1"

#' @rdname nodecode_constants
#' @export
NODECODE_MODEL_DECIDE_V1 <- "nodecode-decide-v1"

#' @rdname nodecode_constants
#' @export
NODECODE_MODEL_IMAGE_V1 <- "nodecode-image-v1"
