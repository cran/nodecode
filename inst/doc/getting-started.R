## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)
library(nodecode)

## ----client-------------------------------------------------------------------
client <- nodecode_client(api_key = "")
client

## ----builders-----------------------------------------------------------------
msg <- nodecode_message("user", "Inspect open ports 22/tcp and 8080/tcp.")
tool <- nodecode_tool(
  name = "fetch_banner",
  description = "Retrieve a service banner from an authorized target.",
  parameters = list(
    type = "object",
    properties = list(port = list(type = "integer")),
    required = list("port")
  )
)
str(tool)

## ----chat, eval = FALSE-------------------------------------------------------
# client <- nodecode_client()
# 
# resp <- nodecode_chat(
#   client,
#   messages = "Audit this Dockerfile for privilege escalation.",
#   model = NODECODE_MODEL_CYBER_V1,
#   max_tokens = 800L
# )
# 
# nodecode_reasoning(resp)
# nodecode_text(resp)

## ----stream, eval = FALSE-----------------------------------------------------
# resp <- nodecode_chat_stream(
#   client,
#   messages = "Summarize Linux capability hardening in 3 bullets.",
#   max_tokens = 600L,
#   callback = function(chunk) {
#     delta <- chunk$choices[[1L]]$delta$content
#     if (!is.null(delta)) cat(delta)
#   }
# )

## ----cost---------------------------------------------------------------------
nodecode_estimate_cost(list(
  prompt_tokens = 120000L,
  completion_tokens = 1500L,
  prompt_tokens_details = list(cached_tokens = 108000L)
))

## ----mcp, eval = FALSE--------------------------------------------------------
# mcp <- nodecode_mcp_client()
# nodecode_mcp_initialize(mcp)
# nodecode_mcp_list_tools(mcp)

