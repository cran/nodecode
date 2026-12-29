# nodecode

Minimal-dependency R client for the [Nodecode](https://nodecode.ai/) inference API - built for [Cyber v1](https://nodecode.ai/cyber) (`nodecode-cyber-v1`), Decide v1 (`nodecode-decide-v1`), Image v1 (`nodecode-image-v1`), and the Streamable HTTP [MCP endpoint](https://nodecode.ai/docs/cyber) (`https://nodecode.ai/mcp`).

Operated by Foresight Labs (based in the EU, Netherlands) with architectural Zero Data Retention in volatile memory.

## Install

```r
# From CRAN (once published)
install.packages("nodecode")

# Or development version from GitHub
# remotes::install_github("nodecode-ai/nodecode-r")
```

Requires R >= 4.1.0, `curl`, and `jsonlite`.

## Quickstart

Create an API key (`sk-nc-...`) at [nodecode.ai/account/keys](https://nodecode.ai/account/keys) and set `NODECODE_API_KEY`:

```r
library(nodecode)

client <- nodecode_client()

resp <- nodecode_chat(
  client,
  messages = "22/tcp and 8080/tcp are open. What next, in order?",
  model = NODECODE_MODEL_CYBER_V1,
  max_tokens = 600L
)

cat("Reasoning:
", nodecode_reasoning(resp), "

")
cat("Answer:
", nodecode_text(resp), "
")
```

## Streaming (SSE)

```r
resp <- nodecode_chat_stream(
  client,
  messages = "Audit this Dockerfile for privilege escalation.",
  max_tokens = 1024L,
  callback = function(chunk) {
    delta <- chunk$choices[[1L]]$delta$content
    if (!is.null(delta) && nzchar(delta)) {
      cat(delta)
    }
  }
)
```

## Multi-turn conversations and cache tracking

```r
conv <- nodecode_conversation(
  client,
  system = "You are a concise security reviewer."
)
conv <- nodecode_turn(conv, "Review this nginx config for header smuggling.")
conv <- nodecode_turn(conv, "Now write the minimal patch.")
nodecode_estimate_cost(conv$total_usage)
```

## Models, usage, images, MCP, and ellmer

- `nodecode_models()` / `nodecode_model(NODECODE_MODEL_CYBER_V1)` - live model catalog and pricing as a `data.frame` (works without an API key).
- `nodecode_usage(client)` - prepaid credit balance, active plan allowance, and running concurrency (`GET /v1/usage`).
- `nodecode_image(client, prompt)` / `nodecode_save_image(resp, path)` - Image v1 (`nodecode-image-v1`) generation via `POST /v1/images/generations`.
- `nodecode_mcp_client()` / `nodecode_mcp_initialize()` / `nodecode_mcp_list_tools()` / `nodecode_mcp_call_tool()` - Streamable HTTP MCP JSON-RPC 2.0 client targeting `https://nodecode.ai/mcp`.
- `nodecode_ellmer_chat()` - optional helper returning an `ellmer::chat_openai()` object configured for Nodecode Cyber v1.

## Documentation

- [Nodecode](https://nodecode.ai/)
- [Cyber v1](https://nodecode.ai/cyber)
- [Cyber v1 API quickstart](https://nodecode.ai/docs/cyber)
- [Pricing](https://nodecode.ai/docs/pricing)

## License

MIT. Copyright (c) 2026 Foresight Labs.
