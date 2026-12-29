# nodecode 0.1.0

## Major features

* Initial CRAN release of the minimal-dependency R client for the Nodecode inference API (`Cyber v1`, `Decide v1`, `Image v1`) and Streamable HTTP MCP endpoint (`https://nodecode.ai/mcp`).
* Added `nodecode_chat()`, `nodecode_chat_stream()`, and `nodecode_conversation()` / `nodecode_turn()` with reasoning extraction, tool calling, Server-Sent Events streaming, and prompt-cache usage tracking.
* Added `nodecode_models()`, `nodecode_model()`, `nodecode_usage()`, `nodecode_estimate_cost()`, and `nodecode_image()` / `nodecode_decode_image()` / `nodecode_save_image()`.
* Added Streamable HTTP MCP JSON-RPC 2.0 client (`nodecode_mcp_client()`, `nodecode_mcp_initialize()`, `nodecode_mcp_list_tools()`, `nodecode_mcp_call_tool()`) supporting both JSON and SSE responses plus `Mcp-Session-Id` propagation.

## Minor features

* Added typed S3 error conditions (`nodecode_api_error`, `nodecode_transport_error`, `nodecode_mcp_error`) with HTTP 402 refill metadata and predicate helpers.
* Added optional `ellmer` interoperability via `nodecode_ellmer_chat()`.
* Added injectable HTTP transport support for deterministic offline unit testing.
