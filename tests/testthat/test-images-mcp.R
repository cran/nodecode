test_that("nodecode_image decodes base64 PNG and writes to an explicit temp path", {
  png_b64 <- "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII="
  client <- nodecode_client(
    api_key = "sk-nc-key",
    transport = function(req) {
      expect_equal(req$url, "https://api.nodecode.ai/v1/images/generations")
      list(
        status = 200L,
        headers = list(),
        body = charToRaw(sprintf('{"created":1700000000,"data":[{"b64_json":"%s"}]}', png_b64))
      )
    }
  )

  res <- nodecode_image(client, "yellow axolotl icon")
  raw_bytes <- nodecode_decode_image(res)
  expect_true(is.raw(raw_bytes))
  expect_equal(raw_bytes[1:4], as.raw(c(0x89, 0x50, 0x4e, 0x47)))

  tf <- tempfile(fileext = ".png")
  on.exit(unlink(tf), add = TRUE)
  nodecode_save_image(res, tf)
  expect_true(file.exists(tf))
  expect_equal(file.info(tf)$size, length(raw_bytes))
})

test_that("MCP client propagates Mcp-Session-Id and parses JSON and SSE responses", {
  seen_sids <- character(0)
  mcp <- nodecode_mcp_client(
    transport = function(req) {
      seen_sids <<- c(seen_sids, if (is.null(req$headers[["Mcp-Session-Id"]])) "" else req$headers[["Mcp-Session-Id"]])
      body_obj <- jsonlite::fromJSON(rawToChar(req$body), simplifyVector = FALSE)
      if (identical(body_obj$method, "initialize")) {
        return(list(
          status = 200L,
          headers = list("content-type" = "application/json", "mcp-session-id" = "sess_42"),
          body = charToRaw('{"jsonrpc":"2.0","id":1,"result":{"protocolVersion":"2025-03-26","serverInfo":{"name":"nodecode","version":"1.0.0"}}}')
        ))
      }
      if (identical(body_obj$method, "notifications/initialized")) {
        return(list(status = 202L, headers = list(), body = raw(0)))
      }
      if (identical(body_obj$method, "tools/list")) {
        sse_body <- paste0(
          'data: {"jsonrpc":"2.0","id":', body_obj$id,
          ',"result":{"tools":[{"name":"list_models"}]}}\n\n'
        )
        return(list(
          status = 200L,
          headers = list("content-type" = "text/event-stream"),
          body = charToRaw(sse_body)
        ))
      }
      if (identical(body_obj$method, "tools/call")) {
        return(list(
          status = 200L,
          headers = list("content-type" = "application/json"),
          body = charToRaw(sprintf('{"jsonrpc":"2.0","id":%d,"error":{"code":-32602,"message":"Invalid params"}}', body_obj$id))
        ))
      }
      list(status = 404L, headers = list(), body = charToRaw("not found"))
    }
  )

  init_res <- nodecode_mcp_initialize(mcp)
  expect_equal(init_res$serverInfo$name, "nodecode")
  expect_equal(mcp$state$session_id, "sess_42")

  tools_res <- nodecode_mcp_list_tools(mcp)
  expect_equal(tools_res$tools[[1L]]$name, "list_models")
  expect_equal(seen_sids[[length(seen_sids)]], "sess_42")

  err <- tryCatch(nodecode_mcp_call_tool(mcp, "bad_tool"), error = function(e) e)
  expect_true(is_nodecode_mcp_error(err))
  expect_equal(err$code, -32602L)
})

test_that("nodecode_ellmer_chat errors cleanly when ellmer is not installed", {
  if (!requireNamespace("ellmer", quietly = TRUE)) {
    expect_error(nodecode_ellmer_chat(), "ellmer")
  } else {
    succeed("ellmer is installed")
  }
})
