test_that("nodecode_chat sends payload and extracts reasoning, text, and tool calls", {
  captured <- NULL
  resp_json <- paste0(
    '{"id":"chatcmpl_1","object":"chat.completion","created":1700000000,',
    '"model":"nodecode-cyber-v1","choices":[{"index":0,"finish_reason":"tool_calls",',
    '"message":{"role":"assistant","reasoning_content":"Need port lookup first.",',
    '"content":"Checking port 443.","tool_calls":[{"id":"call_1","type":"function",',
    '"function":{"name":"lookup_port","arguments":"{\\"port\\":443}"}}]}}],',
    '"usage":{"prompt_tokens":500,"completion_tokens":40,',
    '"prompt_tokens_details":{"cached_tokens":400}}}'
  )
  client <- nodecode_client(
    api_key = "sk-nc-key",
    transport = function(req) {
      captured <<- req
      list(status = 200L, headers = list(), body = charToRaw(resp_json))
    }
  )

  tool <- nodecode_tool("lookup_port", "Look up TCP port")
  resp <- nodecode_chat(
    client,
    messages = "Inspect port 443",
    system = "Be precise.",
    max_tokens = 512L,
    tools = list(tool)
  )

  sent <- jsonlite::fromJSON(rawToChar(captured$body), simplifyVector = FALSE)
  expect_equal(sent$model, NODECODE_MODEL_CYBER_V1)
  expect_equal(length(sent$messages), 2L)
  expect_equal(sent$messages[[1L]]$role, "system")
  expect_equal(sent$max_tokens, 512L)
  expect_equal(captured$headers$Authorization, "Bearer sk-nc-key")

  expect_equal(nodecode_reasoning(resp), "Need port lookup first.")
  expect_equal(nodecode_text(resp), "Checking port 443.")
  expect_equal(length(nodecode_tool_calls(resp)), 1L)
  expect_equal(nodecode_tool_calls(resp)[[1L]][["function"]]$name, "lookup_port")
})

test_that("nodecode_chat_stream handles chunked SSE, reasoning deltas, tool deltas, and usage", {
  chunks <- c(
    ": keepalive\n\ndata: {\"id\":\"s1\",\"model\":\"nodecode-cyber-v1\",\"choices\":[{\"index\":0,\"delta\":{\"reasoning_content\":\"Step 1\"}}]}\n\n",
    "data: {\"id\":\"s1\",\"choices\":[{\"index\":0,\"delta\":{\"content\":\"Hel\"}}]}\n",
    "\ndata: {\"id\":\"s1\",\"choices\":[{\"index\":0,\"delta\":{\"content\":\"lo\",\"tool_calls\":[{\"index\":0,\"id\":\"tc_1\",\"type\":\"function\",\"function\":{\"name\":\"scan\",\"arguments\":\"{\\\"x\\\":1}\"}}]},\"finish_reason\":\"stop\"}]}\n\n",
    "data: {\"id\":\"s1\",\"choices\":[],\"usage\":{\"prompt_tokens\":200,\"completion_tokens\":10,\"prompt_tokens_details\":{\"cached_tokens\":150}}}\n\n",
    "data: [DONE]\n\n"
  )
  seen_events <- 0L
  client <- nodecode_client(
    api_key = "sk-nc-key",
    transport = function(req) {
      expect_true(isTRUE(req$stream))
      for (part in chunks) {
        req$on_chunk(charToRaw(part))
      }
      list(status = 200L, headers = list("content-type" = "text/event-stream"))
    }
  )

  resp <- nodecode_chat_stream(
    client,
    messages = "Say hello",
    callback = function(ev) seen_events <<- seen_events + 1L
  )

  expect_equal(seen_events, 4L)
  expect_equal(nodecode_reasoning(resp), "Step 1")
  expect_equal(nodecode_text(resp), "Hello")
  expect_equal(length(nodecode_tool_calls(resp)), 1L)
  expect_equal(nodecode_tool_calls(resp)[[1L]][["function"]]$arguments, '{"x":1}')
  expect_equal(nodecode_token_usage(resp)$prompt_tokens, 200L)
})

test_that("nodecode_conversation tracks multi-turn messages and cumulative cache usage", {
  turn_n <- 0L
  client <- nodecode_client(
    api_key = "sk-nc-key",
    transport = function(req) {
      turn_n <<- turn_n + 1L
      cached <- if (turn_n == 1L) 0L else 100L
      body <- sprintf(
        '{"id":"t%d","model":"nodecode-cyber-v1","choices":[{"index":0,"message":{"role":"assistant","content":"Reply %d"}}],"usage":{"prompt_tokens":120,"completion_tokens":20,"prompt_tokens_details":{"cached_tokens":%d}}}',
        turn_n, turn_n, cached
      )
      list(status = 200L, headers = list(), body = charToRaw(body))
    }
  )

  conv <- nodecode_conversation(client, system = "System rules.")
  conv <- nodecode_turn(conv, "First question")
  conv <- nodecode_turn(conv, "Follow-up")

  expect_equal(conv$turns, 2L)
  expect_equal(length(conv$messages), 5L)
  expect_equal(conv$total_usage$prompt_tokens, 240)
  expect_equal(conv$total_usage$cached_tokens, 100)
  expect_equal(nodecode_text(conv$last_response), "Reply 2")
})
