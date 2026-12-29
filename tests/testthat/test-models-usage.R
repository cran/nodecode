test_that("nodecode_models parses live pricing table and onboarding links", {
  body <- paste0(
    '{"object":"list","data":[',
    '{"id":"nodecode-cyber-v1","name":"Cyber v1","kind":"chat","context_length":1048576,',
    '"max_output_tokens":131072,"pricing":{"input_per_million":0.33,"cached_input_per_million":0.009,',
    '"output_per_million":1.32,"currency":"usd"}},',
    '{"id":"nodecode-image-v1","name":"Image v1","kind":"image","context_length":null,',
    '"max_output_tokens":null,"pricing":{"per_image":0.04,"currency":"usd"}}],',
    '"onboarding":{"openapi_url":"https://nodecode.ai/openapi.json"}}'
  )
  seen <- NULL
  client <- nodecode_client(
    api_key = "",
    transport = function(req) {
      seen <<- req
      list(status = 200L, headers = list(), body = charToRaw(body))
    }
  )

  res <- nodecode_models(client)
  expect_s3_class(res, "nodecode_model_list")
  expect_equal(seen$method, "GET")
  expect_equal(seen$url, "https://api.nodecode.ai/v1/models")
  expect_null(seen$headers$Authorization)

  df <- as.data.frame(res)
  expect_equal(nrow(df), 2L)
  expect_equal(df$id, c("nodecode-cyber-v1", "nodecode-image-v1"))
  expect_equal(df$cached_input_per_million[[1L]], 0.009)
  expect_equal(df$per_image[[2L]], 0.04)
  expect_equal(res$onboarding$openapi_url, "https://nodecode.ai/openapi.json")
})

test_that("nodecode_model URL-encodes model IDs and nodecode_usage converts micros", {
  seen_urls <- character(0)
  client <- nodecode_client(
    api_key = "sk-nc-abc",
    transport = function(req) {
      seen_urls <<- c(seen_urls, req$url)
      if (grepl("/models/", req$url, fixed = TRUE)) {
        return(list(status = 200L, headers = list(), body = charToRaw('{"id":"nodecode-cyber-v1","kind":"chat"}')))
      }
      list(
        status = 200L,
        headers = list(),
        body = charToRaw('{"object":"account.usage","pays":"balance","balance":[{"currency":"usd","micros":12500000}],"plan":{"name":"pro","used":10,"left":90,"running":1,"threads":4}}')
      )
    }
  )

  m <- nodecode_model("nodecode-cyber-v1", client = client)
  expect_equal(m$id, "nodecode-cyber-v1")

  u <- nodecode_usage(client)
  expect_s3_class(u, "nodecode_usage")
  expect_equal(u$balances$currency, "usd")
  expect_equal(u$balances$amount, 12.5)
  expect_true(any(grepl("/usage$", seen_urls)))
})

test_that("nodecode_estimate_cost handles standard and >262144 long-context cache rates", {
  std <- nodecode_estimate_cost(list(
    prompt_tokens = 100000L,
    completion_tokens = 1000L,
    prompt_tokens_details = list(cached_tokens = 80000L)
  ))
  expect_equal(std$cache_hit_rate, 0.8)
  expect_equal(std$uncached_input_usd, 0.02 * 0.33, tolerance = 1e-12)
  expect_equal(std$cached_input_usd, 0.08 * 0.009, tolerance = 1e-12)
  expect_equal(std$output_usd, 0.001 * 1.32, tolerance = 1e-12)

  long_ctx <- nodecode_estimate_cost(list(
    prompt_tokens = 300000L,
    completion_tokens = 0L,
    prompt_tokens_details = list(cached_tokens = 250000L)
  ))
  expect_equal(long_ctx$cached_input_usd, 0.25 * (0.009 * 4), tolerance = 1e-12)
})
