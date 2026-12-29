test_that("nodecode_client redacts API key on print and normalizes base_url", {
  c1 <- nodecode_client(api_key = "sk-nc-supersecret", base_url = "https://api.nodecode.ai/v1/")
  expect_s3_class(c1, "nodecode_client")
  expect_equal(c1$base_url, "https://api.nodecode.ai/v1")
  out <- paste(capture.output(print(c1)), collapse = "\n")
  expect_false(grepl("supersecret", out, fixed = TRUE))
  expect_match(out, "redacted")
})

test_that("typed API errors decode 401, 402 refill metadata, and 429 cleanly", {
  mk_client <- function(status, body, req_id = "req_123") {
    nodecode_client(
      api_key = "sk-nc-test",
      transport = function(req) {
        list(
          status = status,
          headers = list("x-request-id" = req_id),
          body = charToRaw(body)
        )
      }
    )
  }

  err402 <- tryCatch(
    nodecode_usage(mk_client(
      402L,
      '{"error":{"message":"Balance too low","type":"billing_error","code":"insufficient_balance","refill":{"url":"https://nodecode.ai/account/top-up","min_usd":5,"x402_topup_url":"https://nodecode.ai/api/v1/agent/x402/topup"}}}'
    )),
    error = function(e) e
  )
  expect_true(is_nodecode_api_error(err402))
  expect_true(is_nodecode_insufficient_balance(err402))
  expect_false(is_nodecode_rate_limited(err402))
  expect_equal(err402$status_code, 402L)
  expect_equal(err402$request_id, "req_123")
  expect_equal(err402$refill$min_usd, 5)
  expect_equal(err402$refill$x402_topup_url, "https://nodecode.ai/api/v1/agent/x402/topup")

  err401 <- tryCatch(
    nodecode_usage(mk_client(401L, '{"error":{"message":"Invalid key","code":"unauthorized"}}')),
    error = function(e) e
  )
  expect_true(is_nodecode_unauthorized(err401))

  err429 <- tryCatch(
    nodecode_usage(mk_client(429L, '{"error":{"message":"Too many concurrent requests"}}')),
    error = function(e) e
  )
  expect_true(is_nodecode_rate_limited(err429))
})

test_that("transport errors are wrapped in nodecode_transport_error", {
  c_bad <- nodecode_client(
    api_key = "",
    transport = function(req) stop("simulated DNS timeout")
  )
  err <- tryCatch(nodecode_models(c_bad), error = function(e) e)
  expect_true(is_nodecode_transport_error(err))
  expect_match(conditionMessage(err), "simulated DNS timeout")
})
