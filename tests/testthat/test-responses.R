test_that("A response keeps the served model and flags a reply cut short", {
  local_replies(chat_reply("Two", "length"))
  x <- call_llm(example_config(), "Count")
  expect_s3_class(x, "llmr_response")
  expect_identical(as.character(x), "Two")
  expect_equal(finish_reason(x), "length")
  expect_true(is_truncated(x))
  expect_equal(tokens(x)$total, 10)
  record <- llm_response_record(x)
  expect_true(record$success)
  expect_equal(record$model_version, "served-model")
  expect_equal(record$response_id, "reply-1")
  expect_equal(record$response_text, "Two")
  expect_false(llm_response_record(x, error = "Stopped")$success)
})

test_that("Gemini separates thoughts from visible words and counts both in the total", {
  sent <- local_replies(json_reply('{
    "candidates":[{"content":{"parts":[{"thought":true,"text":"Think"},{"text":"Four"}]},
                   "finishReason":"STOP"}],
    "usageMetadata":{"promptTokenCount":50,"candidatesTokenCount":1,
                     "thoughtsTokenCount":30,"totalTokenCount":81}}'))
  cfg <- example_config("gemini", "gemini-3-flash", reasoning_effort = "low")
  x <- call_llm(cfg, "Sum")
  expect_equal(tolower(sent()[[1]]$generationConfig$thinkingConfig$thinkingLevel), "low")
  expect_equal(x$thinking, "Think")
  expect_equal(as.character(x), "Four")
  expect_equal(tokens(x)[c("rec", "reasoning", "total")], list(rec = 1, reasoning = 30, total = 81))
})

test_that("Ordinary lists have no diagnostics, report or reset method", {
  expect_error(diagnostics(list()), class = "llmr_api_param_error")
  expect_error(report(list()), class = "llmr_api_param_error")
  expect_error(reset(list()), class = "llmr_api_param_error")
})

test_that("Missing usage stays unknown even when a reply has text", {
  local_replies(chat_reply("A", usage = list(prompt_tokens = 5)))
  x <- call_llm(example_config(), "Question")
  expect_equal(tokens(x)$sent, 5)
  expect_true(is.na(tokens(x)$rec))
  expect_true(is.na(diagnostics(x)$total_tokens))
  expect_equal(nrow(llm_logprobs(x)), 0)
})

test_that("Token probabilities retain the alternatives for each generated token", {
  local_replies(json_reply('{"choices":[{"message":{"content":"A"},"finish_reason":"stop",
    "logprobs":{"content":[{"token":"A","logprob":-0.2,
      "top_logprobs":[{"token":"B","logprob":-1.7}]}]}}]}'))
  p <- llm_logprobs(call_llm(example_config(logprobs = TRUE), "Pick"))
  expect_equal(p$token, "A")
  expect_equal(p$logprob, -0.2)
  expect_equal(p$top_logprobs[[1]]$token, "B")
})

test_that("A time limit ends the call without a second attempt", {
  sent <- local_replies(function(req) {
    timeout <- rlang::error_cnd("curl_error_operation_timedout",
      message = "Operation timed out after 12000 milliseconds with 0 bytes received")
    rlang::abort("Failed to perform HTTP request.", class = "httr2_failure", parent = timeout)
  })
  expect_error(call_llm_robust(example_config(timeout = 12), "Q", tries = 2, wait_seconds = 0),
               class = "llmr_api_timeout_error")
  expect_length(sent(), 1)
})

test_that("An empty reply or an error sent with status 200 is tried again", {
  path <- withr::local_tempfile()
  local_replies(json_reply("null"), json_reply('{"error":{"message":"Busy","code":502}}'), "Answer")
  llm_log_enable(path)
  x <- call_llm_robust(example_config(), "Question", tries = 3, wait_seconds = 0)
  expect_equal(as.character(x), "Answer")
  expect_equal(llm_log_read(path)$success, c(FALSE, FALSE, TRUE))
})

test_that("A retry after a server error leaves the next random draw alone", {
  sent <- local_replies(json_reply('{"error":{"message":"Busy"}}', 503), "Ready")
  withr::local_seed(110)
  expected <- runif(1)
  set.seed(110)
  x <- call_llm_robust(example_config(), "Q", tries = 2, wait_seconds = 0)
  expect_equal(as.character(x), "Ready")
  expect_length(sent(), 2)
  expect_identical(runif(1), expected)
})

test_that("A stream delivers chunks in order and exposes partial text on interruption", {
  skip_if(packageVersion("httr2") < "1.2.0", "Stream mocks require httr2 1.2.0")
  stream <- function(events) {
    bytes <- charToRaw(paste0("data: ", events, "\n\n", collapse = ""))
    httr2::response(headers = list(`Content-Type` = "text/event-stream"),
                    body = httr2::StreamingBody$new(rawConnection(bytes)))
  }
  first <- '{"choices":[{"index":0,"delta":{"content":"One"}}]}'
  last <- '{"choices":[{"index":0,"delta":{"content":" more"},"finish_reason":"stop"}]}'
  local_replies(stream(c(first, last, "[DONE]")), stream(first))
  path <- withr::local_tempfile()
  llm_log_enable(path)
  chunks <- character()
  collect <- function(chunk) chunks <<- c(chunks, chunk)
  reply <- call_llm_stream(example_config(), "Q", callback = collect)
  expect_equal(chunks, c("One", " more"))
  expect_equal(as.character(reply), "One more")
  expect_true(is.na(tokens(reply)$total))
  err <- expect_error(call_llm_stream(example_config(), "Q", callback = collect),
                      class = "llmr_stream_error")
  expect_equal(err$partial_text, "One")
  expect_equal(llm_log_read(path)$success, c(TRUE, FALSE))
  llm_log_enable(path, reuse = "only")
  chunks <- character()
  expect_true(call_llm_stream(example_config(), "Q", collect)$reused)
  expect_equal(chunks, c("One", " more"))
  expect_error(call_llm_stream(example_config(), "Q", collect), class = "llmr_reuse_miss")
})

test_that("A stream cut inside a character leaves a readable failure", {
  skip_if(packageVersion("httr2") < "1.2.0")
  path <- withr::local_tempfile()
  bytes <- c(charToRaw("data: "), as.raw(0xd8))
  local_replies(httr2::response(headers = list(`Content-Type` = "text/event-stream"),
                    body = httr2::StreamingBody$new(rawConnection(bytes))))
  llm_log_enable(path)
  expect_error(suppressWarnings(call_llm_stream(example_config(), "Q")), class = "llmr_stream_error")
  expect_false(llm_log_read(path)$success)
})
