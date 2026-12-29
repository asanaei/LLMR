test_that("A config keeps the key reference and masks a literal key", {
  cfg <- example_config(temperature = 0.2)
  expect_s3_class(cfg, "llm_config")
  expect_equal(cfg$api_key$ref, "LLMR_EXAMPLE")
  expect_equal(cfg$model_params$temperature, 0.2)

  expect_warning(literal <- llm_config("openai", "demo", api_key = "fixture-value"))
  expect_false(any(grepl("fixture-value", capture.output(print(literal)))))
  expect_error(llm_config("openai", "demo", timeout = 0), "timeout")
})

test_that("OpenAI receives the cap for each endpoint and keeps storage off by default", {
  sent <- local_replies("A", json_reply('{"object":"response","output":[{"type":"message",
    "content":[{"type":"output_text","text":"B"}]}],"status":"completed"}'))
  a <- call_llm(example_config(max_tokens = 19), "A")
  b <- call_llm(example_config(max_tokens = 23, use_responses_api = TRUE), "B")
  expect_equal(sent()[[1]]$max_completion_tokens, 19)
  expect_equal(sent()[[2]]$max_output_tokens, 23)
  expect_false(sent()[[1]]$store)
  expect_false(sent()[[2]]$store)
  expect_equal(a$adjustments$sent[a$adjustments$param == "max_tokens"], "max_completion_tokens")
  expect_equal(as.character(b), "B")
})

test_that("Claude records omitted settings and applies the request hook", {
  refusal <- json_reply('{"stop_reason":"refusal","content":[{"type":"text","text":"Declined"}]}')
  sent <- local_replies(refusal)
  cfg <- example_config("anthropic", "claude-opus-5-5", temperature = 0.2,
                        reasoning_effort = "high",
                        request_modifier = function(body) {
                          body$metadata <- list(user_id = "abc")
                          body
                        })
  out <- call_llm_broadcast(cfg, "A")
  body <- sent()[[1]]
  expect_null(body$temperature)
  expect_equal(body$max_tokens, 16000)
  expect_equal(body$output_config$effort, "high")
  expect_equal(body$metadata$user_id, "abc")
  changes <- out$response[[1]]$adjustments
  expect_true("temperature" %in% changes$param[changes$action == "dropped"])
  expect_equal(llm_usage(out)$n_filtered, 1)
  expect_match(report(out), "temperature")
})

test_that("A custom endpoint and no_change preserve model settings", {
  sent <- local_replies("A", "B")
  cfg <- example_config("openai", "gpt-5.4", temperature = 0.4,
                        base_url = "https://example.invalid/chat/completions")
  call_llm(cfg, "A")
  strict <- example_config("openai", "gpt-5.4", temperature = 0.4, no_change = TRUE)
  reply <- call_llm(strict, "B")
  expect_equal(sent()[[1]]$temperature, 0.4)
  expect_equal(sent()[[2]]$temperature, 0.4)
  expect_equal(nrow(reply$adjustments), 0)
})
