test_that("Callers can restore the worker strategy after a reset", {
  original <- setup_llm_parallel(strategy = "sequential")
  withr::defer(future::plan(original))
  saved <- reset_llm_parallel()
  expect_s3_class(future::plan(), "sequential")
  future::plan(saved)
  expect_equal(future::nbrOfWorkers(), 1)
})

test_that("A factorial design pairs each question with each system and repetition", {
  grid <- build_factorial_experiments(list(example_config()), c("A", "B"),
                                      c("Short", "Long"), repetitions = 2)
  expect_equal(nrow(grid), 8)
  expect_true(all(table(grid$user_prompt_label, grid$system_prompt_label, grid$repetition) == 1))
  expect_equal(grid$messages[[1]], c(system = "Short", user = "A"))
})

test_that("A failed row keeps its place and only that row runs again on resume", {
  sent <- local_replies("First", json_reply('{"error":{"message":"Invalid"}}', 400),
                        chat_reply("Third", "length"), "Second")
  x <- tibble::tibble(id = c(9, 1, 7), config = list(example_config()),
                      messages = list("A", "B", "C"))
  withr::local_seed(110)
  expected <- runif(1)
  set.seed(110)
  out <- call_llm_par(x, tries = 1)
  expect_identical(runif(1), expected)
  expect_s3_class(out, "llmr_experiment")
  expect_equal(out$id, x$id)
  expect_equal(out$success, c(TRUE, FALSE, TRUE))
  expect_output(print(out), "3 runs | 2/3 successful", fixed = TRUE)
  expect_no_match(capture.output(print(dplyr::count(out, model, success))), "runs")
  expect_equal(out$response_text, c("First", NA, "Third"))
  expect_null(out$response[[2]])
  expect_equal(llm_failures(out, include = "truncated")$row, 3)
  failed <- llm_failures(out, include = "failed")
  expect_equal(failed$row, 2)
  expect_equal(failed$status_code, 400)
  expect_equal(diagnostics(out)$n_unknown_tokens, 1)
  expect_match(report(out), "served-model")

  fixed <- llm_par_resume(out)
  expect_equal(fixed$response_text, c("First", "Second", "Third"))
  expect_equal(fixed$success, rep(TRUE, 3))
  expect_equal(sent()[[4]]$messages[[1]]$content, "B")
  expect_identical(llm_par_resume(fixed), fixed)
  expect_length(sent(), 4)
})

test_that("Varying a rejected setting fails only the affected model before sending", {
  sent <- local_replies("Accepted")
  configs <- list(example_config("anthropic", "claude-opus-5-5", temperature = 0),
                  example_config(temperature = 0.5),
                  example_config("anthropic", "claude-opus-5-5", temperature = 0.7))
  out <- call_llm_compare(configs, "A")
  expect_equal(out$config_index, 1:3)
  expect_equal(out$response_text, c(NA, "Accepted", NA))
  expect_equal(out$finish_reason, c("error:param", "stop", "error:param"))
  expect_equal(out$bad_param, c("temperature", NA, "temperature"))
  expect_equal(out$error_code, c("llmr_not_sent", NA, "llmr_not_sent"))
  expect_length(sent(), 1)
})

test_that("A model sweep sends each requested model and preserves the base config", {
  sent <- local_replies("A", "B")
  cfg <- example_config()
  models <- c("gpt-4.1-nano", "gpt-4.1-mini")
  out <- call_llm_sweep(cfg, "model", models, "Pick")
  expect_equal(out$model, models)
  expect_equal(vapply(sent(), `[[`, "", "model"), models)
  expect_equal(cfg$model, "gpt-4.1-mini")
})

test_that("Packed replies match row numbers and count each call once", {
  local_replies("<row_2>South</row_2><row_1>North</row_1>")
  d <- data.frame(city = c("Oslo", "Lima"))
  out <- llm_mutate(d, hemisphere, "{city}", .config = example_config(), .rows_per_prompt = 2)
  expect_equal(out$hemisphere, c("North", "South"))
  expect_equal(out$hemisphere_rpi, 1:2)
  expect_equal(out$hemisphere_tot, c(10, NA))
  usage <- llm_usage(out)
  expect_equal(usage$rowpack_calls, 1)
  expect_equal(usage$n_unknown_tokens, 0)
  expect_equal(usage$total_tokens, 10)
})

test_that("Prices count cache reads and reasoning once under each provider's rules", {
  x <- data.frame(model = c("a", "b", "c"), provider = c("anthropic", "openai", "gemini"),
                  success = TRUE, finish_reason = "stop", sent_tokens = c(10, 10, 5),
                  rec_tokens = 2, cached_tokens = c(4, 4, NA), total_tokens = c(12, 12, 20))
  prices <- data.frame(model = x$model, input = 2, cached = 1, output = 5)
  # Claude excludes cache reads from input. Gemini bills 15 output tokens including thoughts.
  expect_equal(llm_usage(x, price_table = prices)$cost_estimate,
               (2 * (10 + 6 + 5) + 8 + 5 * (2 + 2 + 15)) / 1e6)
  prices$cached[1] <- NA
  expect_error(llm_usage(x, price_table = prices))
})
