test_that("JSON recovery respects quoted braces and strict parsing rejects surrounding text", {
  text <- 'Answer: {"mark":"}","score":3} end'
  expect_equal(llm_parse_structured(text), list(mark = "}", score = 3))
  expect_null(llm_parse_structured(text, strict_only = TRUE))
  d <- data.frame(response_text = c('{"code":"5.10"}', '{"code":"other"}', 'unfinished'))
  out <- llm_parse_structured_col(d, fields = "code")
  expect_equal(out$structured_ok, c(TRUE, TRUE, FALSE))
  expect_identical(out$code, c("5.10", "other", NA_character_))
})

test_that("JSON validation distinguishes a wrong type from an unreadable answer", {
  skip_if_not_installed("jsonvalidate")
  schema <- list(type = "object", properties = list(score = list(type = "number")))
  d <- data.frame(response_text = c('{"score":4}', '{"score":"high"}', '?'))
  parsed <- llm_parse_structured_col(d, fields = "score")
  out <- llm_validate_structured_col(parsed, schema)
  expect_equal(out$structured_ok, c(TRUE, TRUE, FALSE))
  expect_equal(out$structured_valid, c(TRUE, FALSE, FALSE))
  expect_equal(is.na(out$structured_error), c(TRUE, FALSE, FALSE))
})

test_that("Tag extraction keeps partial answers and protects existing columns", {
  text <- "<city>Lima</city><rank>2</rank>"
  expect_equal(llm_parse_tags(text, "city"), list(city = "Lima"))
  d <- data.frame(rank = 10, response_text = c(text, "<city>Oslo</city>"))
  expect_warning(out <- llm_parse_tags_col(d, c("city", "rank")))
  expect_equal(out$tags_ok, c(TRUE, FALSE))
  expect_equal(out$city, c("Lima", "Oslo"))
  expect_equal(out$rank, c(10, 10))
  expect_equal(out$rank_1, c(2, NA))
})

test_that("Structured calls expose parsed fields alongside the original reply", {
  cfg <- example_config()
  json <- enable_structured_output(cfg)
  expect_equal(json$model_params$response_format$type, "json_object")
  expect_null(disable_structured_output(json)$model_params$response_format)
  local_replies('{"n":2}', '{"n":3}', '{"n":4}')
  v <- llm_fn_structured("A", "{x}", cfg, .fields = "n")
  expect_equal(v$n, 2)
  d <- llm_mutate_structured(data.frame(x = "B"), answer, "{x}", .config = cfg,
                             .fields = c(count = "n"))
  expect_equal(d$count, 3)
  expect_equal(d$answer, '{"n":3}')
  grid <- build_factorial_experiments(list(cfg), "C")
  p <- call_llm_par_structured(grid, .fields = "n")
  expect_s3_class(p, "llmr_experiment")
  expect_equal(p$n, 4)
})

test_that("Tagged calls support parsed objects and named fields", {
  cfg <- example_config()
  local_replies("<city>Lima</city>", "<city>Oslo</city>", "<city>Rome</city>")
  v <- llm_fn_tags("A", "{x}", cfg, .tags = "city", .return = "object")
  expect_equal(v[[1]]$city, "Lima")
  d <- llm_mutate_tags(data.frame(x = "B"), answer, "{x}", .config = cfg,
                       .tags = "city", .fields = c(capital = "city"))
  expect_equal(d$capital, "Oslo")
  grid <- build_factorial_experiments(list(cfg), "C")
  p <- call_llm_par_tags(grid, .tags = "city")
  expect_s3_class(p, "llmr_experiment")
  expect_equal(p$city, "Rome")
})

test_that("Replicated fields use the field name and the draw number", {
  local_replies("<vote>yes</vote>", "<vote>no</vote>", '{"n":3}', '{"n":7}')
  d <- data.frame(item = "A")
  tags <- llm_replicate(d, answer, .config = example_config(), .times = 2,
                        .messages = c(user = "{item}"), .tags = "vote")
  expect_equal(c(tags$vote_1, tags$vote_2), c("yes", "no"))
  json <- llm_replicate(d, answer, "{item}", example_config(), .times = 2,
                        .structured = TRUE, .fields = c(count = "n"))
  expect_equal(c(json$count_1, json$count_2), c(3, 7))
})

test_that("The judge receives the target text and returns the score", {
  sent <- local_replies("<reasoning>Clear</reasoning><score>4</score>")
  d <- data.frame(answer = "Example answer")
  out <- llm_judge(d, answer, example_config(), "Rate {.target}")
  turns <- sent()[[1]]$messages
  expect_match(tail(turns, 1)[[1]]$content, d$answer)
  expect_equal(out$score, 4)
  expect_equal(out$answer, d$answer)
})

test_that("Skipping missing input preserves vector positions without sending a call", {
  sent <- local_replies("A", "B")
  x <- c("a", NA, "b")
  expect_equal(llm_fn(x, "{x}", example_config(), .na_action = "skip"), c("A", NA, "B"))
  expect_error(llm_fn(x, "{x}", example_config(), .na_action = "error"))
  expect_length(sent(), 2)
})
