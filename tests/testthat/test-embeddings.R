test_that("A log returns embedding vectors in input order across requests", {
  cfg <- example_config(model = "text-embedding-3-small")
  path <- withr::local_tempfile()
  sent <- local_replies(json_reply('{"data":[{"index":1,"embedding":[2,4]}]}'),
                        json_reply('{"data":[{"index":0,"embedding":[3,5]}]}'))
  docs <- c(file = "A", other = "B", last = "C")
  llm_log_enable(path)
  x <- get_batched_embeddings(docs, cfg, batch_size = 2)
  expect_equal(rownames(x), names(docs))
  expect_equal(unname(x[, 1]), c(NA, 2, 3))
  expect_equal(unname(parse_embeddings(llm_log_read(path))), unname(x))
  llm_log_enable(path, reuse = "only")
  expect_identical(get_batched_embeddings(docs, cfg, batch_size = 2), x)
  expect_length(sent(), 2)
})

test_that("Embeddings follow provider indices and leave NA rows for null vectors", {
  reply <- list(data = list(list(index = 2, embedding = c(5, 6)),
                            list(index = 0, embedding = c(1, 2)),
                            list(index = 1, embedding = NULL)))
  expected <- rbind(c(1, 2), c(NA, NA), c(5, 6))
  expect_equal(unname(parse_embeddings(reply)), expected)
  reply$data <- setNames(reply$data[1:2], c("last", "first"))
  expect_equal(unname(parse_embeddings(reply)), expected)

  cfg <- example_config(model = "text-embedding-3-small")
  path <- withr::local_tempfile()
  local_replies(json_reply(reply), json_reply('{"error":{"message":"Busy"}}', 503))
  llm_log_enable(path)
  x <- get_batched_embeddings(letters[1:4], cfg, batch_size = 3, tries = 1)
  expect_equal(unname(x), rbind(expected, c(NA, NA)))
  expect_equal(colnames(x), c("v1", "v2"))
  expect_warning(saved <- parse_embeddings(llm_log_read(path)))
  expect_equal(unname(saved), unname(x))
})

test_that("An embedding run with no usable batch raises an error", {
  cfg <- example_config(model = "text-embedding-3-small")
  local_replies(json_reply('{"data":[]}'), json_reply('{"error":{"message":"Invalid"}}', 401))
  expect_error(get_batched_embeddings("A", cfg, tries = 1))
  expect_error(get_batched_embeddings("B", cfg, tries = 1), class = "llmr_api_auth_error")
})

test_that("A missing pooling type raises an API parameter error", {
  withr::local_envvar(LLAMACPP_API_KEY = "")
  withr::local_options(llmr.local_dir = withr::local_tempdir())
  local_replies(json_reply('{"error":{"message":"No pooling type"}}', 400))
  cfg <- llm_config("llamacpp", "bge-m3", embedding = TRUE,
                    api_url = "https://example.invalid/v1/embeddings")
  expect_error(get_batched_embeddings("A", cfg), class = "llmr_api_param_error")
})
