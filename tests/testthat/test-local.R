test_that("An empty model directory reports no installation and protects unrelated files", {
  dir <- withr::local_tempdir()
  withr::local_options(llmr.local_dir = dir)
  expect_equal(llm_local_dir(), normalizePath(dir, winslash = "/"))
  models <- llm_local_models()
  expect_true(all(c("chat", "embedding") %in% models$kind))
  expect_false(any(models$installed))
  expect_false(llm_local_ready())
  expect_true(is.na(llm_local_status()$runtime))
  expect_length(llm_local_stop(basename(tempfile())), 0)
  file <- file.path(dir, "notes")
  writeLines("keep", file)
  expect_error(llm_local_uninstall(all = TRUE))
  expect_true(file.exists(file))
})

test_that("Scripts require consent before installation or first use", {
  dir <- withr::local_tempdir()
  withr::local_options(llmr.local_dir = dir, knitr.in.progress = TRUE)
  expect_error(llm_local_install("qwen3-0.6b"))
  expect_error(llm_local_start("qwen3-0.6b"), class = "llmr_local_install_error")
  expect_error(call_llm(llm_config("llamacpp", "qwen3-0.6b"), "Question"),
               class = "llmr_local_install_error")
  expect_length(list.files(dir), 0)
})

test_that("Custom models need a single GGUF file inside the repository", {
  model <- llm_local_model("maker/demo", "files/Example.gguf", kind = "embedding")
  expect_s3_class(model, "llmr_local_model")
  expect_equal(model$name, "example")
  expect_equal(model$kind, "embedding")
  expect_error(llm_local_model("maker/demo", "../other.gguf"))
})

test_that("Local chat templates and token pieces preserve the supplied text", {
  cfg <- local_token_model()
  expect_equal(llm_render_template(cfg, "Choose", prefill = "B"), "Choose: B")
  pieces <- llm_tokenize(cfg, "BA")
  expect_equal(pieces$id, c(2, 1))
  expect_equal(pieces$bytes[[1]], charToRaw("B"))
  expect_equal(llm_detokenize(cfg, pieces$id), "BA")
})

test_that("Next-token and continuation scores keep the model's probability scale", {
  cfg <- local_token_model()
  next_word <- llm_next_token(cfg, prompt = "Choose", top_n = 2)
  expect_equal(next_word$prob, c(0.6, 0.2))
  expect_equal(attr(next_word, "llmr_local")$ctx, 512)
  score <- llm_score(cfg, "BA", prompt = "Choose")
  expect_equal(score$rank, c(2, 1))
  expect_equal(attr(score, "total_logprob"), log(0.2 * 0.6))
  choices <- llm_choice_probs(cfg, c("B", "A"), prompt = "Choose")
  expect_equal(choices$prob, c(0.25, 0.75))
})

test_that("A saved score needs no server or separate tokenization calls", {
  cfg <- local_token_model()
  path <- withr::local_tempfile()
  llm_log_enable(path)
  score <- llm_score(cfg, "BA", messages = "Choose")
  expect_equal(nrow(llm_log_read(path)), 2L)
  llm_log_enable(path, reuse = "only")
  again <- httr2::with_mocked_responses(function(req) stop("Unexpected request"),
                                         llm_score(cfg, "BA", messages = "Choose"))
  expect_identical(score$logprob, again$logprob)
  expect_error(llm_score(cfg, "BA", messages = "Choose", top_n = 2), class = "llmr_reuse_miss")
})

test_that("Each continuation keeps its seed and joins the prefill to the answer", {
  cfg <- local_token_model()
  out <- llm_continue(cfg, prompt = "Choose", prefill = "B", seed = 40, n = 2)
  expect_equal(out$seed, c(40, 41))
  expect_equal(out$text, c("BA", "BA"))
  expect_equal(out$finish_reason, c("stop", "stop"))
})

test_that("An incomplete next-token reply leaves the draw available", {
  cfg <- local_token_model()
  path <- withr::local_tempfile()
  llm_log_enable(path)
  bad <- function(req) json_reply(if (endsWith(req$url, "tokenize")) '{"tokens":[1]}' else '{}')
  expect_error(httr2::with_mocked_responses(bad, llm_next_token(cfg, prompt = "Choose")), "probabilities")
  llm_log_enable(path, reuse = TRUE)
  expect_equal(llm_next_token(cfg, prompt = "Choose")$id, 1:2)
  expect_equal(llm_failures(llm_log_read(path))$row, 1L)
})
