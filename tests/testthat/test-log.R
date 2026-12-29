test_that("The log preserves the raw reply and the messages for another model", {
  path <- withr::local_tempfile()
  body <- '{"choices":[{"message":{"content":"Original"},"finish_reason":"stop"}],"p":0.1234567}'
  sent <- local_replies(json_reply(body))
  cfg <- example_config(temperature = 0.1234567, response_modifier = function(x) {
    x$choices[[1]]$message$content <- "Edited"
    x
  })
  llm_log_enable(path)
  reply <- call_llm(cfg, "Question")
  expect_equal(as.character(reply), "Edited")
  log <- llm_log_read(path)
  expect_s3_class(log, "llmr_experiment")
  expect_identical(log$record[[1]], jsonlite::parse_json(readLines(path)))
  expect_equal(log$record[[1]]$response, body)
  expect_equal(log$record[[1]]$request$temperature, 0.1234567)
  expect_false(grepl("fixture-value", readLines(path)))
  expect_equal(log$messages[[1]], c(user = "Question"))
  expect_equal(log$response_text, "Original")
  expect_equal(log$response[[1]]$raw_json, body)

  llm_log_enable(path, reuse = "only")
  original <- call_llm(example_config(temperature = 0.1234567), "Question")
  expect_equal(as.character(original), "Original")
  expect_true(original$reused)
  expect_length(sent(), 1)
})

test_that("Reuse reads repeated questions in order and sends only missing draws", {
  path <- withr::local_tempfile()
  sent <- local_replies("A", "B", "C")
  cfg <- example_config()
  llm_log_enable(path)
  first <- call_llm_broadcast(cfg, c("Q", "Q"))
  llm_log_enable(path, reuse = TRUE)
  more <- call_llm_broadcast(cfg, rep("Q", 3))
  expect_equal(more$response_text, c("A", "B", "C"))
  expect_equal(diagnostics(more)$n_reused, 2)
  expect_equal(llm_usage(more)$total_tokens, 30)

  llm_log_enable(path, reuse = "only")
  expect_error(call_llm(example_config(temperature = 1), "Q"), class = "llmr_reuse_miss")
  expect_error(call_llm(cfg, "Q!"), class = "llmr_reuse_miss")
  read <- call_llm(cfg, "Q")
  # The file stores whole seconds.
  expect_identical(floor(as.numeric(read$ts)), floor(as.numeric(first$response[[1]]$ts)))
  saved <- llm_log_disable()
  expect_false(llm_log_active()$active)
  llm_log_enable(saved)
  expect_equal(llm_log_active()$reuse, "only")
  expect_equal(as.character(call_llm(cfg, "Q")), "B")
  last <- call_llm_broadcast(cfg, c("Q", "Q"))
  expect_equal(last$response_text, c("C", NA))
  expect_equal(last$finish_reason, c("stop", "error:reuse_miss"))
  expect_length(sent(), 3)
})

test_that("A metadata-only log omits both sides of the conversation", {
  path <- withr::local_tempfile()
  local_replies("private-response")
  llm_log_enable(path, include_messages = FALSE)
  expect_equal(suppressMessages(llm_log_status()), normalizePath(path, winslash = "/"))
  call_llm(example_config(), "private-question")
  log <- llm_log_read(path)
  expect_false(grepl("private-question|private-response|fixture-value", readLines(path)))
  expect_null(log$record[[1]][["request"]])
  expect_null(log$record[[1]][["response"]])
  expect_null(log$messages[[1]])
  expect_null(log$response[[1]])
  expect_equal(llm_usage(log)$total_tokens, 10)
  expect_error(llm_log_enable(path, include_messages = FALSE, reuse = TRUE))
})

test_that("Recovery warns with the damaged line number and keeps both neighbors", {
  path <- withr::local_tempfile()
  record <- '{"schema_version":"1.0","kind":"call","provider":"openai","model":"demo","status":200}'
  for (bad in c('{"kind":', '{"kind":"call","text":[]}', '{"kind":"call","usage":{"sent":"bad"}}')) {
    writeLines(c(record, "", bad, record), path)
    expect_error(llm_log_read(path))
    expect_warning(out <- llm_log_read(path, strict = FALSE), "line 3")
    expect_equal(nrow(out), 2L)
  }
  expect_equal(out$record[[2]]$schema_version, "1.0")
})

test_that("Text and roles survive a trip through the log", {
  path <- withr::local_tempfile()
  local_replies("ok")
  turns <- c(developer = "Guide", system = "Task", user = strrep("ACGT", 1075))
  llm_log_enable(path)
  call_llm(example_config(prompt_cache_key = "routing"), turns)
  expect_identical(llm_log_read(path)$messages[[1]], turns)
})

test_that("The log names attached files and leaves out their contents", {
  path <- withr::local_tempfile()
  image <- withr::local_tempfile(fileext = ".png")
  writeBin(charToRaw("pixels"), image)
  local_replies("A cat", "A cat", tool_reply('{"x":"A"}'), "A cat")
  look <- llm_tool(function(x) x, "lookup", "Look", list(x = list(type = "string")))
  llm_log_enable(path)
  call_llm(example_config(), c(user = "Describe the picture.", file = image))
  call_llm_broadcast(example_config(), list(c(user = "Again.", file = image)))
  call_llm_tools(example_config(), c(user = "Look.", file = image), look)
  log <- llm_log_read(path)
  expect_equal(unlist(lapply(log$record, `[[`, "files")), rep(image, 4))
  expect_false(any(grepl(jsonlite::base64_enc(charToRaw("pixels")), readLines(path), fixed = TRUE)))
})

test_that("Failed calls omit private settings from the log", {
  path <- withr::local_tempfile()
  refused <- json_reply('{"error":{"message":"No access","sent":"Authorization: marker"}}', 401)
  local_replies(function(req) if (grepl("url", req$body$data$messages[[1]]$content))
    stop("Cannot reach ", req$url) else refused)
  cfg <- example_config(base_url = "https://example.invalid/?key=marker",
                        gateway = list(auth = "marker", headers = list(Authorization = "marker")))
  llm_log_enable(path)
  expect_error(call_llm(cfg, "url"), "Cannot reach")
  expect_error(call_llm(cfg, "Q"), "No access")
  expect_equal(llm_log_read(path)$success, c(FALSE, FALSE))
  expect_false(any(grepl("marker", readLines(path))))
})
