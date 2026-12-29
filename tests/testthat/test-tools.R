test_that("A saved pause resumes the pending tool once with approved arguments", {
  sent <- local_replies(tool_reply('{"id":2}'), "Found")
  seen <- numeric()
  lookup <- llm_tool(function(id) {
    seen <<- c(seen, id)
    paste("row", id)
  }, "lookup", "Find a row", list(id = list(type = "number")))
  cfg <- example_config()
  pause <- function(call, loop) if (!is.null(call)) list(action = "pause")
  x <- call_llm_tools(cfg, "Find", lookup, on_tool_call = pause)
  expect_equal(x$tool_loop$status, "paused")
  expect_length(seen, 0)
  expect_equal(tool_calls(x)[[1]]$arguments$id, 2)
  path <- withr::local_tempfile()
  saveRDS(x$tool_loop$state, path)

  edit <- function(call, loop) if (!is.null(call)) list(action = "edit", arguments = list(id = 7))
  y <- call_llm_tools(cfg, NULL, lookup, state = readRDS(path), on_tool_call = edit)
  expect_equal(seen, 7)
  expect_equal(y$tool_history$result, "row 7")
  expect_equal(y$tool_history$round, 1)
  expect_equal(y$tool_loop$model_calls, 2)
  expect_length(y$tool_loop$records, 2)
  expect_equal(y$tool_loop$sent, 14)
  expect_equal(tokens(y)$sent, 8)
  expect_equal(as.character(y), "Found")
  turns <- sent()[[2]]$messages
  expect_equal(turns[[2]]$tool_calls[[1]][["function"]]$arguments, '{"id":2}')
  expect_equal(turns[[3]]$tool_call_id, "call-1")
})

test_that("A denial counts against the tool limit and prevents execution", {
  local_replies(tool_reply("{}"), "Denied", tool_reply("{}"))
  ran <- FALSE
  lookup <- llm_tool(function() ran <<- TRUE, "lookup", "Find a row")
  deny <- function(call, loop) if (!is.null(call)) list(action = "deny", message = "Private")
  out <- call_llm_tools(example_config(), "Find", lookup, on_tool_call = deny)
  expect_equal(out$tool_loop$tool_calls, 1)
  expect_equal(out$tool_history$result, "Private")
  expect_error(call_llm_tools(example_config(), "Find", lookup, max_tool_calls = 0),
               class = "llmr_tool_limit")
  expect_false(ran)
})

test_that("A tool never runs with incomplete or imprecise arguments", {
  local_replies(tool_reply('{"id":'), "A", tool_reply('{"id":9007199254740993}'), "B",
                tool_reply('{"id":2}', "length"), "C")
  ran <- FALSE
  lookup <- llm_tool(function(id = 1) ran <<- TRUE, "lookup", "Find a row")
  for (question in c("Incomplete", "Large integer", "Cut short")) {
    out <- call_llm_tools(example_config(), question, lookup)
    expect_equal(out$tool_loop$tool_calls, 0)
    expect_equal(nrow(out$tool_history), 1)
  }
  expect_false(ran)
})

test_that("Gemini receives the original thought signature with the tool result", {
  sent <- local_replies(json_reply('{"candidates":[{"content":{"role":"model","parts":[{
    "thoughtSignature":"signature","functionCall":{"name":"lookup","args":{"id":2}}}]}}]}'),
    json_reply('{"candidates":[{"content":{"role":"model","parts":[{"text":"Found"}]}}]}'))
  lookup <- llm_tool(function(id) paste("row", id), "lookup", "Find a row",
                     list(id = list(type = "number")))
  out <- call_llm_tools(example_config("gemini", "gemini-3-flash"), "Find", lookup)
  expect_equal(sent()[[2]]$contents[[2]]$parts[[1]]$thoughtSignature, "signature")
  expect_equal(out$tool_history$result, "row 2")
  expect_equal(out$tool_loop$n_unknown_usage, 2)
  expect_true(is.na(out$tool_loop$sent))
})
