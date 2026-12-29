test_that("Rendering preserves roles and the requested row order", {
  d <- data.frame(city = c("Oslo", "Lima"), lang = c("Norwegian", "Spanish"))
  m <- llm_render_messages(d, .messages = c(system = "{lang}", user = "{city}"),
                           rows = c(2, 1))
  expect_identical(m, list(c(system = "Spanish", user = "Lima"),
                           c(system = "Norwegian", user = "Oslo")))
  expect_equal(llm_render_messages(d, "Visit {city}"), list("Visit Oslo", "Visit Lima"))
})

test_that("The preview identifies missing files and shows which rows share a call", {
  d <- data.frame(text = letters[1:3], image = tempfile(fileext = ".png"))
  files <- llm_preview(d, .messages = c(user = "{text}", file = "{image}"))
  expect_false(files$file_ok[1])
  expect_false(files$ok[1])
  packed <- llm_preview(d, "{text}", .rows_per_prompt = 2)
  expect_equal(packed$rowpack_id, c(1, 1, 2))
  expect_equal(packed$rowpack_row, c(1, 2, 1))
  expect_match(packed$rendered_preview[1], "<row_2>")
})

test_that("A transcript keeps the speaker's own words in the assistant role", {
  d <- data.frame(speaker = c("Ann", "Bo", "Kai"), text = c("Hello", "Hi", "Ready"))
  m <- transcript_as_messages(d, speaker = "Kai", system = "Host")
  expect_equal(vapply(m, function(x) x$role, ""), c("system", "user", "assistant", "user"))
  expect_match(m[[2]]$content, "Ann")
  expect_match(m[[2]]$content, "Bo")
  expect_equal(m[[3]]$content, "Ready")
  extra <- list(role = "user", content = "Go ahead")
  merged <- ensure_alternating_messages(c(m, list(extra)))
  expect_length(merged, 4)
  expect_match(merged[[4]]$content, extra$content)
})

test_that("Chat keeps completed turns and resets to the system message", {
  sent <- local_replies("First", json_reply('{"error":{"message":"Invalid"}}', 400),
                        chat_reply("Second", usage = NULL))
  chat <- chat_session(example_config(), system = "Host", quiet = TRUE, tries = 1)
  chat$send("A")
  expect_error(chat$send("Bad"), class = "llmr_api_error")
  chat$send("B")
  expect_equal(vapply(sent()[[3]]$messages, function(m) m$content, ""),
               c("Host", "A", "First", "B"))
  expect_equal(chat$tokens_received(), 2)
  expect_equal(chat$usage_unknown(), 1)
  chat$reset()
  expect_equal(chat$history_df()$content, "Host")
  expect_equal(chat$tokens_received(), 0)
})

test_that("Personas separate demographics from labeled answers and omit missing fields", {
  data(anes_2024_personas, package = "LLMR", envir = environment())
  expect_true(llm_validate_persona_frame(anes_2024_personas))
  expect_equal(nrow(llm_persona_overview(anes_2024_personas)), 100)
  row <- llm_persona_split(anes_2024_personas, 1)
  expect_true("Party identification" %in% names(row$responses))
  expect_false("ideology_score" %in% names(row$responses))

  d <- data.frame(age = 30, vote = "yes", income = NA)
  expect_setequal(llm_persona_demographic_fields(d), c("age", "income"))
  expect_equal(llm_persona_split(d, 1),
               list(demographics = c(age = "30"), responses = c(vote = "yes")))
  expect_error(llm_validate_persona_frame(d[0, ]))
})
