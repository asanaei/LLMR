test_that("Labels match whole answers and retain the original text and call outcome", {
  sent <- local_replies(" **YES.** ", "not yes", "yes or no", "no?",
                        json_reply('{"error":{"message":"Invalid"}}', 400))
  d <- data.frame(item = letters[1:5])
  labels <- c("yes", "no")
  out <- llm_mutate(d, vote, "{item}", .config = example_config(), .labels = labels, tries = 1)
  expect_identical(out$vote, factor(c("yes", NA, NA, NA, NA), levels = labels))
  expect_equal(out$vote_raw, c(" **YES.** ", "not yes", "yes or no", "no?", NA))
  expect_equal(out$vote_ok, c(TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_equal(sent()[[1]]$messages[[1]]$content, "a")
  expect_equal(diagnostics(out)$n_unmatched, 3)
  expect_equal(diagnostics(out)$n_failed, 1)
  expect_match(report(out), "vote")
})

test_that("Numeric and ordered labels retain their scales across writing systems", {
  local_replies("\u06f2", "1.0", "\u0643\u200c\u064a")
  cfg <- example_config()
  score <- llm_mutate(data.frame(x = 1:2), result, "{x}", .config = cfg, .labels = 1:3)
  expect_identical(score$result, c(2L, 1L))
  # Arabic Kaf and Yeh with a join control match their Persian counterparts.
  scale <- ordered(c("\u06a9\u06cc", "other"), levels = c("other", "\u06a9\u06cc"))
  label <- llm_mutate(data.frame(x = 1), code, "{x}", .config = cfg, .labels = scale)
  expect_identical(label$code, scale[1])
})

test_that("The preview flags missing labels and coding rejects ambiguous choices", {
  sent <- local_replies()
  d <- data.frame(x = "yes")
  cfg <- example_config()
  expect_false(llm_preview(d, "{x}", .labels = c("yes", "no"))$ok)
  expect_error(llm_mutate(d, code, "{x}", .config = cfg, .labels = c("yes", "YES.")))
  expect_error(llm_mutate(d, code, "{x}", .config = cfg, .labels = "yes", .tags = "vote"))
  expect_length(sent(), 0)
})

test_that("Replicates repeat each rendered question and preserve existing columns", {
  sent <- local_replies("Yes", "no", "unclear", "yes")
  d <- data.frame(item = c("A", "B"), vote = c(8, 9))
  path <- withr::local_tempfile()
  code <- function() {
    llm_replicate(d, vote, "{seq_along(item)} {item}", example_config(),
                  .times = 2, .labels = c("yes", "no"))
  }
  llm_log_enable(path)
  x <- code()
  expect_equal(vapply(sent(), function(b) b$messages[[1]]$content, ""),
               c("1 A", "2 B", "1 A", "2 B"))
  expect_equal(x$vote, d$vote)
  expect_equal(as.character(x$vote_1), c("yes", "no"))
  expect_equal(as.character(x$vote_2), c(NA, "yes"))
  expect_equal(x$vote_raw_2, c("unclear", "yes"))
  expect_equal(diagnostics(x)$n_calls, 4)

  withr::local_envvar(LLMR_EXAMPLE = NA_character_)
  llm_log_enable(path, reuse = "only")
  again <- code()
  expect_identical(again$vote_2, x$vote_2)
  expect_equal(diagnostics(again)$n_reused, 4)
  expect_length(sent(), 4)
})

test_that("Agreement excludes missing votes and leaves ties unresolved", {
  x <- data.frame(v_1 = c(" YES ", "no", NA), v_2 = c("yes", "yes", NA),
                  v_3 = c("yes", NA, NA), human = c("yes", "no", "yes"))
  a <- llm_agreement(x, prefix = "v", reference = "human")
  expect_s3_class(a, "llmr_agreement")
  expect_equal(a$by_row$majority, c("yes", NA, NA))
  expect_equal(a$by_row$tie, c(FALSE, TRUE, NA))
  expect_equal(a$summary$mean_pairwise_agreement, 0.5)
  expect_equal(a$reference$n_unresolved[a$reference$column == "majority"], 2)
  pair <- llm_agreement(x, cols = c("v_1", "v_2"))
  expect_equal(pair$summary$krippendorff_alpha, 0)
})

test_that("Reference accuracy counts unresolved answers and excludes missing references", {
  d <- data.frame(model = c("yes", "yes", NA, "no"), human = c("YES.", "no", "no", NA))
  a <- llm_agreement(d, cols = "model", reference = "human")
  expect_equal(a$reference$n_missing_reference, 1)
  expect_equal(a$reference$accuracy, 1 / 3)
  expect_equal(a$reference$accuracy_resolved, 1 / 2)
  expect_equal(a$confusion$model["no", "yes"], 1)
  no <- a$by_label[a$by_label$label == "no", ]
  expect_equal(no$n_reference, 2)
  expect_equal(no$recall, 0)
  expect_true(is.na(no$precision))
  expect_true(is.na(no$f1))
  d$human[1] <- "maybe"
  expect_error(llm_agreement(d, cols = "model", reference = "human"))
})
