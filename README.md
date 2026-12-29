# LLMR <img src="man/figures/logo.png" align="right" width="120" alt="LLMR icon" />

[![CRAN status](https://www.r-pkg.org/badges/version/LLMR)](https://CRAN.R-project.org/package=LLMR)
[![R-CMD-check](https://github.com/asanaei/LLMR/workflows/R-CMD-check/badge.svg)](https://github.com/asanaei/LLMR/actions)

LLMR helps you study text in R with hosted or local language models.
You can code survey answers in a data frame and compare the codes with
human judgments. A local log lets you repeat an analysis with the same
replies.

```r
install.packages("LLMR")
```

## Code survey answers

This example sends each comment to a model on Groq. [Set up a
model](https://asanaei.github.io/LLMR/articles/setup.html) shows how to
get a key.

```r
library(LLMR)

answers <- data.frame(text = c("The new bus line is a relief.",
                               "Fares went up again."))
cfg <- llm_config("groq", "openai/gpt-oss-20b")
coded <- llm_mutate(
  answers, tone,
  prompt = "Comment: {text}\nIs the tone positive, negative, or neutral?",
  .system_prompt = "Answer with one word.",
  .config = cfg, .labels = c("positive", "negative", "neutral")
)
coded[c("text", "tone")]
```

## Compare survey comments without an API key

Which comments have similar meanings? An embedding model represents each
comment as a vector of numbers. Run this example at the R console. LLMR
asks before downloading the English model (31 MB) and the program that
runs it. The comments stay on your computer.

```r
library(LLMR)

comments <- c(wait = "The bus was late again.",
              delay = "I waited too long for the bus.",
              fare = "Tickets cost too much.")
cfg <- llm_config("llamacpp", "mxbai-embed-xsmall")
x <- get_batched_embeddings(comments, cfg)
stopifnot(all(is.finite(x)), all(rowSums(x^2) > 0))
round(tcrossprod(x / sqrt(rowSums(x^2))), 2)
```

The table gives the cosine similarity of each pair. Higher values mean
the model puts the comments closer together.

[Set up a model](https://asanaei.github.io/LLMR/articles/setup.html) or
[start coding a data frame](https://asanaei.github.io/LLMR/articles/quickstart.html).
The [worked study](https://asanaei.github.io/LLMR/articles/reproducibility-and-cost.html)
uses scripted replies and runs without a key or model download.
