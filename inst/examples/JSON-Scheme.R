library(LLMR)

sentences <- data.frame(sentence = c("Cats are lovely.", "Dogs are loyal.", "Cars don't fly."))
schema <- list(
  type = "object",
  properties = list(
    family = list(type = "string", description = "Zoological family or 'none'"),
    rationale = list(type = "string")
  ),
  required = list("family", "rationale"),
  additionalProperties = FALSE
)

configs <- list(
  llm_config("openai", "gpt-6-luna"),
  llm_config("anthropic", "claude-sonnet-5-6", reasoning_effort = "low"),
  llm_config("gemini", "gemini-3.5-flash-lite")
)
ask <- paste("Give the animal's family or 'none' if there is no animal.",
             "Return JSON with family and rationale. Sentence: {sentence}")

# Code each sentence with one model.
coded <- llm_mutate_structured(sentences, answer, ask, .config = configs[[1]],
                               .schema = schema)
print(coded[c("sentence", "answer_ok", "structured_ok", "structured_valid", "family")])

# Repeat each combination twice. The parallel helper fills {sentence}
# from the matching row and extracts the fields. Check the schema in R.
design <- build_factorial_experiments(configs, ask, repetitions = 2)
experiments <- tidyr::expand_grid(design, sentences)
results <- call_llm_par_structured(experiments, schema = schema, max_workers = 2)
checked <- llm_validate_structured_col(results, schema)
print(checked[c("model", "sentence", "family", "rationale", "structured_valid")])

# A vector uses {x} for the value of each element.
out <- llm_fn_structured(sentences$sentence, sub("{sentence}", "{x}", ask, fixed = TRUE),
                         configs[[2]], .schema = schema, .fields = "family")
print(out[c("response_text", "structured_ok", "structured_valid", "family")])
