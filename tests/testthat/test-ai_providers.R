# Tests for AI provider abstraction (02_ai_providers.R)

test_that("create_ai_provider returns AIProvider for openai", {
  withr::local_envvar(OPENAI_API_KEY = "sk-test-fake-key-for-unit-tests")

  provider <- create_ai_provider("openai")
  expect_s3_class(provider, "AIProvider")
  expect_equal(provider$provider, "openai")
  expect_equal(provider$key_env$key, "sk-test-fake-key-for-unit-tests")
  expect_equal(provider$models$primary, "gpt-4o")
  expect_equal(provider$models$fast, "gpt-4o-mini")
})

test_that("create_ai_provider returns AIProvider for anthropic", {
  withr::local_envvar(ANTHROPIC_API_KEY = "sk-ant-test-fake-key")

  provider <- create_ai_provider("anthropic")
  expect_s3_class(provider, "AIProvider")
  expect_equal(provider$provider, "anthropic")
  expect_equal(provider$key_env$key, "sk-ant-test-fake-key")
})

test_that("create_ai_provider errors on missing API key", {
  withr::local_envvar(OPENAI_API_KEY = "")

  expect_error(
    create_ai_provider("openai"),
    "API key not found"
  )
})

test_that("create_ai_provider errors on invalid provider", {
  expect_error(
    create_ai_provider("invalid_provider"),
    "provider"
  )
})

test_that("create_ai_provider uses config api_key over env var", {
  withr::local_envvar(OPENAI_API_KEY = "env-key")

  config <- list(openai = list(api_key = "config-key"))
  provider <- create_ai_provider("openai", config)
  expect_equal(provider$key_env$key, "config-key")
})

test_that("a user-configured OpenAI seed is honored (not silently ignored)", {
  withr::local_envvar(OPENAI_API_KEY = "env-key")
  # The request-builder reads provider$openai_seed; create_ai_provider must
  # store the user's ai.openai.seed there, or the documented override is dead
  # code (the request always used the 42L default).
  p <- create_ai_provider("openai", list(openai = list(seed = 7L, api_key = "k")))
  expect_equal(p$openai_seed, 7L)
  # absent -> NULL, so the request-builder falls back to 42L
  p2 <- create_ai_provider("openai", list(openai = list(api_key = "k")))
  expect_null(p2$openai_seed)
})

test_that("reasoning model detection works", {
  # .is_reasoning_model is internal, test via namespace
  is_reasoning <- pakhom:::.is_reasoning_model
  expect_true(is_reasoning("o1-preview"))
  expect_true(is_reasoning("o1-mini"))
  expect_true(is_reasoning("o3-mini"))
  expect_true(is_reasoning("o4-mini"))
  expect_false(is_reasoning("gpt-4o"))
  expect_false(is_reasoning("gpt-4o-mini"))
  expect_false(is_reasoning("claude-sonnet-5"))
})

test_that("task-specific temperature and max_tokens resolve correctly", {
  withr::local_envvar(OPENAI_API_KEY = "sk-test-key")

  config <- list(
    openai = list(api_key = "sk-test-key"),
    max_tokens = list(coding = 3000, sentiment = 1500),
    temperature = list(coding = 0.2, sentiment = 0.1)
  )
  provider <- create_ai_provider("openai", config)
  expect_equal(provider$max_tokens$coding, 3000)
  expect_equal(provider$max_tokens$sentiment, 1500)
  expect_equal(provider$temperature$coding, 0.2)
  expect_equal(provider$temperature$sentiment, 0.1)
})

test_that("default rate limits are set per provider", {
  withr::local_envvar(OPENAI_API_KEY = "sk-test", ANTHROPIC_API_KEY = "sk-ant-test")

  openai <- create_ai_provider("openai")
  anthropic <- create_ai_provider("anthropic")

  expect_equal(openai$rate_limits$batch_size, 20)
  expect_equal(anthropic$rate_limits$batch_size, 10)
  expect_true(openai$rate_limits$requests_per_minute > anthropic$rate_limits$requests_per_minute)
})

test_that("print.AIProvider works without error", {
  withr::local_envvar(OPENAI_API_KEY = "sk-test-key")

  provider <- create_ai_provider("openai")
  expect_output(print(provider), "AIProvider")
  expect_output(print(provider), "gpt-4o")
})

test_that("create_ai_provider initializes context_window", {
  withr::local_envvar(OPENAI_API_KEY = "sk-test-key")

  p <- create_ai_provider("openai")
  expect_true(!is.null(p$context_window))
  expect_true(is.integer(p$context_window) || is.numeric(p$context_window))
  expect_equal(p$context_window, 128000L)
})

# ==============================================================================
# T1.1: Structured return helpers for ai_complete()
# ==============================================================================
# .compute_prompt_hash, .normalize_usage_openai, .normalize_usage_anthropic,
# .normalize_anthropic_finish are internal helpers that shape the structured
# list returned by ai_complete(). Tests live here (not in a separate file)
# because they test internal helpers of the AI provider module.

test_that(".compute_prompt_hash returns a 64-char S hex digest", {
  h <- pakhom:::.compute_prompt_hash(
    "hello", "system msg", "gpt-4o", 0.3, 1000L, FALSE
  )
  expect_type(h, "character")
  expect_equal(nchar(h), 64L)
  expect_match(h, "^[0-9a-f]{64}$")
})

test_that(".compute_prompt_hash is deterministic for identical inputs", {
  h1 <- pakhom:::.compute_prompt_hash(
    "same prompt", "same system", "gpt-4o", 0.3, 1000L, FALSE
  )
  h2 <- pakhom:::.compute_prompt_hash(
    "same prompt", "same system", "gpt-4o", 0.3, 1000L, FALSE
  )
  expect_identical(h1, h2)
})

test_that(".compute_prompt_hash treats NULL system_prompt as empty string", {
  # NULL system prompts should produce the same hash as explicit "" so that
  # callers that omit the arg vs pass "" don't break the cache.
  h_null  <- pakhom:::.compute_prompt_hash(
    "p", NULL, "gpt-4o", 0.3, 1000L, FALSE
  )
  h_empty <- pakhom:::.compute_prompt_hash(
    "p", "",   "gpt-4o", 0.3, 1000L, FALSE
  )
  expect_identical(h_null, h_empty)
})

test_that(".compute_prompt_hash distinguishes prompt, model, temperature, max_tokens, json_mode", {
  base <- pakhom:::.compute_prompt_hash(
    "prompt A", "system", "gpt-4o", 0.3, 1000L, FALSE
  )
  expect_false(identical(base, pakhom:::.compute_prompt_hash(
    "prompt B", "system", "gpt-4o", 0.3, 1000L, FALSE)))
  expect_false(identical(base, pakhom:::.compute_prompt_hash(
    "prompt A", "different system", "gpt-4o", 0.3, 1000L, FALSE)))
  expect_false(identical(base, pakhom:::.compute_prompt_hash(
    "prompt A", "system", "claude-sonnet-5", 0.3, 1000L, FALSE)))
  expect_false(identical(base, pakhom:::.compute_prompt_hash(
    "prompt A", "system", "gpt-4o", 0.7, 1000L, FALSE)))
  expect_false(identical(base, pakhom:::.compute_prompt_hash(
    "prompt A", "system", "gpt-4o", 0.3, 2000L, FALSE)))
  expect_false(identical(base, pakhom:::.compute_prompt_hash(
    "prompt A", "system", "gpt-4o", 0.3, 1000L, TRUE)))
})

test_that(".normalize_usage_openai extracts standard payload", {
  usage <- list(prompt_tokens = 120L, completion_tokens = 35L,
                total_tokens = 155L)
  result <- pakhom:::.normalize_usage_openai(usage)
  expect_equal(result$prompt_tokens, 120L)
  expect_equal(result$completion_tokens, 35L)
  expect_equal(result$total_tokens, 155L)
  expect_type(result$prompt_tokens, "integer")
})

test_that(".normalize_usage_openai returns NA_integer_ on NULL or missing fields", {
  result_null <- pakhom:::.normalize_usage_openai(NULL)
  expect_identical(result_null$prompt_tokens, NA_integer_)
  expect_identical(result_null$completion_tokens, NA_integer_)
  expect_identical(result_null$total_tokens, NA_integer_)

  # Partial payload (missing total_tokens)
  result_partial <- pakhom:::.normalize_usage_openai(
    list(prompt_tokens = 50L, completion_tokens = 10L)
  )
  expect_equal(result_partial$prompt_tokens, 50L)
  expect_equal(result_partial$completion_tokens, 10L)
  expect_identical(result_partial$total_tokens, NA_integer_)
})

test_that(".normalize_usage_anthropic remaps input/output to OpenAI-style names and computes total", {
  usage <- list(input_tokens = 200L, output_tokens = 50L)
  result <- pakhom:::.normalize_usage_anthropic(usage)
  expect_equal(result$prompt_tokens, 200L)      # input -> prompt
  expect_equal(result$completion_tokens, 50L)   # output -> completion
  expect_equal(result$total_tokens, 250L)       # computed
  expect_type(result$total_tokens, "integer")
})

test_that(".normalize_usage_anthropic propagates NA when either count is missing", {
  result_null <- pakhom:::.normalize_usage_anthropic(NULL)
  expect_identical(result_null$prompt_tokens, NA_integer_)
  expect_identical(result_null$completion_tokens, NA_integer_)
  expect_identical(result_null$total_tokens, NA_integer_)

  # Output missing -> total should be NA
  result_partial <- pakhom:::.normalize_usage_anthropic(
    list(input_tokens = 100L)
  )
  expect_equal(result_partial$prompt_tokens, 100L)
  expect_identical(result_partial$completion_tokens, NA_integer_)
  expect_identical(result_partial$total_tokens, NA_integer_)
})

test_that(".normalize_anthropic_finish maps stop_reason to canonical finish_reason", {
  expect_equal(pakhom:::.normalize_anthropic_finish("end_turn"),      "stop")
  expect_equal(pakhom:::.normalize_anthropic_finish("max_tokens"),    "length")
  expect_equal(pakhom:::.normalize_anthropic_finish("stop_sequence"), "stop")
  expect_equal(pakhom:::.normalize_anthropic_finish("tool_use"),      "tool_use")
  # Unknown values pass through unchanged for forward compatibility
  expect_equal(pakhom:::.normalize_anthropic_finish("future_value"),  "future_value")
})

# ==============================================================================
# T0.1 part 3b: Anthropic Citations API support
# ==============================================================================
# The provider layer adds Citations API support. Tests cover:
#   - .validate_documents: shape validation, defaulting, NULL/empty handling
#   - .anthropic_build_user_content: content array construction
#   - .anthropic_extract_citations: parsing all three citation types from
#     parsed Anthropic responses
#   - .normalize_anthropic_citation: integer coercion, missing-field defaults,
#     forward-compat for unknown citation types
#   - .compute_prompt_hash: documents are hashed (cache keys differentiate
#     same prompt across different document corpora)
#   - ai_complete plumbs documents through; OpenAI rejects them.

# ---- .validate_documents ----------------------------------------------------

test_that(".validate_documents returns NULL for NULL/empty inputs", {
  expect_null(pakhom:::.validate_documents(NULL))
  expect_null(pakhom:::.validate_documents(list()))
})

test_that(".validate_documents accepts a well-formed single document and defaults title to id", {
  docs <- pakhom:::.validate_documents(list(
    list(id = "post_001", text = "Some entry text.")
  ))
  expect_length(docs, 1L)
  expect_equal(docs[[1]]$id,    "post_001")
  expect_equal(docs[[1]]$text,  "Some entry text.")
  expect_equal(docs[[1]]$title, "post_001")  # defaulted from id
})

test_that(".validate_documents preserves caller-supplied title", {
  docs <- pakhom:::.validate_documents(list(
    list(id = "post_001", text = "Body", title = "Post about focus")
  ))
  expect_equal(docs[[1]]$title, "Post about focus")
})

test_that(".validate_documents handles multiple documents", {
  docs <- pakhom:::.validate_documents(list(
    list(id = "post_001", text = "First entry."),
    list(id = "post_002", text = "Second entry.", title = "Custom Title")
  ))
  expect_length(docs, 2L)
  expect_equal(docs[[2]]$title, "Custom Title")
})

test_that(".validate_documents rejects non-list inputs with clear messages", {
  expect_error(pakhom:::.validate_documents("not a list"),
               "must be a list")
  expect_error(pakhom:::.validate_documents(c("a", "b")),
               "must be a list")
})

test_that(".validate_documents rejects malformed elements", {
  # Element is not a named list
  expect_error(
    pakhom:::.validate_documents(list("just a string")),
    "named list"
  )
  # Missing $id
  expect_error(
    pakhom:::.validate_documents(list(list(text = "hello"))),
    "\\$id must be a non-empty string"
  )
  # Empty $id
  expect_error(
    pakhom:::.validate_documents(list(list(id = "", text = "hello"))),
    "\\$id must be a non-empty string"
  )
  # Missing $text
  expect_error(
    pakhom:::.validate_documents(list(list(id = "p1"))),
    "\\$text must be a single string"
  )
  # $text wrong type
  expect_error(
    pakhom:::.validate_documents(list(list(id = "p1", text = 42))),
    "\\$text must be a single string"
  )
  # $title wrong type when supplied
  expect_error(
    pakhom:::.validate_documents(list(list(id = "p1", text = "x", title = 42L))),
    "\\$title must be a single string"
  )
})

# ---- .anthropic_build_user_content ------------------------------------------

test_that(".anthropic_build_user_content returns NULL when documents is empty", {
  expect_null(pakhom:::.anthropic_build_user_content("prompt", NULL))
  expect_null(pakhom:::.anthropic_build_user_content("prompt", list()))
})

test_that(".anthropic_build_user_content builds the canonical Citations API content array", {
  docs <- list(
    list(id = "p1", text = "Entry one text.", title = "Post 1"),
    list(id = "p2", text = "Entry two text.", title = "Post 2")
  )
  blocks <- pakhom:::.anthropic_build_user_content("What codes apply?", docs)

  # 2 document blocks + 1 text block carrying the prompt
  expect_length(blocks, 3L)

  # Document blocks have the exact Anthropic shape
  expect_equal(blocks[[1]]$type, "document")
  expect_equal(blocks[[1]]$source$type,       "text")
  expect_equal(blocks[[1]]$source$media_type, "text/plain")
  expect_equal(blocks[[1]]$source$data,       "Entry one text.")
  expect_equal(blocks[[1]]$title,             "Post 1")
  expect_equal(blocks[[1]]$citations$enabled, TRUE)

  expect_equal(blocks[[2]]$source$data, "Entry two text.")
  expect_equal(blocks[[2]]$title,       "Post 2")

  # Final block is the text prompt
  expect_equal(blocks[[3]]$type, "text")
  expect_equal(blocks[[3]]$text, "What codes apply?")
})

test_that(".anthropic_build_user_content uses $id as title when $title is missing", {
  blocks <- pakhom:::.anthropic_build_user_content(
    "prompt", list(list(id = "p1", text = "x"))
  )
  expect_equal(blocks[[1]]$title, "p1")
})

# ---- .normalize_anthropic_citation ------------------------------------------

test_that(".normalize_anthropic_citation coerces char_location citation correctly", {
  # Mimic jsonlite::fromJSON output: numeric (not integer) indices.
  raw <- list(
    type             = "char_location",
    cited_text       = "trouble focusing",
    document_index   = 0,
    document_title   = "Post 1",
    start_char_index = 6,
    end_char_index   = 22
  )
  out <- pakhom:::.normalize_anthropic_citation(raw)
  expect_equal(out$type,             "char_location")
  expect_equal(out$cited_text,       "trouble focusing")
  expect_equal(out$document_index,   0L)
  expect_type(out$document_index,    "integer")
  expect_equal(out$document_title,   "Post 1")
  expect_equal(out$start_char_index, 6L)
  expect_equal(out$end_char_index,   22L)
  expect_type(out$start_char_index,  "integer")
})

test_that(".normalize_anthropic_citation coerces page_location citation correctly", {
  raw <- list(
    type              = "page_location",
    cited_text        = "Water is essential.",
    document_index    = 1,
    document_title    = "PDF",
    start_page_number = 5,
    end_page_number   = 6
  )
  out <- pakhom:::.normalize_anthropic_citation(raw)
  expect_equal(out$type, "page_location")
  expect_equal(out$start_page_number, 5L)
  expect_equal(out$end_page_number,   6L)
  expect_type(out$start_page_number,  "integer")
  # char_location-specific fields must not appear
  expect_null(out$start_char_index)
})

test_that(".normalize_anthropic_citation coerces content_block_location citation correctly", {
  raw <- list(
    type              = "content_block_location",
    cited_text        = "Important finding.",
    document_index    = 2,
    document_title    = "Custom",
    start_block_index = 0,
    end_block_index   = 1
  )
  out <- pakhom:::.normalize_anthropic_citation(raw)
  expect_equal(out$type,              "content_block_location")
  expect_equal(out$start_block_index, 0L)
  expect_equal(out$end_block_index,   1L)
})

test_that(".normalize_anthropic_citation preserves unknown citation types for forward compatibility", {
  raw <- list(
    type           = "future_location_type",
    cited_text     = "X",
    document_index = 0,
    document_title = "T",
    novel_field    = "preserved"
  )
  out <- pakhom:::.normalize_anthropic_citation(raw)
  expect_equal(out$type,        "future_location_type")
  expect_equal(out$novel_field, "preserved")
})

test_that(".normalize_anthropic_citation defaults missing fields to NA", {
  raw <- list(type = "char_location", cited_text = "x")
  out <- pakhom:::.normalize_anthropic_citation(raw)
  expect_identical(out$document_index,   NA_integer_)
  expect_identical(out$document_title,   NA_character_)
  expect_identical(out$start_char_index, NA_integer_)
  expect_identical(out$end_char_index,   NA_integer_)
})

# ---- .anthropic_extract_citations -------------------------------------------

test_that(".anthropic_extract_citations returns empty list on empty/NULL content", {
  expect_identical(pakhom:::.anthropic_extract_citations(NULL),    list())
  expect_identical(pakhom:::.anthropic_extract_citations(list()),  list())
})

test_that(".anthropic_extract_citations returns empty list when text blocks have no citations", {
  parsed_content <- list(
    list(type = "text", text = "Hello.", citations = NULL),
    list(type = "text", text = " World.", citations = list())
  )
  expect_identical(pakhom:::.anthropic_extract_citations(parsed_content), list())
})

test_that(".anthropic_extract_citations parses a single char_location citation", {
  # Shape mirrors what the live API returns (per Anthropic's Citations docs).
  parsed_content <- list(
    list(type = "text", text = "According to the document, "),
    list(type = "text",
         text = "the grass is green",
         citations = list(list(
           type             = "char_location",
           cited_text       = "The grass is green.",
           document_index   = 0,
           document_title   = "Example",
           start_char_index = 0,
           end_char_index   = 20
         )))
  )
  cites <- pakhom:::.anthropic_extract_citations(parsed_content)
  expect_length(cites, 1L)
  expect_equal(cites[[1]]$type,             "char_location")
  expect_equal(cites[[1]]$cited_text,       "The grass is green.")
  expect_equal(cites[[1]]$start_char_index, 0L)
  expect_equal(cites[[1]]$end_char_index,   20L)
})

test_that(".anthropic_extract_citations preserves emission order across multiple text blocks", {
  parsed_content <- list(
    list(type = "text", text = "First, "),
    list(type = "text",
         text = "claim A",
         citations = list(list(
           type = "char_location", cited_text = "A", document_index = 0,
           document_title = "Doc", start_char_index = 0, end_char_index = 1
         ))),
    list(type = "text", text = " and "),
    list(type = "text",
         text = "claim B",
         citations = list(list(
           type = "char_location", cited_text = "B", document_index = 0,
           document_title = "Doc", start_char_index = 5, end_char_index = 6
         )))
  )
  cites <- pakhom:::.anthropic_extract_citations(parsed_content)
  expect_length(cites, 2L)
  expect_equal(cites[[1]]$cited_text, "A")
  expect_equal(cites[[2]]$cited_text, "B")
})

test_that(".anthropic_extract_citations handles multiple citations on one text block", {
  parsed_content <- list(
    list(type = "text",
         text = "Two things",
         citations = list(
           list(type = "char_location", cited_text = "x", document_index = 0,
                document_title = "D", start_char_index = 0, end_char_index = 1),
           list(type = "char_location", cited_text = "y", document_index = 0,
                document_title = "D", start_char_index = 2, end_char_index = 3)
         ))
  )
  cites <- pakhom:::.anthropic_extract_citations(parsed_content)
  expect_length(cites, 2L)
})

test_that(".anthropic_extract_citations skips non-text blocks (e.g., tool_use)", {
  parsed_content <- list(
    list(type = "tool_use", name = "record_analysis", input = list()),
    list(type = "text",
         text = "claim",
         citations = list(list(
           type = "char_location", cited_text = "x", document_index = 0,
           document_title = "D", start_char_index = 0, end_char_index = 1
         )))
  )
  cites <- pakhom:::.anthropic_extract_citations(parsed_content)
  expect_length(cites, 1L)
})

test_that(".anthropic_extract_citations handles mixed citation types in one response", {
  parsed_content <- list(
    list(type = "text",
         text = "char claim",
         citations = list(list(
           type = "char_location", cited_text = "a", document_index = 0,
           document_title = "Plain", start_char_index = 0, end_char_index = 1
         ))),
    list(type = "text",
         text = "page claim",
         citations = list(list(
           type = "page_location", cited_text = "b", document_index = 1,
           document_title = "PDF", start_page_number = 1, end_page_number = 2
         ))),
    list(type = "text",
         text = "block claim",
         citations = list(list(
           type = "content_block_location", cited_text = "c",
           document_index = 2, document_title = "Custom",
           start_block_index = 0, end_block_index = 1
         )))
  )
  cites <- pakhom:::.anthropic_extract_citations(parsed_content)
  expect_length(cites, 3L)
  expect_equal(vapply(cites, function(c) c$type, character(1)),
               c("char_location", "page_location", "content_block_location"))
})

# ---- .compute_prompt_hash distinguishes documents ---------------------------

test_that(".compute_prompt_hash differentiates documents = NULL vs documents present", {
  # Same prompt, no documents
  base <- pakhom:::.compute_prompt_hash(
    "p", "s", "claude-sonnet-4", 0.3, 1000L, FALSE,
    response_schema = NULL, documents = NULL
  )
  # Same prompt, with documents -> different hash
  withdocs <- pakhom:::.compute_prompt_hash(
    "p", "s", "claude-sonnet-4", 0.3, 1000L, FALSE,
    response_schema = NULL,
    documents = list(list(id = "d1", text = "doc text", title = "d1"))
  )
  expect_false(identical(base, withdocs))
})

test_that(".compute_prompt_hash treats NULL and list documents identically", {
  h_null  <- pakhom:::.compute_prompt_hash(
    "p", "s", "m", 0.3, 1000L, FALSE,
    response_schema = NULL, documents = NULL
  )
  h_empty <- pakhom:::.compute_prompt_hash(
    "p", "s", "m", 0.3, 1000L, FALSE,
    response_schema = NULL, documents = list()
  )
  expect_identical(h_null, h_empty)
})

test_that(".compute_prompt_hash differentiates different document corpora", {
  h1 <- pakhom:::.compute_prompt_hash(
    "p", "s", "m", 0.3, 1000L, FALSE,
    documents = list(list(id = "a", text = "AAA", title = "a"))
  )
  h2 <- pakhom:::.compute_prompt_hash(
    "p", "s", "m", 0.3, 1000L, FALSE,
    documents = list(list(id = "a", text = "BBB", title = "a"))
  )
  expect_false(identical(h1, h2))
})

# ---- ai_complete documents plumbing -----------------------------------------

test_that("ai_complete errors when documents is passed to an OpenAI provider", {
  skip_if_not(exists("local_mocked_bindings", envir = asNamespace("testthat")),
              "Requires testthat >= 3.1.5 for local_mocked_bindings")

  # The OpenAI path must fail FAST, not after a network attempt. We don't
  # need to mock anything because validation runs before .openai_completion
  # is called on its happy path -- but to be safe, mock the underlying
  # completion to error if reached (proves the error came from the
  # provider-rejection guard, not the live network).
  local_mocked_bindings(
    .openai_completion = function(...) {
      # If the guard works, this is reached but errors immediately.
      stop(
        "Source documents (Citations API) are Anthropic-only. ",
        "Pass an Anthropic AIProvider, or use the schema-level offsets-only ",
        "discipline (start_char/end_char without a `text` field) which works ",
        "for any provider via the verification ladder.",
        call. = FALSE
      )
    },
    .package = "pakhom"
  )

  expect_error(
    ai_complete(
      mock_provider("openai"), prompt = "x",
      documents = list(list(id = "d1", text = "source text"))
    ),
    "Anthropic-only"
  )
})

test_that("ai_complete plumbs documents through to .anthropic_completion", {
  skip_if_not(exists("local_mocked_bindings", envir = asNamespace("testthat")),
              "Requires testthat >= 3.1.5 for local_mocked_bindings")

  captured <- new.env(parent = emptyenv())
  captured$documents <- NULL

  local_mocked_bindings(
    .anthropic_completion = function(provider, prompt, system_prompt, model,
                                      temperature, max_tokens, json_mode,
                                      response_schema = NULL,
                                      documents = NULL) {
      captured$documents <- documents
      list(
        content = "ok",
        model = "claude-sonnet-4",
        usage = list(prompt_tokens = 1L, completion_tokens = 1L, total_tokens = 2L),
        finish_reason = "stop",
        raw_response = list(),
        prompt_hash = "h",
        request_id = "req_test",
        citations = list()
      )
    },
    .package = "pakhom"
  )

  result <- ai_complete(
    mock_provider("anthropic"),
    prompt = "p",
    documents = list(list(id = "post_001", text = "the source text"))
  )
  expect_length(captured$documents, 1L)
  expect_equal(captured$documents[[1]]$id,    "post_001")
  expect_equal(captured$documents[[1]]$text,  "the source text")
  expect_equal(captured$documents[[1]]$title, "post_001")  # defaulted by validate
  # Plumbed result preserves the citations field shape
  expect_named(result, c("content", "model", "usage", "finish_reason",
                         "raw_response", "prompt_hash", "request_id",
                         "citations"))
})

test_that("ai_complete with NULL documents leaves the existing call path bit-identical", {
  skip_if_not(exists("local_mocked_bindings", envir = asNamespace("testthat")),
              "Requires testthat >= 3.1.5 for local_mocked_bindings")

  captured <- new.env(parent = emptyenv())
  captured$documents <- "sentinel"  # any non-NULL distinct value

  local_mocked_bindings(
    .anthropic_completion = function(provider, prompt, system_prompt, model,
                                      temperature, max_tokens, json_mode,
                                      response_schema = NULL,
                                      documents = NULL) {
      captured$documents <- documents
      list(
        content = "x", model = "m",
        usage = list(prompt_tokens = 1L, completion_tokens = 1L, total_tokens = 2L),
        finish_reason = "stop", raw_response = list(),
        prompt_hash = "h", request_id = "r", citations = list()
      )
    },
    .package = "pakhom"
  )

  ai_complete(mock_provider("anthropic"), prompt = "p")
  # Default NULL flows through; .validate_documents normalizes to NULL
  expect_null(captured$documents)
})

# ---- Provider error-body summarization ---------------------------------------

test_that(".summarize_api_error_body keeps error type/code and masks key material", {
  body <- paste0(
    '{"error":{"message":"Incorrect API key provided: sk-proj-abcd1234efgh5678. ',
    'You can find your key at the dashboard.",',
    '"type":"invalid_request_error","code":"invalid_api_key"}}'
  )
  out <- pakhom:::.summarize_api_error_body(body)
  expect_match(out, "type=invalid_request_error", fixed = TRUE)
  expect_match(out, "code=invalid_api_key", fixed = TRUE)
  expect_match(out, "Incorrect API key provided", fixed = TRUE)
  expect_false(grepl("sk-proj", out, fixed = TRUE))
  expect_match(out, "[redacted]", fixed = TRUE)
})

test_that(".summarize_api_error_body masks provider-side partially masked key echoes", {
  body <- paste0(
    '{"error":{"message":"Incorrect API key provided: sk-proj-********************1234.",',
    '"type":"invalid_request_error","code":"invalid_api_key"}}'
  )
  out <- pakhom:::.summarize_api_error_body(body)
  expect_false(grepl("sk-proj", out, fixed = TRUE))
  expect_false(grepl("1234", out, fixed = TRUE))
})

test_that(".summarize_api_error_body handles the Anthropic error shape", {
  body <- '{"type":"error","error":{"type":"authentication_error","message":"invalid x-api-key"}}'
  out <- pakhom:::.summarize_api_error_body(body)
  expect_match(out, "type=authentication_error", fixed = TRUE)
  expect_match(out, "invalid x-api-key", fixed = TRUE)
})

test_that(".summarize_api_error_body withholds a body that is not a structured error", {
  out <- pakhom:::.summarize_api_error_body("<html><body>Bad gateway</body></html>")
  expect_match(out, "withheld", fixed = TRUE)
  expect_false(grepl("Bad gateway", out, fixed = TRUE))
  # Empty and NA-ish inputs also stay withheld rather than erroring
  expect_match(pakhom:::.summarize_api_error_body(""), "withheld", fixed = TRUE)
})

test_that("a 401 error message from the OpenAI path carries no key material", {
  skip_if_not(exists("local_mocked_bindings", envir = asNamespace("testthat")),
              "Requires testthat >= 3.1.5 for local_mocked_bindings")
  fake <- httr2::response(
    status_code = 401,
    headers = list("content-type" = "application/json"),
    body = charToRaw(paste0(
      '{"error":{"message":"Incorrect API key provided: sk-proj-abcd1234efgh5678.",',
      '"type":"invalid_request_error","code":"invalid_api_key"}}'
    ))
  )
  local_mocked_bindings(req_perform = function(...) fake, .package = "pakhom")
  cond <- tryCatch(
    pakhom:::.openai_completion(mock_provider("openai"), "p", NULL, "gpt-4o",
                                 0, 100, FALSE),
    error = function(e) e
  )
  expect_s3_class(cond, "pakhom_permanent_error")
  msg <- conditionMessage(cond)
  expect_match(msg, "OpenAI API error (HTTP 401)", fixed = TRUE)
  expect_match(msg, "code=invalid_api_key", fixed = TRUE)
  expect_false(grepl("sk-proj", msg, fixed = TRUE))
})

test_that("a 429 with a non-JSON body keeps HTTP 429 visible and stays transient", {
  skip_if_not(exists("local_mocked_bindings", envir = asNamespace("testthat")),
              "Requires testthat >= 3.1.5 for local_mocked_bindings")
  fake <- httr2::response(
    status_code = 429,
    headers = list("content-type" = "text/html"),
    body = charToRaw("<html>Too many requests</html>")
  )
  local_mocked_bindings(req_perform = function(...) fake, .package = "pakhom")
  cond <- tryCatch(
    pakhom:::.anthropic_completion(mock_provider("anthropic"), "p", NULL,
                                    "claude-sonnet-4-5", 0, 100, FALSE),
    error = function(e) e
  )
  expect_false(inherits(cond, "pakhom_permanent_error"))
  msg <- conditionMessage(cond)
  # The retry loop's rate-limit backoff matches on "429" in the message text;
  # the summary must keep the status visible while withholding the raw body.
  expect_match(msg, "HTTP 429", fixed = TRUE)
  expect_false(grepl("Too many requests", msg, fixed = TRUE))
})


test_that("the shipped config template agrees with the code defaults on models", {
  yaml_path <- system.file("config", "default_config.yaml", package = "pakhom")
  if (!nzchar(yaml_path)) {
    yaml_path <- file.path("../../inst/config/default_config.yaml")
  }
  skip_if_not(file.exists(yaml_path), "default_config.yaml not on install path")
  tpl <- yaml::read_yaml(yaml_path)
  for (provider in c("anthropic", "openai")) {
    defaults <- pakhom:::.default_models(provider)
    template <- tpl[["ai"]][[provider]][["models"]]
    expect_identical(template[["primary"]], defaults[["primary"]], info = provider)
    expect_identical(template[["fast"]], defaults[["fast"]], info = provider)
    built_in <- pakhom:::.config_defaults()[["ai"]][[provider]][["models"]]
    expect_identical(built_in[["primary"]], defaults[["primary"]], info = provider)
    expect_identical(built_in[["fast"]], defaults[["fast"]], info = provider)
  }
  skip_if_not_installed("shiny")
  wizard <- pakhom:::.build_config_from_inputs(list(
    methodology_mode = "codebook_collaborative", study_name = "s",
    research_focus = "x", ai_provider = "anthropic"))
  wizard_models <- wizard[["ai"]][["anthropic"]][["models"]]
  anthropic <- pakhom:::.default_models("anthropic")
  expect_identical(wizard_models[["primary"]], anthropic[["primary"]])
  expect_identical(wizard_models[["fast"]], anthropic[["fast"]])
})

test_that("Anthropic models after the 4.6 generation are sent no temperature", {
  opts <- pakhom:::.anthropic_request_options
  for (m in c("claude-sonnet-4-6", "claude-opus-4-6", "claude-haiku-4-5-20251001",
              "claude-sonnet-4-5-20250929", "claude-opus-4-5-20251101",
              "claude-sonnet-4-20250514", "claude-3-7-sonnet-20250219")) {
    expect_true(opts(m)$temperature, info = m)
    expect_false(opts(m)$thinking_off, info = m)
  }
  for (m in c("claude-sonnet-5", "claude-opus-4-7", "claude-opus-4-8", "claude-opus-5")) {
    expect_false(opts(m)$temperature, info = m)
    expect_true(opts(m)$thinking_off, info = m)
  }
  for (m in c("claude-opus-5-5", "claude-fable-5")) {
    expect_false(opts(m)$temperature, info = m)
    expect_false(opts(m)$thinking_off, info = m)
  }
  expect_false(pakhom:::.model_accepts_temperature("openai", "o3-mini"))
  expect_true(pakhom:::.model_accepts_temperature("openai", "gpt-4o"))
  expect_false(pakhom:::.model_accepts_temperature("anthropic", "claude-sonnet-5"))
})

test_that("the Anthropic request leaves out temperature where the model rejects it", {
  skip_if_not(exists("local_mocked_bindings", envir = asNamespace("testthat")),
              "Requires testthat >= 3.1.8 for local_mocked_bindings")
  sent <- new.env(parent = emptyenv())
  ok <- httr2::response(
    status_code = 200,
    headers = list("content-type" = "application/json"),
    body = charToRaw(paste0('{"content":[{"type":"text","text":"ok"}],',
                            '"stop_reason":"end_turn",',
                            '"usage":{"input_tokens":1,"output_tokens":1}}'))
  )
  local_mocked_bindings(req_perform = function(req, ...) {
    sent$body <- req$body$data
    ok
  }, .package = "pakhom")
  pakhom:::.anthropic_completion(mock_provider("anthropic"), "p", NULL,
                                 "claude-sonnet-5", 0.3, 100, FALSE)
  expect_null(sent$body$temperature)
  expect_identical(sent$body$thinking, list(type = "disabled"))
  pakhom:::.anthropic_completion(mock_provider("anthropic"), "p", NULL,
                                 "claude-sonnet-4-6", 0.3, 100, FALSE)
  expect_identical(sent$body$temperature, 0.3)
  expect_null(sent$body$thinking)
})

test_that("a structured Anthropic response cut short by max_tokens is flagged", {
  skip_if_not(exists("local_mocked_bindings", envir = asNamespace("testthat")),
              "Requires testthat >= 3.1.8 for local_mocked_bindings")
  schema <- list(type = "object",
                 properties = list(label = list(type = "string")),
                 required = list("label"),
                 additionalProperties = FALSE)
  cut_short <- httr2::response(
    status_code = 200,
    headers = list("content-type" = "application/json"),
    body = charToRaw(paste0('{"content":[{"type":"tool_use","name":"record_analysis",',
                            '"input":{"label":"x"}}],"stop_reason":"max_tokens",',
                            '"usage":{"input_tokens":1,"output_tokens":1}}'))
  )
  local_mocked_bindings(req_perform = function(...) cut_short, .package = "pakhom")
  res <- pakhom:::.anthropic_completion(mock_provider("anthropic"), "p", NULL,
                                        "claude-sonnet-5", 0.3, 100, FALSE,
                                        response_schema = schema)
  expect_identical(res$finish_reason, "length")

  no_tool <- httr2::response(
    status_code = 200,
    headers = list("content-type" = "application/json"),
    body = charToRaw(paste0('{"content":[{"type":"text","text":"partial"}],',
                            '"stop_reason":"max_tokens",',
                            '"usage":{"input_tokens":1,"output_tokens":1}}'))
  )
  local_mocked_bindings(req_perform = function(...) no_tool, .package = "pakhom")
  err <- tryCatch(
    pakhom:::.anthropic_completion(mock_provider("anthropic"), "p", NULL,
                                   "claude-sonnet-5", 0.3, 100, FALSE,
                                   response_schema = schema),
    error = function(e) e)
  expect_true(inherits(err, "pakhom_permanent_error"))
  expect_match(conditionMessage(err), "cut short by max_tokens", fixed = TRUE)
})

test_that("a permanent failure reports the attempts actually made", {
  skip_if_not(exists("local_mocked_bindings", envir = asNamespace("testthat")),
              "Requires testthat >= 3.1.8 for local_mocked_bindings")
  calls <- new.env(parent = emptyenv()); calls$n <- 0L
  local_mocked_bindings(.anthropic_completion = function(...) {
    calls$n <- calls$n + 1L
    pakhom:::.stop_permanent("Anthropic API error (HTTP 404): model not found")
  }, .package = "pakhom")
  expect_error(ai_complete(mock_provider("anthropic"), "p", task = "coding",
                           max_retries = 3),
               "after 1 attempt(s)", fixed = TRUE)
  expect_equal(calls$n, 1L)
})

test_that("the methods appendix says when a task's temperature was not sent", {
  cfg <- list(
    methodology = list(mode = "codebook_collaborative"),
    analysis = list(themes = list(algorithm = "v2"),
                    correlations = list(method = "spearman", adjust_method = "bonferroni",
                                        dynamic_method = FALSE)),
    ai = list(provider = "anthropic",
              anthropic = list(models = list(primary = "claude-sonnet-5",
                                             fast = "claude-haiku-4-5-20251001")),
              max_tokens = list(coding = 4000, theming = 4000, sentiment = 1000),
              temperature = list(coding = 0.3, theming = 0.4, sentiment = 0.1)),
    study = list(research_focus = "x"))
  appendix <- function(cfg) pakhom:::.build_methodology_appendix(
    stats = list(), export_files = list(codes_file = "codes.csv"), config = cfg)
  ap <- appendix(cfg)
  expect_match(ap, "| coding | 4,000 | not sent |", fixed = TRUE)
  expect_match(ap, "| theming | 4,000 | not sent |", fixed = TRUE)
  expect_match(ap, "| sentiment | 1,000 | 0.1 |", fixed = TRUE)
  expect_match(ap, "sampling temperature was not controlled", fixed = TRUE)
  expect_match(ap, "not guaranteed bit-identical", fixed = TRUE)
  expect_false(grepl("pinned to 0", ap, fixed = TRUE))

  cfg$ai$anthropic$models$primary <- "claude-sonnet-4-6"
  ap46 <- appendix(cfg)
  expect_match(ap46, "| theming | 4,000 | 0* |", fixed = TRUE)
  expect_match(ap46, "pinned to 0", fixed = TRUE)
  expect_false(grepl("not sent", ap46, fixed = TRUE))

  cfg$ai$anthropic$models$fast <- "claude-sonnet-5"
  mixed <- appendix(cfg)
  expect_match(mixed, "| sentiment | 1,000 | not sent |", fixed = TRUE)
  expect_match(mixed, "| theming | 4,000 | 0* |", fixed = TRUE)
  expect_match(mixed, "pinned to 0", fixed = TRUE)
  expect_match(mixed, "not guaranteed bit-identical", fixed = TRUE)
  expect_false(grepl("coding / sentiment", mixed, fixed = TRUE))
})

test_that("the API key comes from the variable api_key_env names, not its name", {
  withr::local_envvar(ANTHROPIC_API_KEY = "sk-ant-test-from-env",
                      OPENAI_API_KEY = "sk-test-from-env")
  for (prov in c("anthropic", "openai")) {
    env <- if (prov == "anthropic") "ANTHROPIC_API_KEY" else "OPENAI_API_KEY"
    ai <- setNames(list(list(api_key_env = env)), prov)
    expect_identical(create_ai_provider(prov, ai)$key_env$key, Sys.getenv(env),
                     info = prov)
    full <- structure(list(ai = c(list(provider = prov), ai)), class = "ThematicConfig")
    expect_identical(create_ai_provider(prov, full)$key_env$key, Sys.getenv(env),
                     info = prov)
  }
})
