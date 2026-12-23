# ==============================================================================
# Text Preprocessing and Cleaning
# ==============================================================================

#' Preprocess text data for analysis
#'
#' Cleans text, removes artifacts, filters by length, and removes duplicates.
#' Supports platform-specific cleaning rules and custom regex patterns.
#'
#' @details
#' Default transforms (with \code{source_type = "reddit"}, the default when
#' unset): URLs are removed; \code{u/} and at-mentions are deleted;
#' \code{r/<name>} references are replaced by the literal redaction token
#' \code{[subreddit]} (a privacy marker; bracketed editorial insertions are
#' standard qualitative-research convention); markdown bold / italic /
#' strikethrough markup is stripped and quoted (\code{>}) lines are dropped;
#' \code{[removed]} / \code{[deleted]} placeholders are removed; HTML
#' entities and unicode escapes are decoded; text is NFC-normalized and
#' whitespace is collapsed.
#'
#' All downstream coding, T0.1 quote verification, report excerpts, and
#' QDPX export operate on this cleaned \code{std_text} -- so "verbatim" in
#' the T0.1 guarantee means verbatim with respect to the cleaned analytic
#' text. The raw platform text is preserved unchanged in
#' \code{original_text}.
#'
#' @param data Standardized tibble (must have std_text column)
#' @param config Preprocessing config section from YAML
#' @return Filtered tibble with cleaned text
preprocess_text <- function(data, config = list()) {
  # Apply defaults
  config$remove_urls <- config$remove_urls %||% TRUE
  config$remove_mentions <- config$remove_mentions %||% TRUE
  config$remove_hashtags <- config$remove_hashtags %||% FALSE
  config$lowercase <- config$lowercase %||% FALSE
  config$min_text_length <- config$min_text_length %||% 10
  config$max_text_length <- config$max_text_length %||% 10000

  # Validate min/max text length consistency
  min_len <- config$min_text_length
  max_len <- config$max_text_length
  if (!is.null(min_len) && !is.null(max_len) && min_len > max_len) {
    log_warn("min_text_length ({min_len}) > max_text_length ({max_len}); swapping values")
    config$min_text_length <- max_len
    config$max_text_length <- min_len
  }

  source_type <- config$source_type %||% "reddit"

  validate_data_columns(data, "std_text", "preprocess_text")

  original_count <- nrow(data)
  log_info("Preprocessing {original_count} entries (source_type: {source_type})...")

  # Remove entries with missing or empty text
  data <- data |> filter(!is.na(std_text), nchar(trimws(std_text)) > 0)

  # Clean text
  data <- data |>
    mutate(std_text = .clean_text(std_text, config, source_type))

  # Filter by length
  data <- data |>
    filter(
      nchar(std_text) >= config$min_text_length,
      nchar(std_text) <= config$max_text_length
    )

  # Remove exact duplicates
  data <- data |> distinct(std_text, .keep_all = TRUE)

  removed <- original_count - nrow(data)
  log_info("Preprocessing complete: {original_count} -> {nrow(data)} entries ({removed} removed)")

  if (nrow(data) == 0) {
    log_warn("Preprocessing removed all entries. Check min_text_length and data quality.")
  }

  data
}

#' Decode common HTML entities
#' @keywords internal
.decode_html_entities <- function(text) {
  text <- gsub("&amp;", "&", text, fixed = TRUE)
  text <- gsub("&lt;", "<", text, fixed = TRUE)
  text <- gsub("&gt;", ">", text, fixed = TRUE)
  text <- gsub("&quot;", '"', text, fixed = TRUE)
  text <- gsub("&#39;", "'", text, fixed = TRUE)
  text
}

#' Decode R-style Unicode escape sequences like <U+2019>
#'
#' When text is read from databases or files with encoding issues,
#' Unicode characters may appear as literal \code{<U+XXXX>} strings
#' instead of the actual characters.
#' @param text Character vector
#' @return Character vector with Unicode escapes decoded
#' @keywords internal
.decode_unicode_escapes <- function(text) {
  # Find all unique <U+XXXX> patterns across the entire vector
  # {4,6} covers the full Unicode range: R renders astral-plane codepoints
  # (U+10000..U+10FFFF) as 5- or 6-hex-digit <U+...> escapes, which {4,5} missed.
  escapes <- unique(unlist(regmatches(text, gregexpr("<U\\+[0-9A-Fa-f]{4,6}>", text))))
  if (length(escapes) == 0) return(text)

  result <- text
  for (esc in escapes) {
    hex <- sub("^<U\\+([0-9A-Fa-f]+)>$", "\\1", esc)
    char <- tryCatch(
      intToUtf8(strtoi(hex, base = 16L)),
      error = function(e) esc  # keep original if conversion fails
    )
    # intToUtf8 returns NA (WITHOUT erroring, so the tryCatch fallback never
    # fires) for an invalid codepoint such as a lone surrogate (<U+D800>).
    # gsub(esc, NA, ...) would then replace the WHOLE entry with NA and silently
    # drop it from the corpus. Fall back to keeping the original escape text.
    if (length(char) != 1L || is.na(char)) char <- esc
    result <- gsub(esc, char, result, fixed = TRUE)
  }
  result
}

#' Clean text content with platform-aware rules
#' @keywords internal
.clean_text <- function(texts, config, source_type = "reddit") {
  cleaned <- texts

  # --- Platform-agnostic: URL removal ---
  if (isTRUE(config$remove_urls)) {
    cleaned <- gsub("https?://[^\\s)>]+", "", cleaned, perl = TRUE)
    cleaned <- gsub("www\\.\\S+", "", cleaned)
  }

  # --- Platform-specific cleaning ---
  if (source_type == "reddit") {
    cleaned <- .clean_reddit(cleaned, config)
  } else if (source_type == "twitter") {
    cleaned <- .clean_twitter(cleaned, config)
  } else if (source_type == "clinical") {
    cleaned <- .clean_clinical(cleaned, config)
  } else {
    # Generic / unknown platform
    cleaned <- .clean_generic(cleaned, config)
  }

  # --- Custom cleaning rules from config ---
  custom_rules <- config$custom_cleaning_rules
  if (!is.null(custom_rules) && length(custom_rules) > 0) {
    for (rule in custom_rules) {
      if (!is.null(rule$pattern)) {
        cleaned <- gsub(rule$pattern, rule$replacement %||% "", cleaned)
      }
    }
  }

  # --- Always: decode R-style Unicode escapes (e.g., <U+2019> -> ') ---
  cleaned <- .decode_unicode_escapes(cleaned)

  # --- Always: Unicode NFC normalization (ensures consistent representation) ---
  # stringi is in Imports (load-bearing for T0.1).
  cleaned <- stringi::stri_trans_nfc(cleaned)

  # --- Always: normalize whitespace ---
  cleaned <- gsub("\\s+", " ", cleaned)
  cleaned <- trimws(cleaned)

  # Optional lowercase
  if (isTRUE(config$lowercase)) {
    cleaned <- tolower(cleaned)
  }

  cleaned
}

# A u/ or r/ right after a Latin letter or an ASCII digit belongs to a word
# (manager/lead). One or two combining marks after the letter do not change
# that, and the letter of an escape such as \n does not count. Modifier letters
# are not counted as letters, and neither are the ordinal indicators, whose
# bytes can end a UTF-8 character when text is read byte by byte. After any
# other character, letters of other scripts included, a mention is removed.
.LATIN_LETTER_RE  <- "[^\\P{L}\\P{Latin}\\p{Lm}\\x{AA}\\x{BA}]"
.ESCAPE_END_RE    <- "(?<=\\\\[nrt])"  # the escape letter after a literal backslash, [nrt] only
.MENTION_START_RE <- sprintf(paste0(
  "(?:%2$s|",
  "(?<!%1$s)(?<![0-9])(?<!%1$s\\p{M})(?<!%1$s\\p{M}\\p{M}))"
), .LATIN_LETTER_RE, .ESCAPE_END_RE)
.NAME_CHARS       <- "\\p{L}\\p{M}\\p{Nd}\\p{Nl}_"  # characters of a mention name
.ESCAPED_UNDERSCORE_RE <- "\\\\_"  # markdown-escaped underscore inside a name
# A Reddit name never runs into a u/ or r/ that starts another mention. It may
# contain hyphens but not begin with one, and a hyphen joins it only when no
# such mention follows.
.REDDIT_CHAR_RE   <- sprintf(
  "(?:(?!%s[ur]/)[%s]|%s)", .MENTION_START_RE, .NAME_CHARS, .ESCAPED_UNDERSCORE_RE
)
.REDDIT_NAME_RE   <- sprintf("%1$s(?:%1$s|-(?![ur]/))*", .REDDIT_CHAR_RE)
.REDDIT_USER_RE   <- paste0(.MENTION_START_RE, "u/", .REDDIT_NAME_RE)
.SUBREDDIT_RE     <- sprintf("%sr/(?:%s)+", .MENTION_START_RE, .REDDIT_CHAR_RE)
# Profile paths that URL removal leaves in place: /user/<name> right after a
# dotted host name (example.com/user/<name>, with or without a port), or at the
# start of a word. Both keep the slash. The second form needs a lower-case r, so
# a pair of words such as /USER/ADMIN stays.
.USER_PATH_HOST_RE <- sprintf(
  "(\\.(?i:[a-z][a-z0-9-]{1,62})(?::[0-9]{1,5})?)/(?i:user)/%s", .REDDIT_NAME_RE
)
.USER_PATH_RE      <- sprintf("%s/(?i:use)r/%s", .MENTION_START_RE, .REDDIT_NAME_RE)
# Chained handles (@alice@bob) are removed together. A handle glued to the end
# of a word stays only when what follows the @ reads as an email domain: a label
# that may have hyphens inside, then a dot and an ASCII letter or digit, as in
# jane.doe@example.com. A word ends in a letter or a digit; one or two
# underscores may follow it, or one or two combining marks after a letter. An
# underscore or a mark with no word before it, as in _@alice_ or after most
# emoji, does not count.
.NO_WORD_BEFORE_RE <- paste0(
  "(?<![\\p{L}\\p{N}])(?<![\\p{L}\\p{N}]_)(?<![\\p{L}\\p{N}]__)",
  "(?<!\\p{L}\\p{M})(?<!\\p{L}\\p{M}\\p{M})"
)
.AT_MENTION_RE    <- sprintf(paste0(
  "(?:%1$s|%4$s|",
  "(?!@[\\p{L}\\p{M}\\p{Nd}_]+(?:-+[\\p{L}\\p{M}\\p{Nd}_]+)*\\.[A-Za-z0-9]))",
  "(?:@(?:[%2$s]|%3$s)+)+"
), .ESCAPE_END_RE, .NAME_CHARS, .ESCAPED_UNDERSCORE_RE, .NO_WORD_BEFORE_RE)

#' Reddit-specific text cleaning
#' @keywords internal
.clean_reddit <- function(texts, config) {
  cleaned <- texts

  # Reddit mentions and subreddit references
  if (isTRUE(config$remove_mentions)) {
    cleaned <- gsub(.USER_PATH_HOST_RE, "\\1/", cleaned, perl = TRUE)
    cleaned <- gsub(.USER_PATH_RE, "/", cleaned, perl = TRUE)
    # A placeholder stands in for each removed u/ mention until the @ step has
    # run, so that step still sees whether a real email domain follows. It is a
    # run of U+0001 longer than the number of those characters in any one entry,
    # so removing it afterwards leaves the text's own in place.
    own <- vapply(gregexpr("\001+", cleaned, useBytes = TRUE),
                  function(m) sum(attr(m, "match.length")), numeric(1))
    placeholder <- strrep("\001", max(0, own, na.rm = TRUE) + 1)
    cleaned <- gsub(.REDDIT_USER_RE, placeholder, cleaned, perl = TRUE)
    cleaned <- gsub(.SUBREDDIT_RE, "[subreddit]", cleaned, perl = TRUE)
    cleaned <- gsub(.AT_MENTION_RE, "", cleaned, perl = TRUE)
    cleaned <- gsub(placeholder, "", cleaned, fixed = TRUE)
  }

  # Reddit markdown artifacts
  cleaned <- gsub("\\*\\*([^*]+)\\*\\*", "\\1", cleaned)  # bold
  cleaned <- gsub("\\*([^*]+)\\*", "\\1", cleaned)         # italic
  cleaned <- gsub("~~([^~]+)~~", "\\1", cleaned)           # strikethrough
  cleaned <- gsub("(?m)^&gt;.*$", "", cleaned, perl = TRUE)  # block quotes
  cleaned <- .decode_html_entities(cleaned)

  # Bot/auto-mod text
  cleaned <- gsub("\\[removed\\]", "", cleaned)
  cleaned <- gsub("\\[deleted\\]", "", cleaned)

  # Hashtags (optional)
  if (isTRUE(config$remove_hashtags)) {
    cleaned <- gsub("#\\w+", "", cleaned)
  }

  cleaned
}

#' Twitter/X-specific text cleaning
#' @keywords internal
.clean_twitter <- function(texts, config) {
  cleaned <- texts

  # @mentions
  if (isTRUE(config$remove_mentions)) {
    cleaned <- gsub(.AT_MENTION_RE, "", cleaned, perl = TRUE)
  }

  # Retweet markers
  cleaned <- gsub("^RT\\s+", "", cleaned)

  # Hashtags: keep the word, remove the #
  if (isTRUE(config$remove_hashtags)) {
    cleaned <- gsub("#(\\w+)", "\\1", cleaned)
  }

  # HTML entities common in tweets
  cleaned <- .decode_html_entities(cleaned)

  cleaned
}

#' Clinical text cleaning (minimal, preserves structure)
#' @keywords internal
.clean_clinical <- function(texts, config) {
  # NOTE: This is illustrative PII redaction only. Not a substitute for proper
  # de-identification tools (e.g., scrubadub, Presidio). Do NOT rely on this
  # for HIPAA/PHI compliance.
  cleaned <- texts

  # Redact common PII patterns (SSN-specific pattern first, then generic labels)
  cleaned <- gsub("\\b\\d{3}-\\d{2}-\\d{4}\\b", "[SSN]", cleaned)
  cleaned <- gsub("\\b(MRN|DOB|SSN)\\s*:\\s*\\S+", "[REDACTED]", cleaned)

  # HTML entities
  cleaned <- .decode_html_entities(cleaned)

  cleaned
}

#' Generic platform text cleaning
#' @keywords internal
.clean_generic <- function(texts, config) {
  cleaned <- texts

  # Basic mention removal
  if (isTRUE(config$remove_mentions)) {
    cleaned <- gsub(.AT_MENTION_RE, "", cleaned, perl = TRUE)
  }

  # Hashtag removal
  if (isTRUE(config$remove_hashtags)) {
    cleaned <- gsub("#\\w+", "", cleaned)
  }

  # Common HTML entities
  cleaned <- .decode_html_entities(cleaned)

  cleaned
}
