# Tests for text preprocessing (08_preprocessing.R)

test_that("preprocess_text removes empty and NA entries", {
  data <- tibble::tibble(
    std_text = c("Valid text here for testing", NA, "", "Another valid entry here"),
    std_id = paste0("e", 1:4)
  )
  config <- list(min_text_length = 5, max_text_length = 10000,
                 remove_urls = TRUE, remove_mentions = TRUE,
                 remove_hashtags = FALSE, lowercase = FALSE,
                 custom_cleaning_rules = list(),
                 source_type = "generic")
  result <- preprocess_text(data, config)
  expect_equal(nrow(result), 2)
  expect_true(all(!is.na(result$std_text)))
})

test_that("preprocess_text filters by min_text_length", {
  data <- tibble::tibble(
    std_text = c("Short", "This is a longer text that should pass the filter easily"),
    std_id = c("e1", "e2")
  )
  config <- list(min_text_length = 20, max_text_length = 10000,
                 remove_urls = TRUE, remove_mentions = TRUE,
                 remove_hashtags = FALSE, lowercase = FALSE,
                 custom_cleaning_rules = list(),
                 source_type = "generic")
  result <- preprocess_text(data, config)
  expect_equal(nrow(result), 1)
})

test_that("preprocess_text deduplicates exact matches", {
  data <- tibble::tibble(
    std_text = c("Same text here for dedup testing", "Same text here for dedup testing", "Different text entry here"),
    std_id = c("e1", "e2", "e3")
  )
  config <- list(min_text_length = 5, max_text_length = 10000,
                 remove_urls = TRUE, remove_mentions = TRUE,
                 remove_hashtags = FALSE, lowercase = FALSE,
                 custom_cleaning_rules = list(),
                 source_type = "generic")
  result <- preprocess_text(data, config)
  expect_equal(nrow(result), 2)
})

test_that("preprocess_text validates required columns", {
  data <- tibble::tibble(wrong_col = "text")
  config <- list(min_text_length = 5, max_text_length = 10000,
                 source_type = "generic")
  expect_error(preprocess_text(data, config), "std_text")
})

# --- Transformation tests ---

test_that("URL removal works correctly", {
  texts <- c(
    "Check https://example.com/page for info",
    "Visit www.example.org for details",
    "No URLs in this text at all"
  )
  config <- list(remove_urls = TRUE, remove_mentions = FALSE,
                 remove_hashtags = FALSE, lowercase = FALSE)
  result <- pakhom:::.clean_text(texts, config, "generic")
  expect_false(grepl("https://", result[1]))
  expect_false(grepl("www\\.", result[2]))
  expect_equal(trimws(result[3]), "No URLs in this text at all")
})

test_that("mention removal works for Reddit", {
  texts <- c("Thanks u/someuser for the tip", "Check r/focus for more")
  config <- list(remove_urls = FALSE, remove_mentions = TRUE,
                 remove_hashtags = FALSE, lowercase = FALSE)
  result <- pakhom:::.clean_reddit(texts, config)
  expect_false(grepl("u/someuser", result[1]))
  expect_true(grepl("\\[subreddit\\]", result[2]))
})

test_that("mention removal leaves words joined by a slash intact", {
  texts <- c("my manager/lead signed off", "either/or", "menu/settings",
             "her/his desk", "you/me", "a user/admin role",
             "admin/user/guest roles", "v2/user/list", "the /USER/ADMIN split",
             "value u/- n/a", "use -u/-r flags", "x = u/-2")
  config <- list(remove_urls = FALSE, remove_mentions = TRUE,
                 remove_hashtags = FALSE, lowercase = FALSE)
  expect_identical(pakhom:::.clean_reddit(texts, config), texts)

  raw <- tibble::tibble(
    std_id = "e1",
    std_text = "Asked my manager/lead, then wrote to jane.doe@example.com"
  )
  cleaned <- preprocess_text(raw, config = list(source_type = "reddit"))
  expect_identical(cleaned$std_text, raw$std_text)
})

test_that("mention removal leaves email addresses intact", {
  texts <- c("Write to jane.doe@example.com about the schedule",
             "support@example.com and team2@example.org have the notes",
             "ask ops@sub-domain.example.net", "or jane_@example.com",
             "or jane__@example.com", "jane9_@example.com", "jane9__@example.com",
             "x@mail.163.example", "x@163.example",
             "a@my_host.example", "bob@xn--bcher-kva.example",
             # a domain name with a u-umlaut, as one character and as two
             paste0("jane@b", intToUtf8(252), "ro.example"),
             paste0("jane@bu", intToUtf8(776), "ro.example"),
             # a name that ends in a letter with two combining marks
             paste0("jane", intToUtf8(c(776, 772)), "@example.com"))
  config <- list(remove_urls = FALSE, remove_mentions = TRUE,
                 remove_hashtags = FALSE, lowercase = FALSE)
  expect_identical(pakhom:::.clean_reddit(texts, config), texts)
  expect_identical(pakhom:::.clean_twitter(texts, config), texts)
  expect_identical(pakhom:::.clean_generic(texts, config), texts)
})

test_that("mentions that start a word are still removed or redacted", {
  config <- list(remove_urls = FALSE, remove_mentions = TRUE,
                 remove_hashtags = FALSE, lowercase = FALSE)
  expect_identical(
    pakhom:::.clean_reddit("Thanks u/some-user and @alice_2 for this", config),
    "Thanks  and  for this"
  )
  expect_identical(
    pakhom:::.clean_reddit(c("See /r/remotework or reddit.com/r/wfh", "(r/focus)"), config),
    c("See /[subreddit] or reddit.com/[subreddit]", "([subreddit])")
  )
  expect_identical(pakhom:::.clean_twitter("thanks @alice for this", config),
                   "thanks  for this")
  expect_identical(pakhom:::.clean_twitter(".@alice thanks", config), ". thanks")
  expect_identical(pakhom:::.clean_twitter(".@alice.smith hi", config), "..smith hi")
  expect_identical(pakhom:::.clean_generic("cc @alice", config), "cc ")
  expect_identical(pakhom:::.clean_twitter("thanks @alice@bob", config), "thanks ")
  expect_identical(pakhom:::.clean_reddit("cc @alice and @bob", config), "cc  and ")
  expect_identical(pakhom:::.clean_twitter("cc @alice and @bob", config), "cc  and ")
  expect_identical(pakhom:::.clean_generic("cc @alice.smith", config), "cc .smith")
  expect_identical(
    pakhom:::.clean_twitter("follow @alice@social.example", config),
    "follow .example"
  )

  # A hyphen belongs to a name, but never swallows a mention that follows it.
  expect_identical(
    pakhom:::.clean_reddit("thanks u/alice-r/wfh", config),
    "thanks -[subreddit]"
  )
  expect_identical(
    pakhom:::.clean_reddit("thanks u/-alice- and u/alice-u/bob", config),
    "thanks u/-alice- and -"
  )
  expect_identical(pakhom:::.clean_reddit("u/bob--that", config), "")
  expect_identical(pakhom:::.clean_reddit("u/ab_u/cd done", config), " done")
  expect_identical(pakhom:::.clean_reddit("cc @u/alice now", config), "cc @ now")
  expect_identical(pakhom:::.clean_reddit("cc @r/secretsub now", config), "cc @[subreddit] now")
  expect_identical(
    pakhom:::.clean_reddit("thanks u/some\\_user and r/some\\_sub ok", config),
    "thanks  and [subreddit] ok"
  )
  expect_identical(
    pakhom:::.clean_reddit("see r/remoteworker/comments and u/Amber/posts", config),
    "see [subreddit]/comments and /posts"
  )

  # The letter of an escape such as \n does not join a mention to a word.
  expect_identical(
    pakhom:::.clean_reddit("line one\\nu/bob said\\nr/secretsub", config),
    "line one\\n said\\n[subreddit]"
  )
  expect_identical(
    pakhom:::.clean_reddit("a\\tu/bob b\\rr/secretsub", config),
    "a\\t b\\r[subreddit]"
  )
  expect_identical(
    pakhom:::.clean_generic("a\\t@jane.doe b\\r@jane.doe", config),
    "a\\t.doe b\\r.doe"
  )
  # Other escape letters count as letters, and a subreddit name has no hyphen.
  expect_identical(pakhom:::.clean_reddit("a\\fu/bob", config), "a\\fu/bob")
  expect_identical(pakhom:::.clean_reddit("see r/sub-name", config), "see [subreddit]-name")
  expect_identical(
    pakhom:::.clean_reddit("thanks u/alice and u/bob, see /user/carol and /user/dave", config),
    "thanks  and , see / and /"
  )
})

test_that("an @ after a word is removed unless an email domain follows", {
  config <- list(remove_urls = FALSE, remove_mentions = TRUE,
                 remove_hashtags = FALSE, lowercase = FALSE)
  expect_identical(pakhom:::.clean_generic("hey@bob thanks", config), "hey thanks")
  expect_identical(pakhom:::.clean_generic("thanks hey@bob.", config), "thanks hey.")
  expect_identical(pakhom:::.clean_twitter("RT@alice: hello", config), "RT: hello")
  expect_identical(pakhom:::.clean_twitter("RT@alice@bob: hi", config), "RT: hi")
  expect_identical(pakhom:::.clean_reddit("RT@alice: so true", config), "RT: so true")
  expect_identical(pakhom:::.clean_generic("hi RT@alice and RT@bob", config), "hi RT and RT")
  expect_identical(pakhom:::.clean_generic("mail rt@example.com today", config),
                   "mail rt@example.com today")
  expect_identical(pakhom:::.clean_generic("hey@bob.Thanks", config), "hey@bob.Thanks")
  expect_identical(pakhom:::.clean_reddit("RT@bob_u/alice.example", config), "RT.example")
  expect_identical(pakhom:::.clean_twitter("Great talk -@jane.doe", config), "Great talk -.doe")
  expect_identical(
    pakhom:::.clean_generic("line one\\n@jane.doe said", config),
    "line one\\n.doe said"
  )
  expect_identical(pakhom:::.clean_generic("RT@alice-.x", config), "RT-.x")
  expect_identical(pakhom:::.clean_generic("thanks@bob--.See", config), "thanks--.See")
  expect_identical(pakhom:::.clean_generic("cc @some\\_user hi", config), "cc  hi")

  # Emphasis marks are not words, and neither are most emoji, even those that
  # end in a mark.
  heart <- intToUtf8(c(10084, 65039))
  keycap <- intToUtf8(c(49, 65039, 8419))
  before <- c("_", "__", "*", "(", heart, keycap, intToUtf8(128293))
  for (clean in list(pakhom:::.clean_generic, pakhom:::.clean_twitter, pakhom:::.clean_reddit)) {
    expect_identical(clean(paste0("by ", before, "@jane.doe now"), config),
                     paste0("by ", before, ".doe now"))
  }

  # Control characters already in the text survive the removal of a u/
  # mention, and a glued handle next to one is still removed.
  ctrl <- intToUtf8(c(1:8, 14:31), multiple = TRUE)
  noisy <- c(paste0("entry ", seq_along(ctrl), " has ", ctrl, " in it"),
             paste0("a", ctrl[1], ctrl[1], "b u/x c"), "RT@bob_u/alice.example said hi")
  expect_identical(
    pakhom:::.clean_reddit(noisy, config),
    c(noisy[seq_along(ctrl)], paste0("a", ctrl[1], ctrl[1], "b  c"), "RT.example said hi")
  )
  expect_identical(
    pakhom:::.clean_reddit(paste0("a", ctrl[1], "u/x", ctrl[1], "b"), config),
    paste0("a", ctrl[1], ctrl[1], "b")
  )
  # So do those with several removed mentions between them, whatever the other
  # entries hold.
  between <- c(paste(c("x", "u/a", "u/b", "y"), collapse = ctrl[1]),
               paste(c("x", "@a", "@b", "y"), collapse = ctrl[1]),
               paste(c("x", rep(c("u/a", "@b"), 20), "y"), collapse = ctrl[1]))
  kept <- paste0("x", strrep(ctrl[1], c(3, 3, 41)), "y")
  expect_identical(pakhom:::.clean_reddit(between, config), kept)
  for (i in seq_along(between)) {
    expect_identical(pakhom:::.clean_reddit(between[i], config), kept[i])
  }
  # A missing entry stays missing and leaves the others alone.
  expect_identical(pakhom:::.clean_reddit(c(NA, "u/x hi", ""), config), c(NA, " hi", ""))
})

test_that("mentions in profile paths and underscore emphasis are still removed", {
  config <- list(remove_urls = FALSE, remove_mentions = TRUE,
                 remove_hashtags = FALSE, lowercase = FALSE)
  expect_identical(
    pakhom:::.clean_reddit("profile at reddit.com/u/some-user", config),
    "profile at reddit.com/"
  )
  expect_identical(
    pakhom:::.clean_reddit("profile at Reddit.com/User/some-user", config),
    "profile at Reddit.com/"
  )
  expect_identical(
    pakhom:::.clean_reddit("see example.com/user/janedoe and example.jp/user/jdoe here", config),
    "see example.com/ and example.jp/ here"
  )
  expect_identical(
    pakhom:::.clean_reddit("see Example.COM/user/janedoe and photos.example/user/jdoe", config),
    "see Example.COM/ and photos.example/"
  )
  expect_identical(
    pakhom:::.clean_reddit("see example.com:8080/user/jane and example.xn--0zwm56d/user/jdoe", config),
    "see example.com:8080/ and example.xn--0zwm56d/"
  )
  expect_identical(
    pakhom:::.clean_reddit("see example.com:27017/user/jane and then /user/jdoe", config),
    "see example.com:27017/ and then /"
  )
  expect_identical(
    pakhom:::.clean_reddit("see [the profile](/user/someone) here", config),
    "see [the profile](/) here"
  )
  expect_identical(pakhom:::.clean_reddit("see /User/bob here", config), "see / here")
  expect_identical(pakhom:::.clean_reddit("see _/user/bob_ here", config), "see _/ here")
  expect_identical(pakhom:::.clean_reddit("see /user/bob_u/zqx here", config), "see / here")
  expect_identical(
    pakhom:::.clean_reddit("see /user/u/throwaway please", config),
    "see /user/ please"
  )
  expect_identical(
    pakhom:::.clean_reddit("see _r/remotework_ and __u/someone__", config),
    "see _[subreddit] and __"
  )
})

test_that("mention patterns handle non-ASCII text", {
  # Built with intToUtf8() so the strings are UTF-8 in any locale.
  config <- list(remove_urls = FALSE, remove_mentions = TRUE,
                 remove_hashtags = FALSE, lowercase = FALSE)

  # A Latin letter marks a word, with or without one or two combining marks
  # after it.
  expect_identical(
    pakhom:::.clean_reddit(paste0("fu", intToUtf8(c(0x308, 0x308, 0x308)), "r/gegen"), config),
    paste0("fu", intToUtf8(c(0x308, 0x308, 0x308)), "[subreddit]")
  )
  kept <- c(paste0("f", intToUtf8(0xFC), "r/gegen"),
            paste0("fu", intToUtf8(0x308), "r/gegen"),
            paste0("nhie", intToUtf8(c(0x302, 0x300)), "u/i", intToUtf8(0x301), "t"),
            paste0("cafe", intToUtf8(0x301), "@example.com"))
  expect_identical(pakhom:::.clean_reddit(kept, config), kept)

  # Before u/ or r/, letters of other scripts and non-ASCII digits do not, and
  # neither does a modifier letter or an ordinal indicator. A handle glued to
  # them is removed because no email domain follows.
  thanks <- intToUtf8(c(0x8C22, 0x8C22))
  spasibo <- intToUtf8(c(0x0421, 0x043F, 0x0430, 0x0441, 0x0438, 0x0431, 0x043E))
  hindi <- intToUtf8(c(0x0927, 0x0928, 0x094D, 0x092F, 0x0935, 0x093E))
  expect_identical(pakhom:::.clean_reddit(paste0(thanks, "u/someone"), config), thanks)
  expect_identical(pakhom:::.clean_generic(paste0(spasibo, "@ivan"), config), spasibo)
  expect_identical(pakhom:::.clean_generic(paste0(hindi, "@alice"), config), hindi)
  expect_identical(pakhom:::.clean_reddit(paste0(hindi, "u/alice"), config), hindi)
  expect_identical(
    pakhom:::.clean_generic(paste0("call ", intToUtf8(0x0663), "@alice"), config),
    paste0("call ", intToUtf8(0x0663))
  )
  expect_identical(
    pakhom:::.clean_reddit(paste0("call ", intToUtf8(0x0663), "u/alice"), config),
    paste0("call ", intToUtf8(0x0663))
  )
  shin <- intToUtf8(c(0x05E9, 0x05B8, 0x05C1))
  expect_identical(pakhom:::.clean_reddit(paste0(shin, "u/alice"), config), shin)
  expect_identical(
    pakhom:::.clean_reddit(paste0("1", intToUtf8(0xAA), "u/alice"), config),
    paste0("1", intToUtf8(0xAA))
  )
  expect_identical(
    pakhom:::.clean_reddit(paste0("x", intToUtf8(0x02B0), "u/bob n", intToUtf8(0xBA), "r/wfh"), config),
    paste0("x", intToUtf8(0x02B0), " n", intToUtf8(0xBA), "[subreddit]")
  )

  # Emoji and spaces do not either, and a handle glued to one of these emoji is
  # removed.
  heart <- intToUtf8(c(0x2764, 0xFE0F))
  keycap <- intToUtf8(c(0x31, 0x20E3))
  nnbsp <- intToUtf8(0x202F)
  expect_identical(
    pakhom:::.clean_generic(paste0(heart, "@alice ", keycap, "@carol"), config),
    paste0(heart, " ", keycap)
  )
  expect_identical(
    pakhom:::.clean_reddit(paste0("see", nnbsp, "r/remotework"), config),
    paste0("see", nnbsp, "[subreddit]")
  )
  expect_identical(
    pakhom:::.clean_reddit(paste0(keycap, "u/alice ", keycap, "r/secretsub"), config),
    paste0(keycap, " ", keycap, "[subreddit]")
  )

  # A name takes in the text of another script glued to it, but stops at the next
  # mention.
  thai <- intToUtf8(c(0x0E04, 0x0E23, 0x0E31, 0x0E1A))
  expect_identical(
    pakhom:::.clean_reddit(paste0("u/someone", thai, "r/zqxsub"), config),
    "[subreddit]"
  )
  expect_identical(
    pakhom:::.clean_reddit(paste0("r/wfh", intToUtf8(0x2461), "r/remotework"), config),
    paste0("[subreddit]", intToUtf8(0x2461), "[subreddit]")
  )

  # Names can carry combining marks and letter numbers, and their digits need
  # not be ASCII.
  expect_identical(
    pakhom:::.clean_generic(paste0("cc @ali", intToUtf8(0x0663), "ce now"), config),
    "cc  now"
  )
  namaste <- intToUtf8(c(0x0928, 0x092E, 0x0938, 0x094D, 0x0924, 0x0947))
  expect_identical(
    pakhom:::.clean_reddit(paste0("r/remotework", namaste, "r/zqxsub"), config),
    "[subreddit][subreddit]"
  )
  expect_identical(
    pakhom:::.clean_generic(paste0("hi @", namaste, " and @louis", intToUtf8(0x2169), " ok"), config),
    "hi  and  ok"
  )

  # A domain only counts when an ASCII letter or digit follows its dot.
  expect_identical(
    pakhom:::.clean_generic(paste0("hey@bob.", thanks), config),
    paste0("hey.", thanks)
  )

  # An address whose local part is in another script stays too.
  expect_identical(
    pakhom:::.clean_generic(paste0(spasibo, "@example.com"), config),
    paste0(spasibo, "@example.com")
  )

  # A Cyrillic letter or an emoji that arrives without a UTF-8 mark does not
  # count as part of a word or an email domain either.
  unmarked <- function(x) rawToChar(charToRaw(x))
  ka <- unmarked(intToUtf8(c(0x043A)))
  expect_identical(pakhom:::.clean_reddit(paste0(ka, "u/zqx"), config), ka)
  smile <- intToUtf8(0x1F600)
  expect_identical(
    pakhom:::.clean_generic(unmarked(paste0("thanks@bob.", smile, " ok")), config),
    unmarked(paste0("thanks.", smile, " ok"))
  )
})

test_that("hashtag removal works", {
  texts <- c("Feeling #tired and #anxious today")
  config <- list(remove_urls = FALSE, remove_mentions = FALSE,
                 remove_hashtags = TRUE, lowercase = FALSE)
  result <- pakhom:::.clean_reddit(texts, config)
  expect_false(grepl("#tired", result[1]))
  expect_false(grepl("#anxious", result[1]))
})

test_that("HTML entity decoding works", {
  texts <- c("Tom &amp; Jerry &lt;3", "She said &quot;hello&quot; &#39;again&#39;")
  result <- pakhom:::.decode_html_entities(texts)
  expect_equal(result[1], "Tom & Jerry <3")
  expect_equal(result[2], "She said \"hello\" 'again'")
})

test_that("Unicode escape decoding works", {
  texts <- c("It<U+2019>s a test", "No escapes here")
  result <- pakhom:::.decode_unicode_escapes(texts)
  expect_true(grepl("\u2019", result[1]))
  expect_equal(result[2], "No escapes here")
})

test_that("lowercase conversion works when enabled", {
  data <- tibble::tibble(
    std_text = c("THIS IS UPPERCASE TEXT for testing purposes here"),
    std_id = "e1"
  )
  config <- list(min_text_length = 5, max_text_length = 10000,
                 remove_urls = FALSE, remove_mentions = FALSE,
                 remove_hashtags = FALSE, lowercase = TRUE,
                 custom_cleaning_rules = list(),
                 source_type = "generic")
  result <- preprocess_text(data, config)
  expect_equal(result$std_text[1], "this is uppercase text for testing purposes here")
})

test_that("custom cleaning rules are applied", {
  texts <- c("PII: SSN 123-45-6789 should be removed")
  config <- list(
    remove_urls = FALSE, remove_mentions = FALSE,
    remove_hashtags = FALSE, lowercase = FALSE,
    custom_cleaning_rules = list(
      list(pattern = "\\d{3}-\\d{2}-\\d{4}", replacement = "[REDACTED]")
    )
  )
  result <- pakhom:::.clean_text(texts, config, "generic")
  expect_true(grepl("\\[REDACTED\\]", result[1]))
  expect_false(grepl("123-45-6789", result[1]))
})

test_that("Reddit markdown artifacts are stripped", {
  texts <- c("This is **bold** and *italic* text ~~strikethrough~~")
  config <- list(remove_urls = FALSE, remove_mentions = FALSE,
                 remove_hashtags = FALSE, lowercase = FALSE)
  result <- pakhom:::.clean_reddit(texts, config)
  expect_false(grepl("\\*\\*", result[1]))
  expect_false(grepl("~~", result[1]))
  expect_true(grepl("bold", result[1]))
  expect_true(grepl("italic", result[1]))
})
