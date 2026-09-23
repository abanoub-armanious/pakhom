# pakhom 1.1.0.9000

- Representative quotes with a negative sentiment score are now labeled
  "Strongly Negative" or "Mildly Negative" in reports. The methodological note
  on bimodal sentiment is also reworded.
- Example text in the built-in COM-B framework and in the Mode 2
  research-question coverage prompt has changed. Mode 3 runs that apply the
  built-in COM-B framework therefore record a different `framework_hash` in
  `run_metadata.json` than the same run made with 1.1.0. Runs finalized under
  1.1.0 keep the framework copy archived with them.
- The default Anthropic primary model is now `claude-sonnet-5`. The model
  1.1.0 used, `claude-sonnet-4-20250514`, was retired by Anthropic on
  2026-06-15, so on 1.1.0 defaults every Anthropic request to the primary
  model fails.
- The API key is now read from the environment variable that `api_key_env`
  names. Earlier versions sent the variable's name instead of its value
  whenever a configuration had no `api_key` field, which covers the bundled
  template, so every request failed with an authentication error.
- Anthropic models that do not accept a sampling temperature, including
  `claude-sonnet-5`, now work. pakhom leaves the temperature out for them,
  and the methods appendix of Mode 2 and Mode 3 reports marks those tasks as
  "not sent." To keep temperature control, set `claude-sonnet-4-6` as the
  primary model. Models that also refuse forced tool use, such as
  `claude-opus-5-5`, are not yet supported.
- The methods appendix now also marks the temperature as "not sent" for
  tasks run on an OpenAI o-series model. These models never received one,
  although earlier versions listed the configured value.
- The bundled configuration template and the getting-started article now set
  the Anthropic `fast` model to `claude-haiku-4-5-20251001`, matching the
  package's built-in default.
- The error raised when an AI request fails now reports the number of
  attempts actually made. It previously reported the `max_retries` value even
  when a permanent failure stopped the request after one attempt.
- A structured Anthropic response cut short by the output token limit is
  now reported as truncated.

# pakhom 1.1.0

## Reddit scraper

- Long scrapes no longer stop when the OAuth token expires. The token is
  refreshed shortly before expiry and re-requested once on a 401.
- Comment collection now captures full comment trees. Nested replies are
  walked recursively and "load more comments" batches are expanded. Deep
  "continue this thread" branches are followed through a re-fetch rooted at
  the parent comment, and the initial listing request asks for more comments
  per post than before.
- Comment fetching is recoverable. A new `comments_scraped_at` column on the
  posts table (added automatically to existing databases) records which posts
  have complete comments, and a post whose comment fetch failed is retried on
  the next run. The return value gains a `comment_fetch_failures` count.
- Incomplete collection is surfaced instead of silent. A subreddit whose
  listing stopped on an API error is reported in the new
  `truncated_subreddits` return field and flagged in the log.
- `posts_per_subreddit` now counts only newly added posts, so re-running the
  scraper reaches new content instead of spending its budget on entries
  already stored. Posts are committed page by page before their comments are
  fetched, so an error during comment fetching cannot discard them. The
  progress bar can no longer over-run its total and abort the scrape.
- Rate limits are honored: a 429 response waits for the interval the API
  requests (capped at five minutes) before retrying.
- `sort_by` and `time_filter` are validated up front, so a typo fails
  immediately with a clear message instead of silently returning nothing.
- Credentials and the user agent resolve environment-first: the
  `REDDIT_CLIENT_ID` / `REDDIT_CLIENT_SECRET` / `REDDIT_USER_AGENT`
  environment variables now take precedence over the corresponding config
  fields, so if both were set the environment value now wins. The shipped
  config template leaves `reddit_user_agent` empty; a version-stamped
  default is generated at scrape time when nothing is set.

## Configuration wizards

- The web wizard gains a Scraping step covering the scraper settings.
  Credentials stay in the environment and are never written to the file.
  Disabling scraping writes an explicit `enabled: false`, and saved configs
  always carry a `scraping` block.
- Both wizards now pre-load an existing `config.yaml`, so every prompt or
  field shows the saved value. In the web wizard, hand-edited sections
  survive a re-save, and the provider step no longer resets pre-loaded model
  fields unless the provider is actually changed.
- The command-line wizard gains the same scraper prompts.

## Reports and exports

- Representative quotes in reports and the per-theme entry tables now display
  the cleaned analytic text (`std_text`), matching the documented
  preprocessing contract; earlier versions showed the raw platform text on
  these two surfaces. Quotes shown in reports now correspond exactly to the
  text that quote verification checks. The raw platform text remains
  available in the `original_text` column of the loaded data.

## Provenance and error handling

- `run_metadata.json` now records the installed package's commit
  (`package_sha`) alongside the package version, for installations made from
  a git remote.
- Provider error messages are reduced to the HTTP status plus a masked
  summary of the provider's structured error before they reach the console or
  the audit trail; raw response bodies are no longer embedded in error
  messages.

## Configuration

- Four output options that had no effect are removed: `export_csv`,
  `export_json`, `generate_theme_details`, and `checkpoint_dir`. Exports are
  always written, and theme detail pages accompany every generated report.
  Checkpoints always live inside the run directory. A config file still
  carrying these keys loads normally
  and logs a note that they can be deleted.

## Documentation

- New vignette: "What Leaves Your Machine: Data Flow and Privacy",
  documenting the network calls the package makes and what a finished run
  directory contains. SECURITY.md is expanded to match.

# pakhom 1.0.1

- Saturation checks are now scheduled by the number of coded entries rather
  than the raw corpus size. On corpora where most entries are skipped, the
  check is evaluated at appropriate intervals instead of being keyed to total
  corpus size. Finalized runs and existing checkpoints are unaffected.

# pakhom 1.0.0

> This is the initial release of pakhom.

pakhom conducts AI-assisted thematic analysis with *methodology as architecture*:
what a run does is fixed by the methodology mode declared in its configuration,
not left to user discipline at call time. The same corpus, analyzed under
different declared methodologies, is treated differently by construction.

## Three methodology modes

- **Reflexive scaffold (Mode 1).** An AI "provocateur" interrogates the
  researcher's own coding rather than authoring themes. It surfaces
  counter-narratives, blind spots, and alternative readings, with a reflexive
  memo trail. Counter-evidence provocations draw on a bounded, disclosed
  sample of corpus entries from outside the theme, so disconfirming readings
  are grounded in the data. For researchers who hold that interpretation must
  stay human.
- **Codebook collaborative (Mode 2).** Inductive, bottom-up coding of the corpus
  into an emergent codebook, then multi-pass AI-judged clustering into themes.
- **Framework applied (Mode 3).** Deductive coding against a supplied framework
  (the Theory of Planned Behavior, COM-B, and the Theoretical Domains Framework
  are built in), with explicit, transparent handling of segments the framework
  does not capture.

## Design principles

- **The AI judges convergence; the package sets no count thresholds.** Theme
  count, clustering depth, and saturation are decided per data, research
  question, and codebook, never against a hardcoded target. A flat result and
  a deep hierarchy are equally valid outcomes.
- **The package groups codes; it never combines them into new codes.** Clustering
  returns only a partition of the existing codes; a theme's membership is the
  union of the grouped codes; labeling is a separate pass that runs after
  clustering.
- **Explain, don't gate.** Statistics, small-sample cautions, and exclusions are
  surfaced with their evidence rather than silently dropped or hidden behind a
  pass/fail threshold.

## AI as analyst

The Methodology Assistant lets the AI choose, per metric column, which
descriptive statistics are meaningful for the data at hand and articulate why,
drawing from a fixed catalog of deterministic primitives. The AI reasons; the
package computes. It also returns a per-column small-sample reliability floor,
used to flag spread and shape statistics computed on too few entries.

## Universal transparency and anti-fabrication

Every mode, with no opt-out, enforces a foundational transparency layer:

- **Quote provenance.** Every AI-attributed quote passes a verification
  ladder against the source text (string match, normalized match, substring
  search, plus an optional embedding-similarity step); fabricated or drifted
  quotes are dropped and logged, never rendered, and verification successes
  are logged too, so verification rates carry a real denominator. (This
  stance is motivated by Jowsey et al. 2025, the "Frankenstein" finding on
  generative-AI quote fabrication in qualitative work.)
- **Whole-corpus coverage.** Reports assert what fraction of the corpus was
  processed and coded, and distinguish intentional early stops (saturation) from
  silent truncation. Within-entry truncation against the per-entry prompt cap
  is measured and disclosed on the coverage card (entries truncated,
  characters sent to the model), never silently absorbed.
- **Participant spread.** Per-theme participant counts guard against a theme that
  rests on a single prolific voice.
- **Audit trail.** Every AI decision is logged to JSONL with a methodology stamp,
  and every output carries the methodology declaration.

## Reporting

Publication-quality, self-contained HTML reports, plus CSV and JSON artifacts:
per-theme cards with representative quotes selected by analytic fit; a
paper-style per-subtheme statistics layer; correlation analysis that flags
circular, analyst-internal pairs rather than headlining them; a theme
co-occurrence network; a Longitudinal Patterns section (theme prevalence and
emergence over time, also returned to the caller as `temporal_results`); a
research-question
coverage section showing where each named facet of the focus landed across the
themes; and an auto-generated methodology appendix that describes the methods
actually run. A companion methodological-transparency report bundles the
provenance, coverage, and audit evidence for peer review.

## Workflow and interoperability

- **Providers.** OpenAI and Anthropic, with provider-appropriate handling of
  structured output and source-grounded citations. By design (the
  anti-fabrication layer), Anthropic coding uses the Citations API prevention path
  while OpenAI uses the forced-tool_use schema path, and semantic code retrieval
  is OpenAI-only. This per-provider asymmetry adds a small coding-path component
  to any OpenAI-vs-Anthropic comparison and is now disclosed wherever
  cross-provider comparison is documented (`?compare_models`, README), with the
  recommendation to corroborate label-level metrics with content-level theme
  correspondence and to prefer same-provider repeats for pure inter-model
  reliability.
- **Reproducibility.** Checkpointed, resumable runs; soft-lock and
  `parent_run_id` for auditable, comparable re-runs.
- **Failure containment.** An aggregate AI-failure breaker stops the run with
  a resume hint when AI calls fail for too many consecutive entries or too
  large a fraction of attempted entries (configurable via
  `max_consecutive_entry_failures` and `max_failed_entry_fraction`); only
  real call failures count, never AI-judged skips, and failed entries are
  retried on resume. A crashed sentiment step resumes from its partial
  checkpoint instead of re-scoring the corpus.
- **Researcher review.** Optional mid-pipeline pause points to review and edit
  the codebook and themes (via CSV or QDPX) before the report is built.
- **QDA-software interoperability.** QDPX export structurally conformant to
  the REFI-QDA project-exchange format (`urn:QDA-XML:project:1.0`), with
  GUID-identified elements and GUID-named plain-text sources, for import into
  NVivo, ATLAS.ti, and MAXQDA.
- **Reflexive memos as data.** Typed memos with a Markdown round-trip.
- **Configuration.** A guided Shiny wizard and CLI helpers write a valid
  configuration, including the mandatory methodology block.

## Methodology and acknowledgements

pakhom's design is empirically motivated by Sarkar 2024 (*AI Should Challenge,
Not Obey*), Jowsey et al. 2025 (the Frankenstein finding), and Braun and Clarke
2022 (reflexive thematic analysis). The name *pakhom* (Coptic for "eagle")
honors Saint Pachomius the Great (c. 292-348 CE), whose written Rule of communal
discipline established the genre of methodology-as-written-document, of which
this package is a digital descendant.
