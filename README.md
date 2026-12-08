# Literature Radar

Automated PubMed monitoring, Ollama-based paper summaries, and a compact journal-by-journal website.

## How it works

- **Journal retrieval:** two enabled journals are checked each week using PubMed Create Date (\`crdt\`). Journals rotate fairly so each enabled journal is revisited approximately every five weeks (with 10 enabled journals).
- **Initial scan:** when the monitoring registry is first set up, all enabled journals receive an initial backfill. After that, the routine schedule is strictly two journals per week.
- **Keyword retrieval:** the configured PubMed keyword searches run separately every week and search across PubMed journals, not just the two selected journal titles. The current keyword is **Regulatory T cells** (including common Treg wording).
- **Tracking:** each journal and keyword has its own successful retrieval cursor; reports are immutable and papers are deduplicated by PMID.
- **Summaries:** Ollama generates summaries in batches of 24 after successful retrieval and every six hours while papers remain in the queue. Manual dispatch is also available. This six-hour schedule is for processing summaries only; it does not send daily Telegram updates.
- **Website:** GitHub Pages is rebuilt after retrieval, summarization, or relevant source changes.

The registry currently contains 10 enabled journals. The weekly journal rotation is two journals per run; the independent keyword search is additional. New journals receive an initial 30-day retrieval window. Summary generation uses Ollama only; no external LLM API key is required.

## Configuration

- \`config/journals.yml\`: journal names, ISSNs, enabled status, and retrieval settings. \`journals_per_run: 2\` controls the routine weekly rotation.
- \`config/keywords.yml\`: PubMed keyword queries, initial backfill settings, and preferred journal/publisher-group ordering.
- \`config/llm.yml\`: Ollama model and generation settings.
- \`prompts/\`: versioned summary prompts.

## Workflows

- **Weekly PubMed retrieval:** scheduled for Monday at 04:17 UTC (05:17 in Belgium in winter, 06:17 in summer). It checks exactly two journals after the initial full scan, and runs the configured keyword search separately. It can also be started manually; leave journal IDs blank to use the automatic two-journal rotation.
- **Automatic paper summaries:** processes up to 24 papers per run, then continues every six hours.
- **Ollama benchmark:** optional manual workflow for evaluating a reproducible sample separately from production summaries.
- **Publish Quarto website:** renders and deploys the site to GitHub Pages.

## Website

The homepage separates journal updates from keyword-search updates. Keyword searches cover all PubMed journals; preferred journals and configured publisher groups are shown first, while other matching papers remain included. Opening a journal shows its latest update immediately; older updates are available in a collapsed history. Each paper shows a short AI summary preview, with findings, study type, scientific significance, and the original abstract available in the expanded details.

Telegram is a **Monday-only weekly digest**: one overview listing the two journals checked and their paper counts, plus the separate keyword search and its count; then individual Top 5 paper messages when their summaries are ready. The six-hour summarization schedule never sends a Telegram digest on other days. A Monday-only watchdog checks at 07:17 UTC that the weekly retrieval succeeded and retries only if needed. Top 5 selection excludes records that cannot receive an AI summary, such as errata or papers without abstracts, before ranking.

The site is published at <https://gabnasello.github.io/literature-radar/>.

To enable GitHub Pages, open **Settings → Pages** and set the build source to **GitHub Actions**.

## Local development

Install the R dependencies, then run:

\`\`\`sh
Rscript tests/testthat.R
Rscript scripts/run_retrieval.R
Rscript scripts/run_summarization.R
quarto render website
\`\`\`
