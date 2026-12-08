test_that("empty and placeholder summary fields are suppressed", {
  expect_equal(summary_values(list(study_type = "Not specified in abstract"), "study_type"), character())
  expect_equal(summary_values(list(limitations = "Not returned."), "limitations"), character())
  expect_equal(summary_values(list(key_findings = list()), "key_findings"), character())
  expect_equal(summary_values(list(summary = "A real finding."), "summary"), "A real finding.")
})

test_that("site data joins papers, immutable reports, and successful summaries", {
  root <- tempfile("literature-radar-site-")
  dir.create(file.path(root, "data", "papers"), recursive = TRUE)
  dir.create(file.path(root, "data", "benchmarks", "run-1"), recursive = TRUE)
  dir.create(file.path(root, "reports", "test-journal"), recursive = TRUE)
  dir.create(file.path(root, "config"), recursive = TRUE)

  writeLines(
    "journals:\n  - id: test-journal\n    name: Test Journal\n    enabled: true\n",
    file.path(root, "config", "journals.yml")
  )

  article <- list(
    pmid = "123",
    title = "A test paper",
    abstract = "A test abstract.",
    journal = "Test Journal",
    authors = list("First Author", "Second Author"),
    publication_date = "2026-11-01",
    pubmed_url = "https://pubmed.ncbi.nlm.nih.gov/123/"
  )
  pending_article <- list(
    pmid = "124",
    title = "Pending paper",
    abstract = "An abstract awaiting a summary.",
    journal = "Test Journal",
    publication_date = "2026-10-20",
    pubmed_url = "https://pubmed.ncbi.nlm.nih.gov/124/"
  )
  no_abstract_article <- list(
    pmid = "125",
    title = "No abstract paper",
    abstract = "",
    journal = "Test Journal",
    publication_date = "2026-10-10",
    pubmed_url = "https://pubmed.ncbi.nlm.nih.gov/125/"
  )
  jsonlite::write_json(
    list(article, pending_article, no_abstract_article),
    file.path(root, "data", "papers", "papers.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )

  report <- list(
    report_id = "test-report",
    generated_at_utc = "2026-11-13T10:00:00Z",
    journal = list(id = "test-journal", name = "Test Journal"),
    retrieval_window = list(query_start_inclusive = "2026-10-14", end_inclusive = "2026-11-13"),
    search = list(new_count = 1, fetched_count = 1),
    articles = list(pending_article, no_abstract_article, article)
  )
  jsonlite::write_json(
    report,
    file.path(root, "reports", "test-journal", "test-report.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )

  benchmark <- list(
    generated_at_utc = "2026-11-13T11:00:00Z",
    papers = list(list(
      article = list(pmid = "123"),
      ollama = list(
        status = "ok",
        model = "qwen3:4b",
        parsed = list(
          summary = paste0(paste(rep("evidence", 45), collapse = " "), "."),
          key_findings = list("A reported finding."),
          study_type = "Experimental study",
          scientific_significance = "The study adds evidence about the process under investigation."
        )
      )
    ))
  )
  jsonlite::write_json(
    benchmark,
    file.path(root, "data", "benchmarks", "run-1", "benchmark.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )

  site <- load_literature_site_data(root)
  expect_equal(site$paper_count, 3L)
  expect_equal(site$report_count, 1L)
  expect_equal(site$summary_count, 1L)
  expect_equal(site$papers[[1]]$journal_name, "Test Journal")
  expect_equal(site$papers[[1]]$summary$parsed$summary, paste0(paste(rep("evidence", 45), collapse = " "), "."))
  expect_equal(site$reports[[1]]$article_count, 3L)
  expect_equal(site$reports[[1]]$summary_count, 1L)
  expect_equal(
    vapply(site$reports[[1]]$articles, function(x) x$pmid, character(1)),
    c("123", "124", "125")
  )
  expect_equal(site$reports[[1]]$articles[[1]]$summary$parsed$summary, paste0(paste(rep("evidence", 45), collapse = " "), "."))

  rendered <- paste(capture.output(site_render_update_page(site, "test-report")), collapse = "\n")
  expect_lt(regexpr("A test paper", rendered)[[1]], regexpr("Pending paper", rendered)[[1]])
  expect_lt(regexpr("Pending paper", rendered)[[1]], regexpr("No abstract paper", rendered)[[1]])
  expect_match(rendered, "Show more", fixed = TRUE)
  expect_match(rendered, "The study adds evidence about the process under investigation.", fixed = TRUE)
  expect_match(rendered, "A reported finding.", fixed = TRUE)
  expect_match(rendered, "full-ai-summary", fixed = TRUE)
  expect_lt(regexpr("The study adds evidence about the process under investigation.", rendered)[[1]],
            regexpr("Show more", rendered)[[1]])
  expect_lt(regexpr("Show more", rendered)[[1]],
            regexpr("evidence evidence evidence", rendered)[[1]])
  expect_false(grepl("Study design:", rendered, fixed = TRUE))
  expect_match(rendered, "AI summary pending", fixed = TRUE)
  expect_false(grepl("Relevance", rendered, fixed = TRUE))
  expect_false(grepl("Limitations", rendered, fixed = TRUE))
  expect_equal(site$journals[[1]]$latest_report$report_id, "test-report")
  expect_length(site$journals[[1]]$reports, 1L)
  expect_equal(site$journals[[1]]$summary_count, 1L)
  expect_equal(site$journals[[1]]$latest_summary_at, "2026-11-13T11:00:00Z")
  expect_length(site_visible_journals(site$journals), 1L)

  older_report <- list(
    report_id = "older-report",
    journal_id = "test-journal",
    journal_name = "Test Journal",
    generated_at_utc = "2026-10-01T10:00:00Z",
    start_date = "2026-09-01",
    end_date = "2026-10-01",
    article_count = 0L,
    summary_count = 0L,
    summarisable_count = 0L,
    articles = list()
  )
  site_with_history <- site
  site_with_history$journals[[1]]$reports <- c(
    site$journals[[1]]$reports,
    list(older_report)
  )
  journal_rendered <- paste(
    capture.output(site_render_journal_page(site_with_history, "test-journal")),
    collapse = "\n"
  )
  expect_match(journal_rendered, "A test paper", fixed = TRUE)
  expect_match(journal_rendered, "Other and older updates (1)", fixed = TRUE)
  expect_match(journal_rendered, "../updates/older-report.html", fixed = TRUE)
  expect_false(grepl("<h2>Updates</h2>", journal_rendered, fixed = TRUE))

  # Removing a journal from the monitoring configuration must not remove its archive.
  writeLines("journals: []\n", file.path(root, "config", "journals.yml"))
  archived_site <- load_literature_site_data(root)
  expect_length(archived_site$journals, 1L)
  expect_equal(archived_site$journals[[1]]$id, "test-journal")
  expect_false(archived_site$journals[[1]]$configured)
  expect_false(archived_site$journals[[1]]$enabled)
  expect_equal(archived_site$journals[[1]]$latest_report$report_id, "test-report")
})

test_that("summary previews are concise", {
  expect_equal(site_summary_preview("One two three four five", max_words = 3L), "One two three…")
  expect_equal(site_summary_preview("One two three", max_words = 3L), "One two three")
})

test_that("summarization queue excludes only successfully summarized papers", {
  records <- list(
    list(pmid = "100", title = "Already done", journal_id = "a", report_id = "update-a"),
    list(pmid = "200", title = "Needs summary", journal_id = "a", report_id = "update-a"),
    list(pmid = "300", title = "Failed before", journal_id = "b", report_id = "update-b"),
    list(pmid = "400", title = "Another paper", journal_id = "c", report_id = "update-c")
  )
  pending <- pending_summarization_articles(records, completed_pmids = "100")
  expect_equal(vapply(pending[1:3], function(x) x$report_id, character(1)),
               c("update-a", "update-b", "update-c"))
  expect_equal(vapply(pending, function(x) x$pmid, character(1)), c("200", "300", "400"))
  expect_length(pending_summarization_articles(list(), character()), 0L)
})

test_that("publication dates support year-only and tolerate unknown formats", {
  expect_equal(site_format_date("2026"), "2026")
  expect_equal(site_format_date("2026-11-13"), "13 Nov 2026")
  expect_equal(site_format_date("2026/11/13"), "13 Nov 2026")
  expect_equal(site_format_date("Spring 2026"), "Spring 2026")
})

test_that("homepage lists only enabled journals and shows only their update dates", {
  journals <- list(
    list(
      id = "older", name = "Older Journal", enabled = TRUE, summary_count = 1L,
      latest_summary_at = "2026-11-01T11:00:00Z",
      latest_report = list(generated_at_utc = "2026-11-01T10:00:00Z")
    ),
    list(
      id = "empty", name = "Empty Journal", enabled = TRUE, summary_count = 0L,
      latest_summary_at = "",
      latest_report = list(generated_at_utc = "2026-11-14T10:00:00Z")
    ),
    list(
      id = "newer", name = "Newer Journal", enabled = TRUE, summary_count = 2L,
      latest_summary_at = "2026-11-14T09:00:00Z",
      latest_report = list(generated_at_utc = "2026-11-13T10:00:00Z")
    )
  )

  visible <- site_visible_journals(journals)
  expect_equal(
    vapply(visible, `[[`, character(1), "id"),
    c("empty", "newer")
  )

  rendered <- site_render_homepage_journal_list(journals)
  expect_match(rendered, "Last update 14 Nov 2026", fixed = TRUE)
  expect_false(grepl("Latest summary", rendered, fixed = TRUE))
  expect_false(grepl("Latest summary", rendered, fixed = TRUE))
  expect_match(rendered, 'href="journals/newer.html"', fixed = TRUE)
  expect_equal(lengths(regmatches(rendered, gregexpr("<li>", rendered, fixed = TRUE))), 2L)
})

test_that("news-labelled and editorial records are not summarized and appear after research papers", {
  news <- list(
    pmid = "digest-1", title = "In Other Journals.",
    abstract = "NA: Editors' selections from the current science issue."
  )
  editorial <- list(
    pmid = "editorial-1", title = "An editorial",
    abstract = "This is editorial prose rather than a research abstract.",
    publication_types = list("Editorial")
  )
  research <- list(
    pmid = "research-1", title = "A research paper",
    abstract = "NA: A structured research abstract with methods and results."
  )
  expect_false(article_is_summarizable(news))
  expect_false(article_is_summarizable(editorial))
  expect_true(article_is_summarizable(research))
  expect_false(site_is_summarizable(news))
  expect_false(site_is_summarizable(editorial))
  expect_true(site_is_summarizable(research))

  news$summary <- list(parsed = list(summary = paste(rep("generic", 45), collapse = " ")))
  research$summary <- list(parsed = list(summary = paste(rep("research", 45), collapse = " ")))
  ordered <- site_sort_report_articles(list(news, editorial, research))
  expect_equal(vapply(ordered, function(x) x$pmid, character(1)),
               c("research-1", "digest-1", "editorial-1"))
  rendered <- paste(capture.output(site_render_paper_card(news)), collapse = "")
  expect_match(rendered, "No AI summary for this item", fixed = TRUE)
  expect_false(grepl("generic", rendered, fixed = TRUE))
})

test_that("Top 5 excludes records that cannot receive an AI summary", {
  make_article <- function(pmid, title, abstract, publication_types = list("Journal Article")) {
    list(
      pmid = pmid,
      title = title,
      abstract = abstract,
      publication_types = publication_types,
      journal = "Test Journal",
      publication_date = "2026-12-07"
    )
  }

  journal_a_articles <- list(
    make_article("a-erratum", "Regulatory T cells drive bone regeneration with biomaterials", "",
                 list("Published Erratum")),
    make_article("a-1", "Immune regulation improves bone repair with hydrogel biomaterials",
                 "A complete research abstract describing the experimental study and its findings."),
    make_article("a-2", "A biomaterial scaffold supports tissue regeneration",
                 "A complete research abstract describing the experimental study and its findings.")
  )
  journal_b_articles <- list(
    make_article("b-erratum", "Regulatory T cells promote bone regeneration", "",
                 list("Published Erratum")),
    make_article("b-1", "Immunoregulatory mechanisms in tissue repair",
                 "A complete research abstract describing the experimental study and its findings."),
    make_article("b-2", "A new platform for regenerative medicine",
                 "A complete research abstract describing the experimental study and its findings.")
  )
  flexible_article <- make_article(
    "keyword-1",
    "Regulatory T cells promote bone regeneration",
    "A complete research abstract describing the experimental study and its findings."
  )
  flexible_article$journal <- "Other Journal"

  report_a <- list(journal_id = "journal-a", journal_name = "Journal A",
                   articles = journal_a_articles)
  report_b <- list(journal_id = "journal-b", journal_name = "Journal B",
                   articles = journal_b_articles)
  site <- list(
    reports = list(report_a, report_b),
    journals = list(
      list(id = "journal-a", name = "Journal A", enabled = TRUE, reports = list(report_a)),
      list(id = "journal-b", name = "Journal B", enabled = TRUE, reports = list(report_b))
    ),
    keywords = list(list(reports = list(list(articles = list(flexible_article)))))
  )

  selected <- site_top_five(site)
  expect_length(selected, 5L)
  expect_true(all(vapply(selected, site_is_summarizable, logical(1))))
  selected_ids <- vapply(selected, function(x) x$pmid, character(1))
  expect_false(any(selected_ids %in% c("a-erratum", "b-erratum")))
  sources <- vapply(selected, function(x) x$selection_source, character(1))
  expect_equal(sum(sources == "Journal A"), 2L)
  expect_equal(sum(sources == "Journal B"), 2L)
  expect_equal(sum(sources == "Flexible selection"), 1L)
})
