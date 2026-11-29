# Reproducible single-provider benchmark using local Ollama ----------------

article_is_summarizable <- function(article) {
  abstract <- trimws(if (is.null(article$abstract)) "" else as.character(article$abstract))
  # PubMed prefixes many genuine abstracts with "NA:". Exclude only
  # genuinely absent abstracts and known non-research digest records.
  title <- trimws(if (is.null(article$title)) "" else as.character(article$title))
  if (!nzchar(abstract) || toupper(abstract) %in% c("NA", "N/A", "NONE")) return(FALSE)
  if (grepl("^In Other Journals\\.?$", title, ignore.case = TRUE)) return(FALSE)
  types <- article$publication_types
  if (is.null(types)) types <- character()
  types <- tolower(trimws(unlist(types, use.names = FALSE)))
  excluded <- c("editorial", "news", "comment", "published erratum",
    "retracted publication", "expression of concern", "interview",
    "biography", "obituary", "personal narrative", "directory",
    "bibliography", "legal case")
  !any(types %in% excluded)
}

read_benchmark_articles <- function(root = project_root()) {
  report_dir <- file.path(root, "reports")
  paths <- sort(list.files(report_dir, pattern = "\\.json$", recursive = TRUE, full.names = TRUE))
  if (!length(paths)) stop("No retrieval reports found under reports/.", call. = FALSE)

  records <- list()
  for (path in paths) {
    report <- jsonlite::fromJSON(path, simplifyVector = FALSE)
    if (is.null(report$articles) || !length(report$articles)) next
    is_keyword_report <- identical(report$channel, "keyword")
    journal_id <- if (is.null(report$journal$id)) basename(dirname(path)) else report$journal$id
    journal_name <- if (is.null(report$journal$name)) journal_id else report$journal$name
    for (article in report$articles) {
      pmid <- if (is.null(article$pmid)) "" else as.character(article$pmid)
      abstract <- if (is.null(article$abstract)) "" else as.character(article$abstract)
      if (!nzchar(pmid) || !article_is_summarizable(article)) next
      records[[length(records) + 1L]] <- list(
        pmid = pmid,
        title = if (is.null(article$title)) "" else as.character(article$title),
        abstract = abstract,
        publication_types = if (is.null(article$publication_types)) list() else article$publication_types,
        doi = if (is.null(article$doi)) "" else as.character(article$doi),
        doi_url = if (is.null(article$doi_url)) "" else as.character(article$doi_url),
        pubmed_url = if (is.null(article$pubmed_url)) "" else as.character(article$pubmed_url),
        journal_id = as.character(journal_id),
        journal_name = if (is_keyword_report && !is.null(article$journal)) as.character(article$journal) else as.character(journal_name),
        report_id = if (is.null(report$report_id)) basename(path) else as.character(report$report_id)
      )
    }
  }
  if (!length(records)) return(list())

  pmids <- vapply(records, function(x) x$pmid, character(1))
  records <- records[!duplicated(pmids)]
  ord <- order(
    vapply(records, function(x) x$journal_id, character(1)),
    vapply(records, function(x) x$pmid, character(1))
  )
  records[ord]
}

sample_benchmark_articles <- function(records, sample_size = 12L, seed = 20261113L) {
  sample_size <- as.integer(sample_size)[1]
  seed <- as.integer(seed)[1]
  if (is.na(sample_size) || sample_size < 1L) stop("sample_size must be a positive integer.", call. = FALSE)
  if (is.na(seed)) stop("seed must be an integer.", call. = FALSE)
  if (!length(records)) stop("No candidate articles available for sampling.", call. = FALSE)

  n <- min(sample_size, length(records))
  journal_ids <- sort(unique(vapply(records, function(x) x$journal_id, character(1))))
  set.seed(seed)
  selected <- integer()
  while (length(selected) < n) {
    for (journal_id in journal_ids) {
      if (length(selected) >= n) break
      candidates <- which(vapply(records, function(x) x$journal_id == journal_id, logical(1)))
      candidates <- setdiff(candidates, selected)
      if (length(candidates)) selected <- c(selected, candidates[sample.int(length(candidates), 1L)])
    }
  }
  records[selected]
}

safe_ollama_call <- function(prompt, config, max_attempts = 2L) {
  max_attempts <- suppressWarnings(as.integer(max_attempts)[1])
  if (is.na(max_attempts) || max_attempts < 1L) {
    stop("max_attempts must be a positive integer.", call. = FALSE)
  }

  attempt_prompt <- prompt
  result <- NULL
  summary_repair_source <- NULL
  summary_repair_previous <- NULL
  for (attempt in seq_len(max_attempts)) {
    result <- tryCatch(
      call_ollama(
        prompt = attempt_prompt,
        model = config$model,
        base_url = config$base_url,
        temperature = config$temperature,
        num_ctx = config$num_ctx,
        num_predict = config$num_predict,
        timeout_seconds = config$timeout_seconds
      ),
      error = function(e) {
        list(
          provider = "ollama",
          model = config$model,
          status = "error",
          response_text = "",
          parsed = NULL,
          elapsed_seconds = NA_real_,
          input_tokens = NA_real_,
          output_tokens = NA_real_,
          total_tokens = NA_real_,
          error = conditionMessage(e)
        )
      }
    )

    if (!is.null(summary_repair_source) && identical(result$status, "ok") &&
        !is.null(result$parsed) && is.character(result$parsed$summary) &&
        nzchar(trimws(result$parsed$summary))) {
      repaired_summary <- result$parsed$summary
      count_words <- function(x) {
        words <- strsplit(trimws(x), "[[:space:]]+")[[1]]
        if (length(words) == 1L && !nzchar(words)) 0L else length(words)
      }
      if (count_words(repaired_summary) > 90L ||
          !summary_appears_complete(repaired_summary)) {
        # The model may return a truncated but otherwise valid JSON summary.
        # Fall back to the original and remove complete trailing sentences.
        repaired_summary <- summary_repair_source$summary
        sentences <- strsplit(
          repaired_summary, "(?<=[.!?])\\s+", perl = TRUE
        )[[1]]
        while (length(sentences) > 1L &&
               (count_words(paste(sentences, collapse = " ")) > 90L ||
                !summary_appears_complete(paste(sentences, collapse = " ")))) {
          sentences <- sentences[-length(sentences)]
        }
        repaired_summary <- paste(sentences, collapse = " ")
        if (count_words(repaired_summary) > 90L) {
          words <- strsplit(trimws(repaired_summary), "[[:space:]]+")[[1]]
          repaired_summary <- paste(words[seq_len(90L)], collapse = " ")
        }
      }
      result$parsed <- summary_repair_source
      result$parsed$summary <- repaired_summary
      result$response_text <- jsonlite::toJSON(
        result$parsed, auto_unbox = TRUE, pretty = TRUE, null = "null"
      )
      result$input_tokens <- sum(
        c(summary_repair_previous$input_tokens, result$input_tokens),
        na.rm = TRUE
      )
      result$output_tokens <- sum(
        c(summary_repair_previous$output_tokens, result$output_tokens),
        na.rm = TRUE
      )
      result$total_tokens <- sum(
        c(summary_repair_previous$total_tokens, result$total_tokens),
        na.rm = TRUE
      )
      result$elapsed_seconds <- sum(
        c(summary_repair_previous$elapsed_seconds, result$elapsed_seconds),
        na.rm = TRUE
      )
      summary_repair_source <- NULL
      summary_repair_previous <- NULL
    }

    validation <- if (identical(result$status, "ok")) {
      validate_summary_payload(result$parsed)
    } else {
      list(valid = FALSE, errors = if (is.null(result$error)) "The model response was invalid." else result$error)
    }

    if (isTRUE(validation$valid)) {
      result$quality_check <- "passed"
      result$attempts <- attempt
      return(result)
    }

    result$quality_check <- "failed"
    result$attempts <- attempt
    result$error <- paste(validation$errors, collapse = "; ")

    if (attempt < max_attempts) {
      word_count_error <- any(grepl(
        "summary must contain [0-9]+|summary appears incomplete",
        validation$errors
      ))
      if (word_count_error && identical(result$status, "ok") &&
          !is.null(result$parsed) && is.character(result$parsed$summary)) {
        # Ask the small model to edit only the summary, then merge it into the
        # original parsed payload so other fields cannot be corrupted.
        summary_repair_source <- result$parsed
        summary_repair_previous <- result
        attempt_prompt <- paste(
          "Edit the scientific summary below. Keep it within 45–90 words.",
          "Keep the key question, approach, main result, and implication.",
          "Use complete sentences and finish the final sentence; do not end mid-phrase.",
          "Remove secondary details and redundancy. Do not add facts.",
          "Return ONLY one valid JSON object with a single field named summary.",
          "Do not repeat phrases or include commentary or Markdown fences.",
          "",
          "Original summary:",
          result$parsed$summary,
          "",
          "Validation feedback:",
          paste0("- ", validation$errors, collapse = "\n"),
          sep = "\n"
        )
      } else {
        attempt_prompt <- paste(
          prompt,
          "",
          "QUALITY-CONTROL RETRY:",
          "Your previous response did not pass validation for these reasons:",
          paste0("- ", validation$errors, collapse = "\n"),
          "Return a corrected JSON object using exactly the three requested fields.",
          "The summary must contain 45–90 words. Proofread every field for spelling errors, malformed words, fragments, duplicated phrases, and punctuation mistakes.",
          "Do not add a relevance assessment, limitations, caveats, or any other fields.",
          sep = "\n"
        )
      }
    }
  }

  if (identical(result$status, "ok")) result$status <- "invalid_summary"
  result
}

benchmark_metrics <- function(results) {
  rows <- lapply(results, function(paper) {
    x <- paper$ollama
    numeric_value <- function(name) {
      value <- x[[name]]
      if (is.null(value) || !length(value) || is.na(value[[1]])) return(NA_real_)
      as.numeric(value[[1]])
    }
    text_value <- function(object, name, default = "") {
      value <- object[[name]]
      if (is.null(value) || !length(value) || is.na(value[[1]])) return(default)
      as.character(value[[1]])
    }

    data.frame(
      pmid = text_value(paper$article, "pmid", NA_character_),
      journal = text_value(paper$article, "journal_name", ""),
      provider = "ollama",
      model = text_value(x, "model", ""),
      status = text_value(x, "status", "unknown"),
      elapsed_seconds = numeric_value("elapsed_seconds"),
      input_tokens = numeric_value("input_tokens"),
      output_tokens = numeric_value("output_tokens"),
      total_tokens = numeric_value("total_tokens"),
      error = text_value(x, "error", ""),
      stringsAsFactors = FALSE
    )
  })
  if (!length(rows)) return(data.frame())
  do.call(rbind, rows)
}

summary_field <- function(parsed, field, fallback = NULL) {
  values <- summary_values(parsed, field)
  if (!length(values)) return(fallback)
  paste(values, collapse = "; ")
}

write_benchmark_markdown <- function(results, run_id, prompt_version, output_path) {
  lines <- c("# Paper summaries", "")
  for (paper in results) {
    article <- paper$article
    title <- if (is.null(article$title) || !nzchar(article$title)) "Untitled paper" else article$title
    journal <- if (is.null(article$journal_name)) "Unknown journal" else article$journal_name
    pmid <- if (is.null(article$pmid)) "" else article$pmid
    metadata <- paste0("PMID: ", pmid, " | Journal: ", journal)

    lines <- c(lines, paste0("## ", title), "", metadata)
    if (!is.null(article$pubmed_url) && nzchar(article$pubmed_url)) {
      lines <- c(lines, paste0("PubMed: ", article$pubmed_url))
    }
    lines <- c(lines, "")

    x <- paper$ollama
    if (identical(x$status, "ok") && !is.null(x$parsed)) {
      summary <- summary_field(x$parsed, "summary", x$response_text)
      if (!is.null(summary) && nzchar(trimws(summary))) {
        lines <- c(lines, "**Summary**", "", summary, "")
      }

      findings <- summary_values(x$parsed, "key_findings")
      if (length(findings)) {
        lines <- c(lines, "**Key findings**", "", paste0("- ", findings), "")
      }

      fields <- list(
        "Scientific significance" = "scientific_significance"
      )
      for (heading in names(fields)) {
        value <- summary_field(x$parsed, fields[[heading]])
        if (!is.null(value) && nzchar(trimws(value))) {
          lines <- c(lines, paste0("**", heading, "**"), "", value, "")
        }
      }
    } else if (!is.null(x$response_text) && nzchar(x$response_text)) {
      lines <- c(lines, x$response_text, "")
    } else {
      error <- if (is.null(x$error)) "No summary was returned." else x$error
      lines <- c(lines, paste0("Summary unavailable: ", error), "")
    }
    lines <- c(lines, "---", "")
  }
  writeLines(lines, output_path, useBytes = TRUE)
}

run_llm_benchmark <- function(
  sample_size = NULL,
  seed = NULL,
  root = project_root(),
  config_path = file.path(root, "config", "llm.yml")
) {
  config <- yaml::read_yaml(config_path)$benchmark
  if (is.null(sample_size)) sample_size <- as.integer(config$sample_size)
  if (is.null(seed)) seed <- as.integer(config$seed)
  articles <- read_benchmark_articles(root)
  selected <- sample_benchmark_articles(articles, sample_size, seed)
  prompt_template <- read_summary_prompt_template(file.path(
    root, "prompts", paste0(config$prompt_version, ".txt")
  ))

  run_id <- format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC")
  paper_results <- list()
  for (i in seq_along(selected)) {
    article <- selected[[i]]
    prompt <- build_summary_prompt(article, prompt_template)
    message(sprintf("[%d/%d] Benchmarking PMID %s: %s", i, length(selected), article$pmid, article$title))

    ollama_result <- safe_ollama_call(prompt, config$ollama)
    paper_results[[i]] <- list(
      article = article,
      ollama = ollama_result
    )
    if (i < length(selected)) Sys.sleep(1)
  }

  output_dir <- file.path(root, "data", "benchmarks", run_id)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  metrics <- benchmark_metrics(paper_results)
  result_file <- file.path(output_dir, "benchmark.json")
  metrics_file <- file.path(output_dir, "metrics.csv")
  markdown_file <- file.path(output_dir, "summaries.md")

  result <- list(
    schema_version = 2L,
    run_id = run_id,
    generated_at_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
    prompt_version = config$prompt_version,
    prompt_template = prompt_template,
    requested_sample_size = as.integer(sample_size),
    actual_sample_size = length(selected),
    sampling_seed = as.integer(seed),
    models = list(ollama = config$ollama$model),
    papers = paper_results
  )
  write_json_atomic(result, result_file)
  utils::write.csv(metrics, metrics_file, row.names = FALSE, na = "")
  write_benchmark_markdown(paper_results, run_id, config$prompt_version, markdown_file)

  failed <- sum(metrics$status != "ok")
  message("Benchmark artifacts written to: ", output_dir)
  message("Successful outputs: ", sum(metrics$status == "ok"), " / ", nrow(metrics))

  if (failed > 0L) {
    stop(failed, " Ollama call(s) failed or returned invalid JSON. Partial results were saved.", call. = FALSE)
  }
  invisible(list(result = result, metrics = metrics, output_dir = output_dir))
}
