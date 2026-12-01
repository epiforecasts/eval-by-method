# Blinded LLM review of model structure classifications -------------------
# The costly steps only: snapshot inputs, fetch linked sources, classify with
# Claude, validate. Sourcing defines functions and runs nothing. The comparison
# with the human raters is in R/sensitivity/check-classification-llm.qmd.
#
# Blinding: only the columns in `llm_payload_fields` may reach the LLM. Rater
# tabs, the model-classification tab and data/model-classification.csv are
# never read here. assert_payload_blinded() runs on every payload before export.
library(here)
library(dplyr)
library(readr)
library(purrr)
library(stringr)
library(httr2)

llm_data_dir <- here("data", "llm-classification")
llm_output_dir <- here("output", "sensitivity", "llm-classification")

# Same sheet as get_metadata_processed() in R/utils-metadata.R
llm_sheet_url <- "https://docs.google.com/spreadsheets/d/1XgXLYBCpdtjztJFhWDJz6G7A_Uw92dnnr-WFqGAFGn4/edit#gid=0"

# Whitelist of metadata columns sent to the LLM
llm_payload_fields <- c("model_abbr", "team_name", "model_name",
                        "methods", "methods_long", "data_inputs",
                        "website_url", "repo_url", "citation")

# Columns and values that must never reach the LLM: rater-tab columns, the
# classification tab's columns, and the category labels as column names
llm_forbidden_fields <- c("KS", "FB", "SF", "JM", "model", "classification",
                          "method_type", "mathematical_type",
                          "empirical_type", "notes", "votes", "agreement",
                          "raters", "analysed")

source_words_max <- 6000   # truncate each linked source at this many words
# Any retrieved text is sent, however short. A model with none relies on its
# metadata (methods, methods_long) alone.
source_words_usable <- 1
wayback_timestamp <- "20220601" # period the human raters worked in

# 1. Snapshot inputs ------------------------------------------------------
# Reads only the euro-metadata-raw tab (public, no credentials needed), keeps
# the whitelist, and flags the models in the fitted data. Frozen to
# data/llm-classification/inputs.csv so later steps never read the live sheet.
snapshot_llm_inputs <- function(overwrite = FALSE) {
  file <- file.path(llm_data_dir, "inputs.csv")
  if (file.exists(file) && !overwrite) {
    message("inputs.csv exists; pass overwrite = TRUE to re-snapshot")
    return(invisible(read_csv(file, show_col_types = FALSE)))
  }
  googlesheets4::gs4_deauth()
  raw <- googlesheets4::read_sheet(llm_sheet_url, sheet = "euro-metadata-raw",
                                   col_types = "c")
  stopifnot(all(llm_payload_fields %in% names(raw)),
            !anyDuplicated(raw$model_abbr))

  analysed <- unique(as.character(
    readRDS(here("output", "log", "results.rds"))$data$Model))
  stopifnot(length(analysed) == 48, all(analysed %in% raw$model_abbr))

  inputs <- raw |>
    select(all_of(llm_payload_fields)) |>
    mutate(analysed = model_abbr %in% analysed) |>
    arrange(model_abbr)
  dir.create(llm_data_dir, recursive = TRUE, showWarnings = FALSE)
  write_csv(inputs, file, na = "")
  invisible(inputs)
}

# 2. Fetch linked sources -------------------------------------------------
llm_user_agent <- "eval-by-method research script (R httr2)"

word_count <- function(x) str_count(x, "\\S+")

clean_text <- function(x) {
  x |>
    str_replace_all("[ \t\u00a0]+", " ") |>
    str_replace_all("\n\\s*\n(\\s*\n)+", "\n\n") |>
    str_trim()
}

truncate_words <- function(x, n = source_words_max) {
  words <- str_split_1(x, "(?<=\\S)(?=\\s)")
  if (length(words) <= n) return(x)
  paste(words[seq_len(n)], collapse = "")
}

# One GET with a generic user agent, polite pause and retry. Returns the
# response or a list(error = message).
polite_get <- function(url, accept = NULL) {
  Sys.sleep(1)
  req <- request(url) |>
    req_user_agent(llm_user_agent) |>
    req_timeout(45) |>
    req_retry(max_tries = 4, retry_on_failure = TRUE,
              is_transient = \(resp) resp_status(resp) %in%
                c(429, 500, 502, 503, 504),
              backoff = \(i) 5 * i) |>
    req_error(is_error = \(resp) FALSE)
  if (!is.null(accept)) req <- req_headers(req, Accept = accept)
  tryCatch(req_perform(req),
           error = \(e) list(error = conditionMessage(e)))
}

resp_ok <- function(resp) {
  !is.null(resp) && inherits(resp, "httr2_response") &&
    resp_status(resp) < 400
}

resp_note <- function(resp) {
  if (inherits(resp, "httr2_response")) paste("HTTP", resp_status(resp))
  else resp$error
}

# HTML or PDF response body to text
resp_to_text <- function(resp) {
  type <- resp_content_type(resp)
  if (grepl("pdf", type)) {
    tmp <- tempfile(fileext = ".pdf")
    on.exit(unlink(tmp))
    writeBin(resp_body_raw(resp), tmp)
    return(clean_text(paste(pdftools::pdf_text(tmp), collapse = "\n")))
  }
  if (grepl("html|xml", type)) {
    page <- rvest::read_html(resp_body_raw(resp))
    xml2::xml_remove(rvest::html_elements(
      page, "script, style, noscript, nav, footer, svg, form"))
    body <- rvest::html_element(page, "body")
    if (inherits(body, "xml_missing")) body <- page
    return(clean_text(rvest::html_text2(body)))
  }
  if (grepl("text|markdown|json", type)) {
    return(clean_text(resp_body_string(resp)))
  }
  NA_character_
}

result <- function(text = NA_character_, via = NA_character_,
                   fetched_url = NA_character_, wayback = NA_character_,
                   note = NA_character_) {
  list(text = text, via = via, fetched_url = fetched_url,
       wayback = wayback, note = note)
}

# Wayback snapshot nearest the rating period. The availability API sometimes
# answers "no snapshot" when one exists, so ask it up to three times, then
# fall back to the CDX index.
wayback_snapshot <- function(url) {
  for (i in 1:3) {
    avail <- polite_get(paste0(
      "https://archive.org/wayback/available?url=", URLencode(url, TRUE),
      "&timestamp=", wayback_timestamp))
    snap <- if (resp_ok(avail)) {
      tryCatch(resp_body_json(avail)$archived_snapshots$closest,
               error = \(e) NULL)
    }
    if (!is.null(snap)) return(snap)
  }
  cdx <- polite_get(paste0(
    "https://web.archive.org/cdx/search/cdx?url=", URLencode(url, TRUE),
    "&closest=", wayback_timestamp, "&sort=closest&limit=1",
    "&filter=statuscode:200&output=json"))
  rows <- if (resp_ok(cdx)) tryCatch(resp_body_json(cdx), error = \(e) NULL)
  if (length(rows) < 2) return(NULL)
  row <- set_names(rows[[2]], unlist(rows[[1]]))
  list(available = TRUE, status = row$statuscode, timestamp = row$timestamp,
       url = paste0("http://web.archive.org/web/", row$timestamp, "/",
                    row$original))
}

# Web page: Wayback snapshot nearest the rating period first, so the text is
# what the raters could have seen; the live page if there is no snapshot.
fetch_web <- function(url) {
  snap <- wayback_snapshot(url)
  notes <- character()
  if (!is.null(snap) && isTRUE(snap$available) &&
      grepl("^2", snap$status %||% "2")) {
    snap_url <- sub("(/web/[0-9]+)/", "\\1id_/", snap$url)
    resp <- polite_get(snap_url)
    if (resp_ok(resp)) {
      text <- tryCatch(resp_to_text(resp), error = \(e) NA_character_)
      if (!is.na(text) && word_count(text) >= source_words_usable) {
        return(result(text, "wayback", snap_url, snap$timestamp))
      }
      notes <- c(notes, paste0("wayback ", snap$timestamp, ": ",
                               word_count(text %|NA|% ""), " words"))
    } else {
      notes <- c(notes, paste("wayback", resp_note(resp)))
    }
  } else {
    notes <- c(notes, "no wayback snapshot")
  }
  resp <- polite_get(url)
  if (!resp_ok(resp)) {
    return(result(note = paste(c(notes, paste("live", resp_note(resp))),
                               collapse = "; ")))
  }
  text <- tryCatch(resp_to_text(resp), error = \(e) NA_character_)
  result(text, "live", url, note = paste(notes, collapse = "; "))
}

`%|NA|%` <- function(x, y) if (is.na(x)) y else x

# GitHub repository: README via the API (raw)
fetch_github <- function(url) {
  parts <- str_match(url, "github\\.com/([^/]+)/([^/#?]+)")
  repo <- sub("\\.git$", "", parts[, 3])
  # raw.githubusercontent.com has no API rate limit
  for (branch in c("main", "master")) {
    for (file in c("README.md", "readme.md", "README.Rmd", "README.rst",
                   "README")) {
      raw <- paste0("https://raw.githubusercontent.com/", parts[, 2], "/",
                    repo, "/", branch, "/", file)
      resp <- polite_get(raw)
      if (resp_ok(resp)) {
        return(result(clean_text(resp_body_string(resp)), "github readme",
                      raw))
      }
    }
  }
  out <- fetch_web(url)
  out$note <- paste0("no github readme; ", out$note)
  out
}

# GitLab-style repository: README from the raw path
fetch_gitlab <- function(url) {
  base <- sub("/$", "", url)
  for (branch in c("master", "main")) {
    raw <- paste0(base, "/-/raw/", branch, "/README.md")
    resp <- polite_get(raw)
    if (resp_ok(resp) && !grepl("html", resp_content_type(resp))) {
      return(result(clean_text(resp_body_string(resp)), "gitlab readme", raw))
    }
  }
  fetch_web(url)
}

# DOI: Europe PMC (abstract, plus full text where open access), then
# Crossref or DataCite for the abstract
fetch_doi <- function(doi) {
  resp <- polite_get(paste0(
    "https://www.ebi.ac.uk/europepmc/webservices/rest/search?query=DOI:%22",
    URLencode(doi, TRUE), "%22&resultType=core&format=json"))
  hit <- if (resp_ok(resp)) {
    tryCatch(resp_body_json(resp)$resultList$result[[1]], error = \(e) NULL)
  }
  if (!is.null(hit)) {
    abstract <- clean_text(rvest::html_text2(rvest::read_html(
      paste0("<p>", hit$abstractText %||% "", "</p>"))))
    text <- paste0("Title: ", hit$title, "\n\nAbstract: ", abstract)
    via <- "europepmc abstract"
    id <- hit$pmcid %||% if (identical(hit$source, "PPR")) hit$id
    if (!is.null(id)) {
      ft <- polite_get(paste0(
        "https://www.ebi.ac.uk/europepmc/webservices/rest/", id,
        "/fullTextXML"))
      if (resp_ok(ft)) {
        xml <- xml2::read_xml(resp_body_raw(ft))
        paras <- xml2::xml_text(xml2::xml_find_all(xml, "//body//p"))
        if (length(paras)) {
          text <- paste0(text, "\n\nFull text:\n\n",
                         clean_text(paste(paras, collapse = "\n\n")))
          via <- "europepmc full text"
        }
      }
    }
    return(result(text, via, paste0("https://doi.org/", doi)))
  }
  for (api in c("https://api.crossref.org/works/",
                "https://api.datacite.org/dois/")) {
    resp <- polite_get(paste0(api, doi))
    if (!resp_ok(resp)) next
    js <- tryCatch(resp_body_json(resp), error = \(e) NULL)
    if (grepl("crossref", api)) {
      title <- js$message$title[[1]] %||% ""
      abstract <- js$message$abstract %||% ""
    } else {
      title <- js$data$attributes$titles[[1]]$title %||% ""
      abstract <- paste(map_chr(js$data$attributes$descriptions,
                                \(d) d$description %||% ""),
                        collapse = "\n\n")
    }
    abstract <- clean_text(rvest::html_text2(rvest::read_html(
      paste0("<p>", abstract, "</p>"))))
    if (nzchar(abstract)) {
      return(result(paste0("Title: ", title, "\n\nAbstract: ", abstract),
                    sub("https://api\\.([a-z]+).*", "\\1 abstract", api),
                    paste0("https://doi.org/", doi)))
    }
  }
  out <- fetch_web(paste0("https://doi.org/", doi))
  out$note <- paste0("no abstract from europepmc, crossref or datacite; ",
                     out$note)
  out
}

# arXiv: abstract from the API, full text from the PDF
fetch_arxiv <- function(id) {
  resp <- polite_get(paste0("https://export.arxiv.org/api/query?id_list=", id))
  if (!resp_ok(resp)) return(result(note = paste("arxiv", resp_note(resp))))
  xml <- xml2::xml_ns_strip(xml2::read_xml(resp_body_raw(resp)))
  title <- clean_text(xml2::xml_text(xml2::xml_find_first(xml, "//entry/title")))
  abstract <- clean_text(xml2::xml_text(
    xml2::xml_find_first(xml, "//entry/summary")))
  text <- paste0("Title: ", title, "\n\nAbstract: ", abstract)
  via <- "arxiv abstract"
  pdf <- polite_get(paste0("https://arxiv.org/pdf/", id))
  if (resp_ok(pdf) && grepl("pdf", resp_content_type(pdf))) {
    full <- tryCatch(resp_to_text(pdf), error = \(e) NA_character_)
    if (!is.na(full)) {
      text <- paste0(text, "\n\nFull text:\n\n", full)
      via <- "arxiv full text"
    }
  }
  result(text, via, paste0("https://arxiv.org/abs/", id))
}

# Route one URL to its fetcher
fetch_url <- function(url) {
  doi <- str_extract(url, "10\\.\\d{4,9}/[^\\s?#]+")
  if (grepl("(medrxiv|biorxiv)\\.org", url)) {
    doi <- sub("v\\d+(\\.full.*)?$", "", doi)
  }
  arxiv <- str_match(url, "arxiv\\.org/(abs|pdf)/([0-9.]+)")[, 3]
  if (!is.na(arxiv)) return(c(kind = "arxiv", fetch_arxiv(arxiv)))
  if (grepl("doi\\.org/|(medrxiv|biorxiv)\\.org", url) && !is.na(doi)) {
    return(c(kind = "doi", fetch_doi(doi)))
  }
  if (grepl("^https?://(www\\.)?github\\.com/[^/]+/[^/]+", url)) {
    return(c(kind = "github", fetch_github(url)))
  }
  if (grepl("gitlab|//git\\.", url)) {
    return(c(kind = "gitlab", fetch_gitlab(url)))
  }
  c(kind = "web", fetch_web(url))
}

# URLs per model from website_url, repo_url and citation (citations are often
# several URLs separated by spaces or commas; free-text citations stay in the
# metadata and are not fetched)
model_urls <- function(inputs) {
  inputs |>
    select(model_abbr, website_url, repo_url, citation) |>
    tidyr::pivot_longer(-model_abbr, names_to = "field", values_to = "url") |>
    filter(!is.na(url)) |>
    mutate(url = str_split(url, "[\\s,;]+")) |>
    tidyr::unnest(url) |>
    mutate(url = str_remove(url, ";jsessionid=[^?#]*")) |>
    filter(grepl("^https?://", url)) |>
    mutate(key = str_remove(str_remove(url, "^https?://(www\\.)?"), "/$")) |>
    distinct(model_abbr, key, .keep_all = TRUE) |>
    select(-key)
}

# Fetch every linked source, write sources/<model_abbr>.md and
# sources-log.csv. Each URL is fetched once even when models share it, and
# each fetch is cached in fetch-cache.rds. A re-run reuses the cache and
# fetches only URLs not yet cached or with no text (refetch = "missing");
# refetch = "all" starts again.
fetch_sources <- function(inputs = read_csv(file.path(llm_data_dir,
                                                       "inputs.csv"),
                                             show_col_types = FALSE,
                                             col_types = cols(.default = "c")),
                          refetch = c("missing", "all")) {
  refetch <- match.arg(refetch)
  log_file <- file.path(llm_data_dir, "sources-log.csv")
  cache_file <- file.path(llm_data_dir, "fetch-cache.rds")
  src_dir <- file.path(llm_data_dir, "sources")
  dir.create(src_dir, recursive = TRUE, showWarnings = FALSE)
  urls <- model_urls(inputs)

  fetched <- if (file.exists(cache_file) && refetch == "missing") {
    readRDS(cache_file)
  } else list()
  todo <- unique(urls$url)
  todo <- todo[map_lgl(todo, \(u) is.null(fetched[[u]]) ||
                         is.na(fetched[[u]]$text) ||
                         !nzchar(fetched[[u]]$text))]
  for (u in todo) {
    message("Fetching ", u)
    fetched[[u]] <- c(
      tryCatch(fetch_url(u),
               error = \(e) c(kind = NA, result(note = conditionMessage(e)))),
      retrieved = as.character(Sys.Date()))
    saveRDS(fetched, cache_file)
  }

  log <- urls |>
    mutate(
      kind = map_chr(url, \(u) fetched[[u]]$kind %||% NA_character_),
      via = map_chr(url, \(u) fetched[[u]]$via),
      fetched_url = map_chr(url, \(u) fetched[[u]]$fetched_url),
      wayback_timestamp = map_chr(url, \(u) fetched[[u]]$wayback),
      words_raw = map_int(url, \(u) {
        t <- fetched[[u]]$text
        if (is.na(t)) 0L else as.integer(word_count(t))
      }),
      truncated = words_raw > source_words_max,
      words_kept = pmin(words_raw, source_words_max),
      usable = words_raw >= source_words_usable,
      note = map_chr(url, \(u) {
        n <- fetched[[u]]$note
        if (is.na(n) || !nzchar(n)) NA_character_ else n
      }),
      retrieved = map_chr(url, \(u) fetched[[u]]$retrieved)
    )

  walk(inputs$model_abbr, \(m) {
    rows <- filter(log, model_abbr == m, usable)
    body <- if (nrow(rows) == 0) {
      "(none retrieved)"
    } else {
      pmap_chr(list(seq_len(nrow(rows)), rows$url), \(i, u) {
        r <- rows[i, ]
        via <- if (identical(r$via, "wayback")) {
          paste0("Wayback Machine snapshot ", r$wayback_timestamp)
        } else r$via
        paste0(
          "## Source ", i, ": ", u, "\n\n",
          "- Field: ", r$field, "\n",
          "- Retrieved: ", r$retrieved, " (", via, ")\n",
          "- Words: ", r$words_kept,
          if (r$truncated) paste0(" (truncated from ", r$words_raw, ")"),
          "\n\n",
          truncate_words(fetched[[u]]$text)
        )
      }) |>
        paste(collapse = "\n\n")
    }
    writeLines(body, file.path(src_dir, paste0(m, ".md")))
  })

  write_csv(log, log_file, na = "")
  invisible(log)
}

# 3. Classify: handoff for Claude Code on a clean laptop -----------------
# Calls run through `claude -p` (Claude Pro) on a separate laptop with no
# hooks, plugins, CLAUDE.md or MCP servers. This machine writes a
# self-contained handoff/ folder; only that folder is copied across, never
# the repo or data. raw/ comes back to output/sensitivity/llm-classification/;
# bundle_llm_raw() then packs it into raw.jsonl.
# run.sh keeps an output only if it has "is_error":false and a
# structured_output field. Read the classification from structured_output,
# not result: result holds the model's free text.
llm_model_id <- "claude-sonnet-5-5"
llm_effort <- "high"
llm_runs <- 3
llm_pilot_models <- c("UMass-MechBayes", "MUNI-ARIMA", "Imperial-DeCa",
                      "KITmetricslab-bivar_branching",
                      "UpgUmibUsi-MultiBayes", "epiforecasts-EpiExpert")

llm_prompt_file <- here("R", "sensitivity", "llm-classify-prompt.md")
llm_categories <- c("Agent-based", "Mechanistic", "Semi-mechanistic",
                    "Statistical", "Judgement", "Ensemble",
                    "Insufficient information")
llm_features <- c("individual_agents", "compartmental_states",
                  "explicit_transmission_process",
                  "renewal_equation_or_reproduction_number",
                  "delay_or_generation_interval",
                  "time_series_or_regression_only", "machine_learning",
                  "human_judgement", "combines_other_models")

llm_system_prompt <- function() {
  paste(readLines(llm_prompt_file), collapse = "\n")
}

sha256 <- function(x) digest::digest(x, "sha256", serialize = FALSE)

# JSON Schema for the structured output
llm_schema <- function() {
  enum <- function(values) list(type = "string", enum = values)
  list(
    type = "object",
    properties = list(
      model_abbr = list(type = "string"),
      features = list(
        type = "object",
        properties = set_names(
          map(llm_features, \(f) enum(c("yes", "no", "unclear"))),
          llm_features),
        required = llm_features,
        additionalProperties = FALSE),
      classification = enum(llm_categories),
      second_choice = enum(c(llm_categories, "None")),
      confidence = enum(c("low", "medium", "high")),
      evidence_quotes = list(type = "array", items = list(type = "string")),
      rationale = list(type = "string"),
      information_sufficient = list(type = "boolean"),
      used_outside_knowledge = list(type = "boolean")),
    required = c("model_abbr", "features", "classification",
                 "second_choice", "confidence", "evidence_quotes",
                 "rationale", "information_sufficient",
                 "used_outside_knowledge"),
    additionalProperties = FALSE)
}

# Blinding check, run on every payload before it is written. The payload must
# hold exactly the whitelisted metadata columns, and its text must not
# mention this study.
assert_payload_blinded <- function(meta, message_text) {
  stopifnot(
    "payload has a field outside the whitelist" =
      all(names(meta) %in% llm_payload_fields),
    "payload is missing a whitelisted field" =
      all(llm_payload_fields %in% names(meta)),
    "payload has a forbidden field" =
      !any(names(meta) %in% llm_forbidden_fields),
    "payload mentions this study" =
      !grepl("25325611|eval-by-method|model-classification",
             message_text, ignore.case = TRUE)
  )
  invisible(TRUE)
}

read_llm_inputs <- function() {
  read_csv(file.path(llm_data_dir, "inputs.csv"),
           col_types = cols(.default = "c"))
}

# User message for one model, from the whitelist and its cached sources
build_payload <- function(model, inputs = read_llm_inputs()) {
  meta <- inputs |>
    filter(model_abbr == model) |>
    select(all_of(llm_payload_fields))
  stopifnot(nrow(meta) == 1)
  meta <- map(as.list(meta), \(x) if (is.na(x)) "" else x)
  sources <- paste(readLines(file.path(llm_data_dir, "sources",
                                       paste0(model, ".md"))),
                   collapse = "\n")
  text <- paste0(
    "<model_metadata>\n",
    paste0(names(meta), ": ", unlist(meta), collapse = "\n"),
    "\n</model_metadata>\n<linked_sources>\n", sources,
    "\n</linked_sources>")
  assert_payload_blinded(meta, text)
  list(fields = names(meta), text = text)
}

# The prompt's fictional example as a user message, for the schema check
llm_example_payload <- function() {
  paste0(
    "<model_metadata>\n",
    "model_abbr: ExampleUni-RtGrowth\n",
    "methods: Forecasts from a renewal equation fitted to reported cases.\n",
    "methods_long: We estimate the time-varying reproduction number with a ",
    "Bayesian renewal model, using a gamma-distributed generation interval ",
    "and a log-normal reporting delay. Rt follows a Gaussian process; ",
    "forecasts project Rt forward and convolve with the delay to give ",
    "reported cases.\n",
    "</model_metadata>\n<linked_sources>(none retrieved)</linked_sources>")
}

# Write output/sensitivity/llm-classification/handoff/: one blinded payload
# per model, the system prompt, the JSON Schema, run.sh and a manifest of
# hashes. Overwrites the folder's contents except raw/.
export_payloads <- function(inputs = read_llm_inputs()) {
  dir <- file.path(llm_output_dir, "handoff")
  dir.create(file.path(dir, "payloads"), recursive = TRUE,
             showWarnings = FALSE)
  unlink(list.files(file.path(dir, "payloads"), full.names = TRUE))

  payloads <- map(set_names(inputs$model_abbr), build_payload,
                  inputs = inputs)
  iwalk(payloads, \(p, m) {
    writeLines(p$text, file.path(dir, "payloads", paste0(m, ".txt")),
               useBytes = TRUE)
  })
  writeLines(llm_example_payload(), file.path(dir, "example.txt"))

  prompt <- llm_system_prompt()
  writeLines(prompt, file.path(dir, "system-prompt.md"))
  jsonlite::write_json(llm_schema(), file.path(dir, "schema.json"),
                       auto_unbox = TRUE, pretty = TRUE)
  file.copy(here("R", "sensitivity", "llm-run.sh"),
            file.path(dir, "run.sh"), overwrite = TRUE)
  Sys.chmod(file.path(dir, "run.sh"), "755")

  manifest <- tibble(
    model_abbr = names(payloads),
    analysed = inputs$analysed[match(names(payloads), inputs$model_abbr)],
    payload_file = paste0("payloads/", names(payloads), ".txt"),
    payload_sha256 = map_chr(payloads, \(p) sha256(p$text)),
    payload_chars = map_int(payloads, \(p) nchar(p$text)),
    prompt_sha256 = sha256(prompt),
    schema_sha256 = sha256(paste(readLines(file.path(dir, "schema.json")),
                                 collapse = "\n")),
    run_sh_sha256 = sha256(paste(readLines(file.path(dir, "run.sh")),
                                 collapse = "\n")),
    llm_model = llm_model_id,
    effort = llm_effort,
    runs = llm_runs,
    exported = as.character(Sys.Date()))
  write_csv(manifest, file.path(dir, "manifest.csv"))
  invisible(manifest)
}

# 4. Read and validate outputs --------------------------------------------
# Each raw/<model>_run<k>.json is the claude -p result object. The
# classification is in structured_output (result holds the same JSON as
# free text and is ignored). bundle_llm_raw() packs raw/ into one raw.jsonl,
# the copy kept in the repo; raw/ itself is gitignored.

llm_raw_bundle <- file.path(llm_output_dir, "raw.jsonl")

# One line per run: {"file": "<model>_run<k>.json", "result": <object>}.
# Each object is minified from the file's own text, not re-serialised, so
# parsing a line gives exactly what parsing the file gave.
bundle_llm_raw <- function() {
  files <- list.files(file.path(llm_output_dir, "raw"), "_run\\d+\\.json$",
                      full.names = TRUE)
  stopifnot(length(files) > 0)
  lines <- map_chr(files, \(f) {
    txt <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"),
                 collapse = "\n")
    paste0('{"file":', jsonlite::toJSON(basename(f), auto_unbox = TRUE),
           ',"result":', jsonlite::minify(txt), "}")
  })
  writeLines(lines, llm_raw_bundle, useBytes = TRUE)
  # Round trip: every line parses back to its file
  back <- read_llm_raw(bundle = TRUE)
  stopifnot(identical(names(back), basename(files)),
            all(map2_lgl(back, files, \(b, f) identical(
              b, jsonlite::fromJSON(f, simplifyVector = FALSE)))))
  invisible(llm_raw_bundle)
}

# Named list of claude -p result objects, names "<model>_run<k>.json".
# From raw.jsonl if present (or bundle = TRUE), else from raw/.
read_llm_raw <- function(bundle = file.exists(llm_raw_bundle)) {
  if (bundle) {
    lines <- readLines(llm_raw_bundle, warn = FALSE, encoding = "UTF-8")
    rows <- map(lines, jsonlite::fromJSON, simplifyVector = FALSE)
    set_names(map(rows, "result"), map_chr(rows, "file"))
  } else {
    files <- list.files(file.path(llm_output_dir, "raw"), "_run\\d+\\.json$",
                        full.names = TRUE)
    set_names(map(files, jsonlite::fromJSON, simplifyVector = FALSE),
              basename(files))
  }
}

# Quote check. Strict: the quote is a substring of the payload after
# collapsing whitespace (the planned check). Lenient: also ignores case,
# markdown characters, curly quotes and dashes, and words hyphenated across
# a line break (PDF text), and treats an ellipsis as a gap, so a miss that is
# formatting only can be told from a paraphrase.
normalise_ws <- function(x) str_squish(x)
normalise_lenient <- function(x) {
  x |>
    str_replace_all("(?<=\\w)-[ \t]*\n\\s*(?=\\w)", "") |>
    str_replace_all("[‘’‚′]", "'") |>
    str_replace_all("[“”„″]", "\"") |>
    str_replace_all("[‐-―−]", "-") |>
    str_replace_all("[*_`#>|\\[\\]\\\\]", " ") |>
    str_to_lower() |>
    str_squish()
}
quote_status <- function(quote, payload) {
  if (str_detect(normalise_ws(payload),
                 fixed(normalise_ws(quote)))) return("found")
  parts <- str_split_1(quote, "\\.\\.\\.|…") |>
    normalise_lenient() |>
    discard(\(p) nchar(p) == 0)
  lenient <- normalise_lenient(payload)
  if (length(parts) && all(map_lgl(parts, \(p) str_detect(lenient, fixed(p))))) {
    return("formatting only")
  }
  "not found"
}

# Check one structured output against the schema
validate_output <- function(so) {
  problems <- character()
  req <- llm_schema()$required
  miss <- setdiff(req, names(so))
  if (length(miss)) problems <- c(problems, paste("missing:", toString(miss)))
  extra <- setdiff(names(so), req)
  if (length(extra)) problems <- c(problems, paste("extra:", toString(extra)))
  if (!isTRUE(so$classification %in% llm_categories)) {
    problems <- c(problems, "classification not in enum")
  }
  if (!isTRUE(so$second_choice %in% c(llm_categories, "None"))) {
    problems <- c(problems, "second_choice not in enum")
  }
  if (!isTRUE(so$confidence %in% c("low", "medium", "high"))) {
    problems <- c(problems, "confidence not in enum")
  }
  feats <- so$features
  if (!setequal(names(feats), llm_features) ||
      !all(unlist(feats) %in% c("yes", "no", "unclear"))) {
    problems <- c(problems, "features invalid")
  }
  for (b in c("information_sufficient", "used_outside_knowledge")) {
    if (!is.logical(so[[b]]) || length(so[[b]]) != 1) {
      problems <- c(problems, paste(b, "not boolean"))
    }
  }
  if (!is.character(so$rationale %||% NULL)) {
    problems <- c(problems, "rationale not a string")
  }
  if (length(problems)) paste(problems, collapse = "; ") else NA_character_
}

# Modal label across runs; "unstable" when no label has more than one run
# and there is more than one run
modal_label <- function(labels) {
  counts <- sort(table(labels), decreasing = TRUE)
  if (length(labels) > 1 && max(counts) == 1) return("unstable")
  names(counts)[1]
}

# Parse the raw outputs (read_llm_raw()). Returns one row per model x run
# with list-columns for quotes and features, and writes llm-runs.csv and
# llm-classification.csv.
read_llm_outputs <- function(write = TRUE) {
  handoff <- file.path(llm_output_dir, "handoff")
  manifest <- read_csv(file.path(handoff, "manifest.csv"),
                       show_col_types = FALSE)
  raw <- read_llm_raw()
  payloads <- map_chr(set_names(manifest$model_abbr), \(m) {
    paste(readLines(file.path(handoff, "payloads", paste0(m, ".txt")),
                    warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  })
  # Payloads on disk are the ones in the manifest
  stopifnot(identical(unname(map_chr(payloads, sha256)),
                      manifest$payload_sha256))

  runs <- imap(raw, \(js, f) {
    so <- js$structured_output
    model <- str_remove(f, "_run\\d+\\.json$")
    quotes <- unlist(so$evidence_quotes) %||% character()
    status <- map_chr(quotes, quote_status, payload = payloads[[model]])
    tibble(
      model_abbr = model,
      run = as.integer(str_match(f, "_run(\\d+)\\.json$")[, 2]),
      llm_model = paste(names(js$modelUsage), collapse = ";"),
      is_error = js$is_error,
      duration_ms = js$duration_ms,
      input_tokens = js$usage$input_tokens +
        js$usage$cache_creation_input_tokens +
        js$usage$cache_read_input_tokens,
      output_tokens = js$usage$output_tokens,
      thinking_tokens = js$usage$output_tokens_details$thinking_tokens %||%
        NA_integer_,
      abbr_matches = identical(so$model_abbr, model),
      schema_problems = validate_output(so),
      classification = so$classification,
      second_choice = so$second_choice,
      confidence = so$confidence,
      information_sufficient = so$information_sufficient,
      used_outside_knowledge = so$used_outside_knowledge,
      rationale = so$rationale,
      features = list(unlist(so$features)[llm_features]),
      quotes = list(quotes),
      quote_status = list(status),
      n_quotes = length(status),
      quotes_found = sum(status == "found"),
      quotes_formatting_only = sum(status == "formatting only")
    )
  }) |>
    list_rbind() |>
    arrange(model_abbr, run)
  stopifnot(all(runs$model_abbr %in% manifest$model_abbr))

  models <- manifest |>
    select(model_abbr, analysed, runs_planned = runs) |>
    left_join(
      runs |>
        group_by(model_abbr) |>
        summarise(
          runs_done = n(),
          llm_label = modal_label(classification),
          runs_agreeing = if (llm_label[1] == "unstable") 1L else
            sum(classification == llm_label[1]),
          labels = paste(classification, collapse = " / "),
          confidence = paste(confidence, collapse = " / "),
          quote_hit_rate = sum(quotes_found) / sum(n_quotes),
          flag_missing_quote = any(quotes_found < n_quotes),
          flag_outside_knowledge = any(used_outside_knowledge),
          flag_insufficient = any(!information_sufficient |
                                    classification ==
                                      "Insufficient information"),
          flag_schema = any(!is.na(schema_problems) | !abbr_matches),
          .groups = "drop"),
      by = "model_abbr") |>
    mutate(runs_done = coalesce(runs_done, 0L),
           flag_missing_runs = runs_done < runs_planned)

  if (write) {
    runs |>
      mutate(
        features = map_chr(features, \(f) {
          paste(names(f), f, sep = "=", collapse = ";")
        }),
        quotes = map_chr(quotes, \(q) jsonlite::toJSON(q)),
        quote_status = map_chr(quote_status, \(q) jsonlite::toJSON(q))) |>
      write_csv(file.path(llm_output_dir, "llm-runs.csv"), na = "")
    write_csv(models, file.path(llm_output_dir, "llm-classification.csv"),
              na = "")
  }
  list(runs = runs, models = models, payloads = payloads)
}
