# Blinded LLM review of model structure classifications -------------------
# The costly steps only: snapshot inputs, fetch linked sources, classify with
# Gemini, validate. Sourcing defines functions and runs nothing. The comparison
# with the human raters is in R/sensitivity/check-classification-llm.qmd.
#
# Blinding: only the columns in `llm_payload_fields` may reach the LLM. Rater
# tabs, the model-classification tab and data/model-classification.csv are
# never read here. assert_payload_blinded() runs before every API call.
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
llm_forbidden_fields <- c("KS", "RB", "SF", "JM", "model", "classification",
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
