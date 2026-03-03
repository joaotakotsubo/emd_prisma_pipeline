###############################################################################
# scripts/04_enrich_missing_abstracts.R
# Fill missing ABSTRACT deterministically using PMID (PubMed) and DOI (Crossref)
#
# Input:
#   data/decisions/10_title_abstract_screening.csv
#
# Output:
#   data/decisions/10_title_abstract_screening_enriched.csv
#   out/audit/abstract_enrichment_manifest.csv
#   out/cache/abstract_cache.csv
#   (optional) data/decisions/10_title_abstract_screening_enriched.xlsx with dropdown in REV_2
###############################################################################

options(stringsAsFactors = FALSE)
options(warn = 1)
options(error = NULL)

cat("== STEP 4 (enrich missing abstracts) ==\n")
if (!file.exists("emd.Rproj")) stop("Abra o projeto e rode no root. getwd() = ", getwd())

# ---- packages ----
req <- c("readr","dplyr","stringr","digest","xml2")
miss <- req[!vapply(req, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) install.packages(miss, dependencies = TRUE)

# For web fetching:
# PubMed via rentrez; Crossref via rcrossref
if (!requireNamespace("rentrez", quietly = TRUE)) install.packages("rentrez")
if (!requireNamespace("rcrossref", quietly = TRUE)) install.packages("rcrossref")

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(digest); library(xml2)
  library(rentrez); library(rcrossref)
})

dir.create("out/audit", recursive = TRUE, showWarnings = FALSE)
dir.create("out/cache", recursive = TRUE, showWarnings = FALSE)

in_path  <- "data/decisions/10_title_abstract_screening.csv"
out_path <- "data/decisions/10_title_abstract_screening_enriched.csv"
cache_path <- "out/cache/abstract_cache.csv"
audit_path <- "out/audit/abstract_enrichment_manifest.csv"

if (!file.exists(in_path)) stop("Missing: ", in_path)

# ---- helpers ----
is_blank <- function(x) is.na(x) || trimws(as.character(x)) == ""

sha256_file <- function(path) digest(path, algo = "sha256", file = TRUE)

strip_markup <- function(x) {
  if (is.na(x) || x == "") return(NA_character_)
  # Crossref sometimes returns JATS/HTML fragments
  out <- tryCatch(xml2::xml_text(xml2::read_html(paste0("<div>", x, "</div>"))), error = function(e) NA_character_)
  if (is.na(out)) return(NA_character_)
  out <- str_squish(out)
  if (out == "") NA_character_ else out
}

fetch_pubmed_abstract <- function(pmid) {
  pmid <- as.character(as.integer(pmid))
  if (is.na(pmid) || pmid == "NA") return(NA_character_)
  
  # polite rate limit
  Sys.sleep(0.34)
  
  xml <- tryCatch(
    rentrez::entrez_fetch(db="pubmed", id=pmid, rettype="xml", parsed=TRUE),
    error = function(e) NULL
  )
  if (is.null(xml)) return(NA_character_)
  
  nodes <- xml2::xml_find_all(xml, ".//Abstract/AbstractText")
  if (length(nodes) == 0) return(NA_character_)
  
  parts <- vapply(nodes, function(n) {
    lbl <- xml2::xml_attr(n, "Label")
    txt <- str_squish(xml2::xml_text(n))
    if (!is.na(lbl) && lbl != "") paste0(lbl, ": ", txt) else txt
  }, character(1))
  
  out <- str_squish(paste(parts, collapse = " "))
  if (out == "") NA_character_ else out
}

fetch_crossref_abstract <- function(doi) {
  doi <- tolower(trimws(as.character(doi)))
  if (is.na(doi) || doi == "") return(NA_character_)
  
  Sys.sleep(0.34)
  
  res <- tryCatch(
    rcrossref::cr_works(dois = doi),
    error = function(e) NULL
  )
  if (is.null(res) || is.null(res$data) || !"abstract" %in% names(res$data)) return(NA_character_)
  strip_markup(res$data$abstract[[1]])
}

# ---- load data ----
df <- readr::read_csv(in_path, show_col_types = FALSE)

# expected columns
for (cc in c("ABSTRACT","DOI","pmid","REV_2")) if (!cc %in% names(df)) df[[cc]] <- NA

# load/create cache
if (file.exists(cache_path)) {
  cache <- readr::read_csv(cache_path, show_col_types = FALSE)
} else {
  cache <- tibble(
    key_type = character(), key = character(),
    abstract = character(), source = character(),
    fetched_at = character()
  )
}

cache_get <- function(key_type, key) {
  hit <- cache %>% filter(.data$key_type == key_type, .data$key == key) %>% slice_tail(n=1)
  if (nrow(hit) == 0) return(NA_character_)
  hit$abstract[[1]]
}

cache_put <- function(key_type, key, abstract, source) {
  if (is.na(abstract) || abstract == "") return(invisible(NULL))
  cache <<- bind_rows(cache, tibble(
    key_type = key_type, key = key,
    abstract = abstract, source = source,
    fetched_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  ))
}

# ---- find missing abstracts ----
missing_idx <- which(vapply(df$ABSTRACT, is_blank, logical(1)))
cat("Missing ABSTRACT rows:", length(missing_idx), "\n")
if (length(missing_idx) == 0) {
  cat("Nothing to do.\n")
  quit(save = "no")
}

# add audit columns (kept separate from ABSTRACT content)
for (cc in c("ABSTRACT_FILLED","ABSTRACT_SOURCE","ABSTRACT_FETCHED_AT")) {
  if (!cc %in% names(df)) df[[cc]] <- NA
}

# ---- fill loop ----
filled_n <- 0L
for (i in missing_idx) {
  pmid <- df$pmid[[i]]
  doi  <- df$DOI[[i]]
  
  abs_out <- NA_character_
  src <- NA_character_
  
  # 1) PMID first (more reliable)
  if (!is_blank(pmid)) {
    key <- as.character(as.integer(pmid))
    abs_out <- cache_get("pmid", key)
    if (is_blank(abs_out)) {
      abs_out <- fetch_pubmed_abstract(key)
      if (!is_blank(abs_out)) cache_put("pmid", key, abs_out, "pubmed")
    }
    if (!is_blank(abs_out)) src <- "pubmed"
  }
  
  # 2) DOI fallback (Crossref)
  if (is_blank(abs_out) && !is_blank(doi)) {
    key <- tolower(trimws(as.character(doi)))
    abs_out <- cache_get("doi", key)
    if (is_blank(abs_out)) {
      abs_out <- fetch_crossref_abstract(key)
      if (!is_blank(abs_out)) cache_put("doi", key, abs_out, "crossref")
    }
    if (!is_blank(abs_out)) src <- "crossref"
  }
  
  if (!is_blank(abs_out)) {
    df$ABSTRACT[[i]] <- abs_out
    df$ABSTRACT_FILLED[[i]] <- TRUE
    df$ABSTRACT_SOURCE[[i]] <- src
    df$ABSTRACT_FETCHED_AT[[i]] <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    filled_n <- filled_n + 1L
  } else {
    df$ABSTRACT_FILLED[[i]] <- FALSE
    df$ABSTRACT_SOURCE[[i]] <- NA_character_
  }
}

# ---- write cache + outputs ----
# De-duplicate cache keeping the latest record per key_type+key
cache <- cache %>%
  arrange(key_type, key, fetched_at) %>%
  group_by(key_type, key) %>%
  slice_tail(n=1) %>%
  ungroup()

readr::write_csv(cache, cache_path)
readr::write_csv(df, out_path)

# ---- audit manifest ----
audit_row <- tibble(
  timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
  input_file = in_path,
  input_sha256 = sha256_file(in_path),
  output_file = out_path,
  output_sha256 = sha256_file(out_path),
  n_rows = nrow(df),
  abstracts_missing_before = length(missing_idx),
  abstracts_filled_now = filled_n,
  abstracts_still_missing = sum(vapply(df$ABSTRACT, is_blank, logical(1)))
)

if (!file.exists(audit_path)) {
  readr::write_csv(audit_row, audit_path)
} else {
  readr::write_csv(bind_rows(readr::read_csv(audit_path, show_col_types = FALSE), audit_row), audit_path)
}

cat("Filled abstracts:", filled_n, "\n")
cat("Still missing:", audit_row$abstracts_still_missing[[1]], "\n")
cat("Wrote:", out_path, "\n")
cat("Audit:", audit_path, "\n")
cat("Cache:", cache_path, "\n")

# ---- optional XLSX w/ dropdown for REV_2 ----
if (requireNamespace("openxlsx", quietly = TRUE)) {
  xlsx_path <- sub("\\.csv$", ".xlsx", out_path)
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "TA_screening")
  openxlsx::writeData(wb, "TA_screening", df)
  
  if ("REV_2" %in% names(df)) {
    col <- which(names(df) == "REV_2")
    openxlsx::dataValidation(
      wb, sheet = "TA_screening",
      cols = col, rows = 2:(nrow(df)+1),
      type = "list", value = '"include,exclude"', allowBlank = TRUE
    )
  }
  openxlsx::freezePane(wb, "TA_screening", firstRow = TRUE)
  openxlsx::saveWorkbook(wb, xlsx_path, overwrite = TRUE)
  cat("Wrote XLSX with dropdown:", xlsx_path, "\n")
}
