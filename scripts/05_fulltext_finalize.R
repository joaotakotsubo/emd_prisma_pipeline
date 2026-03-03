###############################################################################
# scripts/05_fulltext_finalize.R
# Step 5 — Finalize full-text decisions (XLSX preferred / CSV fallback) + audit + summaries
# PRISMA-consistent)
#
# INPUT (primary human decisions):
#   data/decisions/20_full_text_screening.xlsx  (sheet "FullText" if exists; else first sheet)
#   OR (fallback)
#   data/decisions/20_full_text_screening.csv
#
# OUTPUT (canonical for pipeline):
#   data/decisions/20_full_text_screening.csv
#
# AUDIT:
#   out/audit/05_fulltext_finalize_audit.csv
#   out/audit/05_fulltext_inconsistencies.csv            (if any, fatal)
#   out/audit/05_fulltext_unknown_labels.csv             (unknown ft_reason labels)
#   out/audit/05_fulltext_missing_decision.csv           (fatal: retrieved=yes without decision)
#   out/audit/05_fulltext_missing_reason.csv             (fatal: retrieved=yes & exclude without reason)
#
# SUMMARIES:
#   out/prisma/08_fulltext_counts.csv
#   out/prisma/08_fulltext_exclusion_reasons.csv         (EXCLUDE only; retrieved=yes)
#   out/tables/05_included_by_contribution.csv           (INCLUDE only; retrieved=yes; by ft_reason)
#
# Key policy changes vs legacy:
#   - If fulltext_retrieved = "no": ft_decision may be blank (preferred PRISMA).
#   - Still fatal if retrieved="no" & decision="include".
###############################################################################

options(stringsAsFactors = FALSE)
options(warn = 1)
options(error = NULL)

cat("== EMD PIPELINE: STEP 5 (finalize full-text) ==\n")

# --- Root check (accept any *.Rproj) ---
rproj_found <- list.files(pattern = "\\.Rproj$", ignore.case = TRUE)
if (length(rproj_found) == 0) stop("Você não está no root do projeto. getwd() = ", getwd())
cat("ROOT: ", normalizePath(getwd(), winslash = "/"), "\n", sep = "")
cat("RPROJ: ", rproj_found[1], "\n", sep = "")

dir.create("out/audit",  recursive = TRUE, showWarnings = FALSE)
dir.create("out/prisma", recursive = TRUE, showWarnings = FALSE)
dir.create("out/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("out/logs",   recursive = TRUE, showWarnings = FALSE)
dir.create("data/decisions", recursive = TRUE, showWarnings = FALSE)

# Packages
pkgs <- c("readxl","dplyr","stringr","readr","tibble","digest")
miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) install.packages(miss, dependencies = TRUE)

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(stringr)
  library(readr)
  library(tibble)
  library(digest)
})

xlsx_path <- "data/decisions/20_full_text_screening.xlsx"
csv_path  <- "data/decisions/20_full_text_screening.csv"

use_xlsx <- file.exists(xlsx_path)
use_csv  <- (!use_xlsx) && file.exists(csv_path)
if (!use_xlsx && !use_csv) stop("Missing: ", xlsx_path, " (and no CSV fallback at ", csv_path, ")")

sha256_file <- function(path) digest::digest(path, algo = "sha256", file = TRUE)

# ---------- helpers ----------
norm_space <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  x <- stringr::str_replace_all(x, "[\r\n\t]+", " ")
  stringr::str_squish(x)
}

norm_yesno <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x[x == ""] <- NA_character_
  dplyr::case_when(
    x %in% c("yes","y","sim","s","1","true","t") ~ "yes",
    x %in% c("no","n","nao","não","0","false","f") ~ "no",
    TRUE ~ NA_character_
  )
}

norm_incexc <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x[x == ""] <- NA_character_
  dplyr::case_when(
    x %in% c("include","incluir","inclui","i","sim","s","yes","y","1") ~ "include",
    x %in% c("exclude","excluir","exclui","e","nao","não","no","n","0") ~ "exclude",
    TRUE ~ NA_character_
  )
}

to_snake <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x[x == ""] <- NA_character_
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  x <- gsub("_+", "_", x)
  x
}

norm_reason <- function(x) {
  x <- to_snake(x)
  dplyr::case_when(
    x %in% c("msk_physiology","musculoskeletal_physiology","neuro_msk_physiology","neuromusculoskeletal_physiology") ~ "msk_physiology",
    x %in% c("thermal_physiology","thermoregulation","thermo_physiology","thermophysiology") ~ "thermal_physiology",
    x %in% c("pain","dor","dolor") ~ "pain",
    x %in% c("out_of_scope","fora_do_escopo","fora_de_escopo") ~ "out_of_scope",
    x %in% c("not_accessible","not_available","unavailable","no_access","sem_acesso","nao_acessivel","não_acessivel","paywall","not_retrieved") ~ "not_accessible",
    TRUE ~ x
  )
}

make_short <- function(x, n = 80L) {
  x <- norm_space(x)
  ifelse(x == "", "", substr(x, 1, n))
}
make_trunc <- function(x, n = 120L) {
  x0 <- norm_space(x)
  out <- ifelse(nchar(x0) > n, paste0(substr(x0, 1, max(1L, n-3L)), "..."), x0)
  ifelse(out == "", "", out)
}

# ---------- read full-text decisions (XLSX preferred; CSV fallback) ----------
input_mode <- if (use_xlsx) "xlsx" else "csv"
input_path <- if (use_xlsx) xlsx_path else csv_path
input_sha  <- sha256_file(input_path)
sheet_use  <- NA_character_

if (use_xlsx) {
  sheets <- readxl::excel_sheets(xlsx_path)
  sheet_use <- if ("FullText" %in% sheets) "FullText" else sheets[1]
  ft <- readxl::read_excel(xlsx_path, sheet = sheet_use, .name_repair = "minimal")
  ft <- as.data.frame(ft, stringsAsFactors = FALSE)
} else {
  ft <- readr::read_csv(csv_path, show_col_types = FALSE)
  ft <- as.data.frame(ft, stringsAsFactors = FALSE)
}

# Rename columns case-insensitively to canonical names (with synonyms)
canon_map <- list(
  study_id = c("study_id","studyid","id"),
  title = c("title"),
  year = c("year"),
  doi = c("doi"),
  pmid = c("pmid"),
  journal = c("journal"),
  authors = c("authors","author"),
  cluster_n = c("cluster_n","clustern"),
  sources = c("sources","source"),
  files = c("files","file"),
  fulltext_retrieved = c("fulltext_retrieved","full_text_retrieved","fulltextretrieved","retrieved","fulltext"),
  ft_decision = c("ft_decision","decision"),
  ft_reason = c("ft_reason","reason"),
  ft_notes = c("ft_notes","notes","note")
)

nms <- names(ft)
nms_low <- tolower(nms)

for (cn in names(canon_map)) {
  for (alt in canon_map[[cn]]) {
    idx <- which(nms_low == alt)
    if (length(idx) >= 1) {
      names(ft)[idx[1]] <- cn
      nms_low[idx[1]] <- cn
      break
    }
  }
}

# Required decision columns
need_dec <- c("study_id","fulltext_retrieved","ft_decision","ft_reason","ft_notes")
miss_dec <- setdiff(need_dec, names(ft))
if (length(miss_dec)) stop("FT input está faltando colunas de decisão: ", paste(miss_dec, collapse = ", "))

# Fill missing metadata from kept master if needed
need_meta <- c("title","year","doi","pmid","journal","authors","cluster_n","sources","files")
miss_meta <- setdiff(need_meta, names(ft))
if (length(miss_meta) > 0) {
  if (!file.exists("out/02_master_deduped.csv")) {
    stop("FT input está sem metadados (", paste(miss_meta, collapse=", "),
         ") e não há out/02_master_deduped.csv para completar.")
  }
  kept <- readr::read_csv("out/02_master_deduped.csv", show_col_types = FALSE)
  kept_cols <- intersect(c("study_id", need_meta), names(kept))
  kept2 <- kept[, kept_cols, drop=FALSE] %>% distinct(study_id, .keep_all = TRUE)
  
  ft <- ft %>% left_join(kept2, by="study_id", suffix=c("", "_kept"))
  for (cc in miss_meta) {
    kcc <- paste0(cc, "_kept")
    if (kcc %in% names(ft)) {
      ft[[cc]] <- ifelse(is.na(ft[[cc]]) | norm_space(ft[[cc]])=="", ft[[kcc]], ft[[cc]])
      ft[[kcc]] <- NULL
    }
  }
}

# Preserve raw values for audit
ft$fulltext_retrieved_raw <- ft$fulltext_retrieved
ft$ft_decision_raw        <- ft$ft_decision
ft$ft_reason_raw          <- ft$ft_reason
ft$ft_notes_raw           <- ft$ft_notes

# ---------- normalize ----------
ft$fulltext_retrieved <- norm_yesno(ft$fulltext_retrieved)
ft$ft_decision        <- norm_incexc(ft$ft_decision)
ft$ft_reason          <- norm_reason(ft$ft_reason)
ft$ft_notes           <- norm_space(ft$ft_notes)

# Policy autofills:
# - not retrieved => reason defaults to not_accessible (recommended)
ft$ft_reason <- ifelse(
  ft$fulltext_retrieved == "no" & (is.na(ft$ft_reason) | ft$ft_reason == ""),
  "not_accessible",
  ft$ft_reason
)

# - includes lacking contribution label => unspecified_contribution (non-PRISMA)
ft$ft_reason <- ifelse(
  ft$fulltext_retrieved == "yes" & ft$ft_decision == "include" & (is.na(ft$ft_reason) | ft$ft_reason == ""),
  "unspecified_contribution",
  ft$ft_reason
)

# Derived short fields (do not affect counts)
ft$ft_reason_short     <- make_short(ft$ft_reason, 80L)
ft$ft_reason_truncated <- make_trunc(ft$ft_reason, 120L)
ft$ft_notes_short      <- make_short(ft$ft_notes, 80L)
ft$ft_notes_truncated  <- make_trunc(ft$ft_notes, 120L)

# ---------- validations ----------
bad_retr <- sort(unique(ft$fulltext_retrieved[!(is.na(ft$fulltext_retrieved) | ft$fulltext_retrieved %in% c("yes","no"))]))
bad_dec  <- sort(unique(ft$ft_decision[!(is.na(ft$ft_decision) | ft$ft_decision %in% c("include","exclude"))]))
if (length(bad_retr)) stop("Valores inválidos em fulltext_retrieved: ", paste(bad_retr, collapse = ", "))
if (length(bad_dec))  stop("Valores inválidos em ft_decision: ", paste(bad_dec, collapse = ", "))

# Fatal: cannot include if not retrieved
incons_include_no <- ft %>%
  filter(fulltext_retrieved == "no" & ft_decision == "include") %>%
  select(study_id, title, fulltext_retrieved_raw, ft_decision_raw, ft_reason_raw, ft_notes_raw,
         fulltext_retrieved, ft_decision, ft_reason, ft_notes)

if (nrow(incons_include_no) > 0) {
  write_csv(incons_include_no, "out/audit/05_fulltext_inconsistencies.csv", na = "")
  stop(
    "Inconsistência: fulltext_retrieved='no' e ft_decision='include'. n=",
    nrow(incons_include_no),
    "\nVeja: out/audit/05_fulltext_inconsistencies.csv"
  )
}

# PRISMA-consistent rule:
# retrieved=no => decision may be blank (preferred), OR exclude (acceptable).
# retrieved=yes => decision MUST exist.
missing_dec_yes <- ft %>%
  filter(fulltext_retrieved == "yes" & is.na(ft_decision)) %>%
  select(study_id, title, fulltext_retrieved, ft_decision, ft_reason)

if (nrow(missing_dec_yes) > 0) {
  write_csv(missing_dec_yes, "out/audit/05_fulltext_missing_decision.csv", na = "")
  stop("Há linhas com fulltext_retrieved='yes' e ft_decision vazio. Veja out/audit/05_fulltext_missing_decision.csv")
}

# If excluded AND retrieved yes, must have a reason
missing_reason_excl <- ft %>%
  filter(fulltext_retrieved == "yes" & ft_decision == "exclude" & (is.na(ft_reason) | ft_reason == "")) %>%
  select(study_id, title, fulltext_retrieved, ft_decision, ft_reason)

if (nrow(missing_reason_excl) > 0) {
  write_csv(missing_reason_excl, "out/audit/05_fulltext_missing_reason.csv", na = "")
  stop("Há linhas excluídas (retrieved=yes) sem ft_reason. Veja out/audit/05_fulltext_missing_reason.csv")
}

# ---------- unknown labels audit (non-fatal) ----------
known_reason <- c("msk_physiology","thermal_physiology","pain","out_of_scope","not_accessible","unspecified_contribution")
unk_reason <- sort(unique(ft$ft_reason[!is.na(ft$ft_reason) & !(ft$ft_reason %in% known_reason)]))
unk <- tibble(type = rep("ft_reason", length(unk_reason)), value = unk_reason)
write_csv(unk, "out/audit/05_fulltext_unknown_labels.csv", na = "")
if (nrow(unk) > 0) {
  warning("Há rótulos fora do vocabulário esperado em ft_reason. Veja out/audit/05_fulltext_unknown_labels.csv")
}

# ---------- write canonical CSV (with backup) ----------
out_csv <- "data/decisions/20_full_text_screening.csv"
if (file.exists(out_csv)) {
  bk <- paste0("data/decisions/20_full_text_screening.BAK_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
  file.copy(out_csv, bk, overwrite = TRUE)
  cat("NOTE: backed up existing canonical CSV -> ", bk, "\n", sep = "")
}

# Column order
front <- c("study_id","title","year","doi","pmid","journal","authors","cluster_n","sources","files",
           "fulltext_retrieved","ft_decision","ft_reason","ft_notes",
           "ft_reason_short","ft_reason_truncated","ft_notes_short","ft_notes_truncated")
front <- front[front %in% names(ft)]
rest  <- setdiff(names(ft), front)
ft_out <- ft[, c(front, rest), drop = FALSE]
readr::write_csv(ft_out, out_csv, na = "")

# ---------- summaries (PRISMA-consistent) ----------
n_sought <- nrow(ft_out)
n_not_retrieved <- sum(ft_out$fulltext_retrieved == "no", na.rm = TRUE)
n_assessed <- sum(ft_out$fulltext_retrieved == "yes", na.rm = TRUE)
n_ft_excluded <- sum(ft_out$fulltext_retrieved == "yes" & ft_out$ft_decision == "exclude", na.rm = TRUE)
n_included <- sum(ft_out$fulltext_retrieved == "yes" & ft_out$ft_decision == "include", na.rm = TRUE)

counts <- tibble(
  reports_sought_for_retrieval = n_sought,
  reports_not_retrieved = n_not_retrieved,
  reports_assessed_full_text = n_assessed,
  reports_excluded_full_text = n_ft_excluded,
  studies_included = n_included
)
write_csv(counts, "out/prisma/08_fulltext_counts.csv", na = "")

excl_reasons <- ft_out %>%
  filter(fulltext_retrieved == "yes", ft_decision == "exclude") %>%
  count(ft_reason, name = "n") %>%
  arrange(desc(n), ft_reason)
write_csv(excl_reasons, "out/prisma/08_fulltext_exclusion_reasons.csv", na = "")

incl_contrib <- ft_out %>%
  filter(fulltext_retrieved == "yes", ft_decision == "include") %>%
  count(ft_reason, name = "n") %>%
  arrange(desc(n), ft_reason)
write_csv(incl_contrib, "out/tables/05_included_by_contribution.csv", na = "")

# ---------- audit summary ----------
audit <- data.frame(
  timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
  input_mode = input_mode,
  input_path = input_path,
  input_sha256 = input_sha,
  xlsx_sheet = sheet_use,
  out_csv = out_csv,
  out_csv_sha256 = sha256_file(out_csv),
  n_rows = n_sought,
  sought = n_sought,
  not_retrieved = n_not_retrieved,
  assessed = n_assessed,
  ft_excluded = n_ft_excluded,
  included = n_included,
  stringsAsFactors = FALSE
)
write.csv(audit, "out/audit/05_fulltext_finalize_audit.csv", row.names = FALSE)

cat("\nFULL-TEXT SUMMARY\n")
print(audit)
cat("\nWrote canonical CSV: ", out_csv, "\n", sep = "")
cat("Wrote: out/prisma/08_fulltext_counts.csv\n")
cat("Wrote: out/prisma/08_fulltext_exclusion_reasons.csv\n")
cat("Wrote: out/tables/05_included_by_contribution.csv\n")
cat("Audit: out/audit/05_fulltext_finalize_audit.csv\n")
cat("\nSTEP 5 FINALIZADO.\n")