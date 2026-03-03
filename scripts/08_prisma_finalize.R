###############################################################################
# scripts/08_prisma_finalize.R
# Step 8 — Final PRISMA freeze (audit-ready) + full-text exclusion reasons
# PRISMA-consistent FT rules
#
# Reads (canonical):
#   out/prisma/06_prisma_identification.csv
#   data/decisions/10_title_abstract_screening.csv
#   data/decisions/20_full_text_screening.csv
#
# Writes:
#   out/prisma/09_prisma_final_stage_counts.csv
#   out/prisma/09_prisma_fill_values_for_docx.csv
#   out/prisma/09_fulltext_exclusion_reason_counts.csv
#   out/prisma/09_prisma_box_text_for_figure.txt
#   out/audit/08_prisma_finalize_audit.csv
#   out/logs/08_prisma_finalize.log.txt
#
# Policy:
# - TA: ta_decision must be complete (no blanks)
# - FT:
#     * fulltext_retrieved must be complete (yes/no) for all rows
#     * retrieved=yes -> ft_decision required (include/exclude)
#     * retrieved=no  -> ft_decision may be blank OR exclude; cannot be include
# - Strict consistency: TA includes == FT rows (reports sought)
###############################################################################

options(stringsAsFactors = FALSE)
options(warn = 1)
options(error = NULL)

cat("== EMD PIPELINE: STEP 8 (PRISMA finalize) ==\n")

# --- Root check (accept any *.Rproj) ---
rproj_found <- list.files(pattern = "\\.Rproj$", ignore.case = TRUE)
if (length(rproj_found) == 0) stop("Você não está no root do projeto. getwd() = ", getwd())
cat("ROOT: ", normalizePath(getwd(), winslash = "/"), "\n", sep = "")
cat("RPROJ: ", rproj_found[1], "\n", sep = "")

dir.create("out/prisma", recursive = TRUE, showWarnings = FALSE)
dir.create("out/audit",  recursive = TRUE, showWarnings = FALSE)
dir.create("out/logs",   recursive = TRUE, showWarnings = FALSE)

# Log (keep console while writing to file)
log_path <- file.path("out", "logs", "08_prisma_finalize.log.txt")
sink(log_path, split = TRUE)
on.exit({ try(sink(), silent = TRUE) }, add = TRUE)
cat("LOG: ", normalizePath(log_path, winslash="/", mustWork = FALSE), "\n", sep = "")

pkgs <- c("readr","dplyr","stringr","tibble","digest")
miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) install.packages(miss, dependencies = TRUE)

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tibble); library(digest)
})

sha256_file <- function(path) digest::digest(path, algo="sha256", file=TRUE)

# --- Inputs ---
ident_path <- "out/prisma/06_prisma_identification.csv"
ta_path    <- "data/decisions/10_title_abstract_screening.csv"
ft_path    <- "data/decisions/20_full_text_screening.csv"

if (!file.exists(ident_path)) stop("Missing: ", ident_path, " (rode Step 2/09).")
if (!file.exists(ta_path))    stop("Missing: ", ta_path,    " (rode Step 3).")
if (!file.exists(ft_path))    stop("Missing: ", ft_path,    " (rode Step 5).")

# --- Identification numbers ---
ident <- readr::read_csv(ident_path, show_col_types = FALSE)

get1 <- function(df, col, default = 0L) {
  if (!col %in% names(df)) return(as.integer(default))
  v <- df[[col]][[1]]
  if (is.null(v) || is.na(v)) return(as.integer(default))
  suppressWarnings(as.integer(v))
}

n_ident_db    <- get1(ident, "n_records_identified_databases", default = NA_integer_)
n_ident_other <- get1(ident, "n_records_identified_other_methods", default = 0L)
n_dup         <- get1(ident, "n_duplicates_removed", default = NA_integer_)
n_after       <- get1(ident, "n_records_after_dedup", default = NA_integer_)

if (is.na(n_ident_db) || is.na(n_dup) || is.na(n_after)) {
  stop("ident file não contém colunas esperadas. Verifique out/prisma/06_prisma_identification.csv")
}

n_ident_total <- n_ident_db + n_ident_other

# --- TA decisions (must be complete) ---
ta <- readr::read_csv(ta_path, show_col_types = FALSE)
if (!"study_id" %in% names(ta)) stop("TA missing column: study_id")
if (!"ta_decision" %in% names(ta)) stop("TA missing column: ta_decision")

ta <- ta %>%
  mutate(
    study_id = as.character(study_id),
    ta_decision = tolower(trimws(as.character(ta_decision))),
    ta_decision = ifelse(ta_decision == "", NA_character_, ta_decision)
  )

allowed_ta <- c("include","exclude")
bad_ta <- sort(unique(ta$ta_decision[!(is.na(ta$ta_decision) | ta$ta_decision %in% allowed_ta)]))
if (length(bad_ta)) stop("Valores inválidos em ta_decision: ", paste(bad_ta, collapse=", "))

if (nrow(ta) != n_after) {
  stop("Inconsistência: nrow(TA) != n_after_dedup. nrow(TA)=", nrow(ta), " vs n_after=", n_after)
}

n_ta_include <- sum(ta$ta_decision == "include", na.rm = TRUE)
n_ta_exclude <- sum(ta$ta_decision == "exclude", na.rm = TRUE)
n_ta_blank   <- sum(is.na(ta$ta_decision))
if (n_ta_blank > 0) stop("TA ainda tem linhas sem decisão. n_blank=", n_ta_blank)

# --- Full-text decisions (PRISMA-consistent) ---
ft <- readr::read_csv(ft_path, show_col_types = FALSE)

need_ft <- c("study_id","fulltext_retrieved","ft_decision","ft_reason","ft_notes")
for (cc in need_ft) if (!cc %in% names(ft)) ft[[cc]] <- ""

norm_yesno <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x[x == ""] <- NA_character_
  dplyr::case_when(
    x %in% c("yes","y","sim","s","1","true","t") ~ "yes",
    x %in% c("no","n","nao","não","0","false","f") ~ "no",
    TRUE ~ NA_character_
  )
}

norm_inc_exc <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x[x == ""] <- NA_character_
  dplyr::case_when(
    x %in% c("include","included","incluir","inclui","i","yes","y","sim","s","1","ok") ~ "include",
    x %in% c("exclude","excluded","excluir","exclui","e","no","n","nao","não","0") ~ "exclude",
    TRUE ~ NA_character_
  )
}

ft <- ft %>%
  mutate(
    study_id = as.character(study_id),
    fulltext_retrieved = norm_yesno(fulltext_retrieved),
    ft_decision = norm_inc_exc(ft_decision),
    ft_reason = tolower(trimws(as.character(ft_reason))),
    ft_reason = ifelse(ft_reason == "", NA_character_, ft_reason),
    ft_notes  = tolower(trimws(as.character(ft_notes))),
    ft_notes  = ifelse(ft_notes == "", NA_character_, ft_notes)
  )

# Validate retrieved complete (no blanks)
blank_retr <- sum(is.na(ft$fulltext_retrieved))
if (blank_retr > 0) stop("FT: fulltext_retrieved ainda tem blanks. n_blank=", blank_retr)

# Validate decision required for retrieved=yes
missing_dec_yes <- sum(ft$fulltext_retrieved=="yes" & is.na(ft$ft_decision))
if (missing_dec_yes > 0) stop("FT: retrieved=yes com ft_decision vazio. n=", missing_dec_yes)

# Fatal: cannot include if not retrieved
bad_inc_no <- ft %>% filter(fulltext_retrieved=="no" & ft_decision=="include")
if (nrow(bad_inc_no) > 0) stop("FT inconsistente: retrieved=no com include. n=", nrow(bad_inc_no))

# Core counts
n_sought        <- nrow(ft)
n_not_retrieved <- sum(ft$fulltext_retrieved == "no", na.rm = TRUE)
n_assessed      <- sum(ft$fulltext_retrieved == "yes", na.rm = TRUE)
n_ft_excluded   <- sum(ft$fulltext_retrieved == "yes" & ft$ft_decision == "exclude", na.rm = TRUE)
n_included      <- sum(ft$fulltext_retrieved == "yes" & ft$ft_decision == "include", na.rm = TRUE)

# Strict consistency: TA includes == reports sought
if (n_sought != n_ta_include) {
  stop("Inconsistência: TA include != reports sought (nrow(FT)). TA include=", n_ta_include, " vs nrow(FT)=", n_sought)
}

# --- PRISMA final stage counts ---
prisma_stage <- tibble::tibble(
  stage = c(
    "Records identified from databases",
    "Records identified from other methods",
    "Duplicate records removed",
    "Records screened (title/abstract)",
    "Records excluded (title/abstract)",
    "Reports sought for retrieval",
    "Reports not retrieved",
    "Reports assessed for eligibility (full text)",
    "Reports excluded (full text)",
    "Studies included in review"
  ),
  n = c(
    n_ident_db,
    n_ident_other,
    n_dup,
    n_after,
    n_ta_exclude,
    n_sought,
    n_not_retrieved,
    n_assessed,
    n_ft_excluded,
    n_included
  )
)

readr::write_csv(prisma_stage, "out/prisma/09_prisma_final_stage_counts.csv", na = "")

# --- PRISMA fill values ---
prisma_fill <- tibble::tibble(
  prisma_field = c(
    "Databases (n = )",
    "Other methods (n = )",
    "Registers (n = )",
    "Duplicate records removed  (n = )",
    "Records marked as ineligible by automation tools (n = )",
    "Records removed for other reasons (n = )",
    "Records screened (n = )",
    "Records excluded** (n = )",
    "Reports sought for retrieval (n = )",
    "Reports not retrieved (n = )",
    "Reports assessed for eligibility (n = )",
    "Reports excluded (full text)** (n = )",
    "Studies included in review (n = )"
  ),
  value = c(
    n_ident_db,
    n_ident_other,
    0L,
    n_dup,
    0L,
    0L,
    n_after,
    n_ta_exclude,
    n_sought,
    n_not_retrieved,
    n_assessed,
    n_ft_excluded,
    n_included
  )
)

readr::write_csv(prisma_fill, "out/prisma/09_prisma_fill_values_for_docx.csv", na = "")

# --- Full-text exclusion reasons (retrieved=yes & exclude only) ---
reason_counts <- ft %>%
  filter(fulltext_retrieved == "yes", ft_decision == "exclude") %>%
  mutate(ft_reason = ifelse(is.na(ft_reason), "unspecified", ft_reason)) %>%
  count(ft_reason, name = "n") %>%
  arrange(desc(n), ft_reason)

readr::write_csv(reason_counts, "out/prisma/09_fulltext_exclusion_reason_counts.csv", na = "")

# --- Ready-to-copy figure text ---
box_lines <- c(
  sprintf("Databases (n = %d)", n_ident_db),
  sprintf("Other methods (n = %d)", n_ident_other),
  sprintf("Duplicate records removed (n = %d)", n_dup),
  sprintf("Records screened (n = %d)", n_after),
  sprintf("Records excluded (n = %d)", n_ta_exclude),
  sprintf("Reports sought for retrieval (n = %d)", n_sought),
  sprintf("Reports not retrieved (n = %d)", n_not_retrieved),
  sprintf("Reports assessed for eligibility (n = %d)", n_assessed),
  sprintf("Reports excluded (n = %d)", n_ft_excluded),
  sprintf("Studies included in review (n = %d)", n_included),
  "",
  "Full-text exclusion reasons:",
  paste0(" - ", reason_counts$ft_reason, " (n = ", reason_counts$n, ")")
)
writeLines(box_lines, "out/prisma/09_prisma_box_text_for_figure.txt")

# --- Audit ---
audit <- data.frame(
  timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
  root = normalizePath(getwd(), winslash="/"),
  rproj = rproj_found[1],
  ident_path = ident_path,
  ident_sha256 = sha256_file(ident_path),
  ta_path = ta_path,
  ta_sha256 = sha256_file(ta_path),
  ft_path = ft_path,
  ft_sha256 = sha256_file(ft_path),
  n_ident_db = n_ident_db,
  n_ident_other = n_ident_other,
  n_ident_total = n_ident_total,
  n_dup = n_dup,
  n_after = n_after,
  n_ta_include = n_ta_include,
  n_ta_exclude = n_ta_exclude,
  n_sought = n_sought,
  n_not_retrieved = n_not_retrieved,
  n_assessed = n_assessed,
  n_ft_excluded = n_ft_excluded,
  n_included = n_included,
  stringsAsFactors = FALSE
)
write.csv(audit, "out/audit/08_prisma_finalize_audit.csv", row.names = FALSE)

cat("\nPRISMA FINAL SUMMARY\n")
print(audit)
cat("\nWrote:\n")
cat(" - out/prisma/09_prisma_final_stage_counts.csv\n")
cat(" - out/prisma/09_prisma_fill_values_for_docx.csv\n")
cat(" - out/prisma/09_fulltext_exclusion_reason_counts.csv\n")
cat(" - out/prisma/09_prisma_box_text_for_figure.txt\n")
cat("Audit: out/audit/08_prisma_finalize_audit.csv\n")
cat("\nSTEP 8 FINALIZADO.\n")