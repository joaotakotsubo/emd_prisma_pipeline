###############################################################################
# scripts/03a_open_ta_screening.R
# Step 3a — Audit checkpoint + open Title/Abstract screening CSV
#
# Writes:
#   out/audit/decisions_manifest.csv  (appends a row per run)
# Then opens:
#   data/decisions/10_title_abstract_screening.csv
###############################################################################

options(stringsAsFactors = FALSE)
options(warn = 1)
options(error = NULL)

cat("== EMD PIPELINE: STEP 3a (audit + open TA screening) ==\n")

if (!file.exists("emd.Rproj")) stop("Você não está no root do projeto. getwd() = ", getwd())

suppressPackageStartupMessages({
  library(digest)
  library(readr)
})

ta_path <- "data/decisions/10_title_abstract_screening.csv"
if (!file.exists(ta_path)) stop("Missing: ", ta_path, " (rode Step 2 primeiro).")

dir.create("out/audit", recursive = TRUE, showWarnings = FALSE)

# Checksum + file info (audit)
fi <- file.info(ta_path)
sha <- digest::digest(file = ta_path, algo = "sha256")

# Quick counts (audit-friendly)
ta <- readr::read_csv(ta_path, show_col_types = FALSE)
if (!("ta_decision" %in% names(ta))) ta$ta_decision <- NA_character_
dec <- tolower(trimws(as.character(ta$ta_decision)))
dec[dec == ""] <- NA_character_

n_inc   <- sum(dec == "include", na.rm = TRUE)
n_exc   <- sum(dec == "exclude", na.rm = TRUE)
n_blank <- sum(is.na(dec))

row <- data.frame(
  timestamp  = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
  stage      = "title_abstract",
  file       = ta_path,
  bytes      = as.numeric(fi$size),
  mtime      = as.character(fi$mtime),
  sha256     = sha,
  ta_include = n_inc,
  ta_exclude = n_exc,
  ta_blank   = n_blank,
  stringsAsFactors = FALSE
)

audit_path <- "out/audit/decisions_manifest.csv"
if (!file.exists(audit_path)) {
  write.csv(row, audit_path, row.names = FALSE)
} else {
  write.table(row, audit_path, sep = ",", row.names = FALSE, col.names = FALSE, append = TRUE, qmethod = "double")
}

cat("AUDIT_CHECKPOINT_WRITTEN:", audit_path, "\n")
cat(sprintf("TA counts: include=%d exclude=%d blank=%d\n", n_inc, n_exc, n_blank))
cat("Opening:", normalizePath(ta_path, winslash = "/"), "\n")

# macOS open
system2("open", shQuote(normalizePath(ta_path, winslash = "/")))
