###############################################################################
# scripts/03b_open_ta_screening.R
# Reorder TA screening columns + add REV_1/REV_2 + audit checkpoint + open
###############################################################################

options(stringsAsFactors = FALSE)
options(warn = 1)
options(error = NULL)

cat("== EMD PIPELINE: STEP 3b (reorder TA + open) ==\n")

if (!file.exists("emd.Rproj")) stop("Você não está no root do projeto. getwd() = ", getwd())

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(digest)
})

ta_path <- "data/decisions/10_title_abstract_screening.csv"
if (!file.exists(ta_path)) stop("Missing: ", ta_path)

dir.create("out/audit", recursive = TRUE, showWarnings = FALSE)

# --- backup ---
bk <- paste0("data/decisions/10_title_abstract_screening.BAK_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
file.copy(ta_path, bk, overwrite = TRUE)

# --- read ---
ta <- readr::read_csv(ta_path, show_col_types = FALSE)

# --- ensure reviewer cols exist ---
if (!"REV_1" %in% names(ta)) ta$REV_1 <- ""
if (!"REV_2" %in% names(ta)) ta$REV_2 <- ""

# --- normalize/rename for requested headers ---
# (keeps study_id / ta_decision etc unchanged)
rename_if <- function(df, old, new) {
  if (old %in% names(df) && !(new %in% names(df))) {
    names(df)[names(df) == old] <- new
  }
  df
}

ta <- rename_if(ta, "title", "TITLE")
ta <- rename_if(ta, "abstract", "ABSTRACT")
ta <- rename_if(ta, "year", "YEAR")
ta <- rename_if(ta, "doi", "DOI")

# Ensure these exist even if missing (robust)
for (nm in c("TITLE","ABSTRACT","YEAR","DOI")) {
  if (!nm %in% names(ta)) ta[[nm]] <- NA
}

# --- reorder columns: A1..A6 then keep remaining in original order ---
first <- c("REV_1","REV_2","TITLE","ABSTRACT","YEAR","DOI")
rest  <- setdiff(names(ta), first)

ta <- ta[, c(first, rest)]

# --- write back ---
readr::write_csv(ta, ta_path)

# --- audit checkpoint ---
fi  <- file.info(ta_path)
sha <- digest::digest(file = ta_path, algo = "sha256")

has_abs <- !is.na(ta$ABSTRACT) & trimws(as.character(ta$ABSTRACT)) != ""

row <- data.frame(
  timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
  stage     = "title_abstract_reorder_open",
  file      = ta_path,
  bytes     = as.numeric(fi$size),
  mtime     = as.character(fi$mtime),
  sha256    = sha,
  n_rows    = nrow(ta),
  abstracts_nonempty = sum(has_abs),
  stringsAsFactors = FALSE
)

audit_path <- "out/audit/decisions_manifest.csv"
if (!file.exists(audit_path)) {
  write.csv(row, audit_path, row.names = FALSE)
} else {
  write.table(row, audit_path, sep = ",", row.names = FALSE, col.names = FALSE, append = TRUE, qmethod = "double")
}

cat("OK: updated:", ta_path, "\n")
cat("Backup:", bk, "\n")
cat("Audit:", audit_path, "\n")
cat("Rows:", nrow(ta), " | Abstracts:", sum(has_abs), "\n")

# --- open (macOS) ---
system2("open", shQuote(normalizePath(ta_path, winslash = "/")))
