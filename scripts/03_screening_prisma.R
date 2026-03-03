###############################################################################
# scripts/03_screening_prisma.R
# Step 3 — Screening templates + PRISMA counts (deterministic)
# Human screening via Excel (.xlsx)
#
# Reads:
#   out/02_master_deduped.csv
#   out/prisma/06_prisma_identification.csv
#   data/decisions/10_title_abstract_screening.csv (if exists; otherwise created)
#
# Writes/updates:
#   data/decisions/10_title_abstract_screening.csv
#   data/decisions/10_title_abstract_screening.xlsx   <-- HUMAN INTERACTION
#   data/decisions/20_full_text_screening.csv         (for TA includes)
#   data/decisions/20_full_text_screening.xlsx        <-- HUMAN INTERACTION
#   out/prisma/07_prisma_stage_counts.csv
#   out/prisma/08_fulltext_exclusion_reasons.csv
#   out/prisma/prisma_fill_values_for_docx.csv
###############################################################################

options(stringsAsFactors = FALSE)
options(warn = 1)
options(error = NULL)

cat("== EMD PIPELINE: STEP 3 (screening + PRISMA) ==\n")

# -------------------------- root check (accept any *.Rproj) -------------------
rproj_candidates <- list.files(pattern = "\\.Rproj$", ignore.case = TRUE)
rproj_found <- rproj_candidates[file.exists(rproj_candidates)]
if (length(rproj_found) == 0) stop("Você não está no root do projeto. getwd() = ", getwd())
cat("ROOT: ", normalizePath(getwd(), winslash = "/"), "\n", sep = "")
cat("RPROJ: ", rproj_found[1], "\n", sep = "")

# --- Prereqs ---
if (!file.exists("out/02_master_deduped.csv")) stop("Missing: out/02_master_deduped.csv (rode Step 2).")
if (!file.exists("out/prisma/06_prisma_identification.csv")) stop("Missing: out/prisma/06_prisma_identification.csv (rode Step 2).")

# --- Packages ---
suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(readr)
  library(tibble)
})

# writexl is small; install on-demand if missing
if (!requireNamespace("writexl", quietly = TRUE)) {
  install.packages("writexl")
}

dir.create("out/prisma", recursive = TRUE, showWarnings = FALSE)
dir.create("data/decisions", recursive = TRUE, showWarnings = FALSE)

# -------------------------- helpers ------------------------------------------
get1 <- function(df, col, default = 0L) {
  if (!col %in% names(df)) return(as.integer(default))
  v <- df[[col]][[1]]
  if (is.null(v) || is.na(v)) return(as.integer(default))
  suppressWarnings(as.integer(v))
}

norm_dec <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- ifelse(is.na(x) | x == "", NA_character_, x)
  x
}

# deterministic backup for XLSX/CSV overwrites
backup_if_exists <- function(path) {
  if (!file.exists(path)) return(invisible(FALSE))
  bk <- paste0(path, ".BAK_", format(Sys.time(), "%Y%m%d_%H%M%S"))
  ok <- file.copy(path, bk, overwrite = TRUE)
  if (ok) cat("NOTE: existing file backed up -> ", bk, "\n", sep = "")
  invisible(ok)
}

# -------------------------- Load identification ------------------------------
ident <- readr::read_csv("out/prisma/06_prisma_identification.csv", show_col_types = FALSE)

n_ident_db    <- get1(ident, "n_records_identified_databases", default = NA_integer_)
n_ident_other <- get1(ident, "n_records_identified_other_methods", default = 0L)
n_dup         <- get1(ident, "n_duplicates_removed", default = NA_integer_)
n_after       <- get1(ident, "n_records_after_dedup", default = NA_integer_)

if (is.na(n_ident_db) || is.na(n_dup) || is.na(n_after)) {
  stop("out/prisma/06_prisma_identification.csv não contém colunas esperadas (rode Step 2 atualizado).")
}
n_ident_total <- n_ident_db + n_ident_other

# -------------------------- Load master deduped ------------------------------
kept <- readr::read_csv("out/02_master_deduped.csv", show_col_types = FALSE)

# ensure minimal columns exist
for (cc in c("study_id","title","abstract","year","doi","pmid","journal","authors","cluster_n","sources","files")) {
  if (!cc %in% names(kept)) kept[[cc]] <- NA_character_
}

# -------------------------- TA decisions file: create if missing -------------
ta_path  <- "data/decisions/10_title_abstract_screening.csv"
ta_xlsx  <- "data/decisions/10_title_abstract_screening.xlsx"

if (!file.exists(ta_path)) stop("Missing: ", ta_path, "\nEle deveria ter sido criado no Step 2.")

# --- load CSV (audit source) ---
ta_csv <- readr::read_csv(ta_path, show_col_types = FALSE)

# --- load XLSX if present (human edits) ---
ta_xl <- NULL
if (file.exists(ta_xlsx)) {
  if (!requireNamespace("readxl", quietly = TRUE)) install.packages("readxl")
  ta_xl <- readxl::read_xlsx(ta_xlsx)
  
  # normalize headers (Excel may alter)
  names(ta_xl) <- gsub("\\s+", "_", names(ta_xl))
  names(ta_xl) <- gsub("[^A-Za-z0-9_]", "", names(ta_xl))
  
  # If your exported sheet uses TITLE_XLSX/ABSTRACT_XLSX, map back if needed
  if (!"TITLE" %in% names(ta_xl) && "TITLE_XLSX" %in% names(ta_xl)) ta_xl$TITLE <- ta_xl$TITLE_XLSX
  if (!"ABSTRACT" %in% names(ta_xl) && "ABSTRACT_XLSX" %in% names(ta_xl)) ta_xl$ABSTRACT <- ta_xl$ABSTRACT_XLSX
}

# --- ensure expected columns exist in CSV ---
for (cc in c("REV_1","REV_2","ta_decision","ta_conflict","ta_reason","ta_notes")) {
  if (!cc %in% names(ta_csv)) ta_csv[[cc]] <- ""
}

pick_nonblank <- function(xl, csv) {
  xl <- as.character(xl); csv <- as.character(csv)
  xl <- trimws(xl); csv <- trimws(csv)
  xl[xl == ""] <- NA_character_
  csv[csv == ""] <- NA_character_
  out <- ifelse(!is.na(xl), xl, csv)
  out[is.na(out)] <- ""
  out
}

# --- merge: prefer XLSX values when filled (REV_1/REV_2/etc.) ---
if (!is.null(ta_xl)) {
  if (!"study_id" %in% names(ta_xl)) stop("XLSX TA missing column: study_id")
  
  # Keep only rows in current CSV/master
  ta_xl <- ta_xl %>% semi_join(ta_csv %>% select(study_id), by = "study_id")
  
  # Ensure cols exist in XLSX dataframe
  for (cc in c("REV_1","REV_2","ta_decision","ta_conflict","ta_reason","ta_notes")) {
    if (!cc %in% names(ta_xl)) ta_xl[[cc]] <- ""
  }
  
  ta <- ta_csv %>%
    left_join(
      ta_xl %>% select(study_id, REV_1, REV_2, ta_decision, ta_conflict, ta_reason, ta_notes),
      by = "study_id",
      suffix = c("_csv", "_xl")
    ) %>%
    mutate(
      REV_1      = pick_nonblank(REV_1_xl,      REV_1_csv),
      REV_2      = pick_nonblank(REV_2_xl,      REV_2_csv),
      ta_decision= pick_nonblank(ta_decision_xl,ta_decision_csv),
      ta_conflict= pick_nonblank(ta_conflict_xl,ta_conflict_csv),
      ta_reason  = pick_nonblank(ta_reason_xl,  ta_reason_csv),
      ta_notes   = pick_nonblank(ta_notes_xl,   ta_notes_csv)
    ) %>%
    select(-ends_with("_csv"), -ends_with("_xl"))
  
  # Persist back to CSV for auditability (single source of truth)
  bk <- paste0(ta_path, ".BAK_", format(Sys.time(), "%Y%m%d_%H%M%S"))
  file.copy(ta_path, bk, overwrite = TRUE)
  readr::write_csv(ta, ta_path, na = "")
  cat("NOTE: merged XLSX->CSV (backup): ", bk, "\n", sep = "")
} else {
  ta <- ta_csv
}

# -------------------------- Export TA to XLSX (human interaction) ------------
ta_xlsx <- "data/decisions/10_title_abstract_screening.xlsx"
excel_limit <- 32767L
clip_excel <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  ifelse(nchar(x, type="chars", allowNA=FALSE) > excel_limit, substr(x, 1, excel_limit), x)
}

ta_export <- ta %>%
  mutate(
    TITLE_XLSX = clip_excel(TITLE),
    ABSTRACT_XLSX = clip_excel(ABSTRACT),
    title_truncated_xlsx = as.integer(nchar(ifelse(is.na(TITLE),"",as.character(TITLE))) > excel_limit),
    abstract_truncated_xlsx = as.integer(nchar(ifelse(is.na(ABSTRACT),"",as.character(ABSTRACT))) > excel_limit)
  ) %>%
  select(-TITLE, -ABSTRACT) %>%
  relocate(TITLE_XLSX, ABSTRACT_XLSX, title_truncated_xlsx, abstract_truncated_xlsx, .after = REV_2)

backup_if_exists(ta_xlsx)
writexl::write_xlsx(ta_export, ta_xlsx)
cat("Wrote TA Excel file (xlsx-safe): ", ta_xlsx, "\n", sep = "")

# -------------------------- Compute TA status (from REV_1/REV_2 and/or ta_decision)
ta <- ta %>%
  mutate(
    REV_1 = norm_dec(REV_1),
    REV_2 = norm_dec(REV_2),
    ta_decision = norm_dec(ta_decision)
  )

allowed <- c(NA_character_, "include", "exclude")
bad_r1 <- sort(unique(ta$REV_1[!(ta$REV_1 %in% allowed)]))
bad_r2 <- sort(unique(ta$REV_2[!(ta$REV_2 %in% allowed)]))
bad_td <- sort(unique(ta$ta_decision[!(ta$ta_decision %in% allowed)]))

if (length(bad_r1)) stop("Valores inválidos em REV_1: ", paste(bad_r1, collapse=", "), " (use include|exclude|vazio)")
if (length(bad_r2)) stop("Valores inválidos em REV_2: ", paste(bad_r2, collapse=", "), " (use include|exclude|vazio)")
if (length(bad_td)) stop("Valores inválidos em ta_decision: ", paste(bad_td, collapse=", "), " (use include|exclude|vazio)")

# Derive consensus if ta_decision not filled:
# - if both reviewers set same decision => consensus
# - if one is blank => blank
# - if conflict => conflict
ta <- ta %>%
  mutate(
    ta_consensus = case_when(
      !is.na(ta_decision) ~ ta_decision,
      is.na(REV_1) | is.na(REV_2) ~ NA_character_,
      REV_1 == REV_2 ~ REV_1,
      TRUE ~ NA_character_
    ),
    ta_conflict = case_when(
      !is.na(ta_decision) ~ "", # resolved externally
      !is.na(REV_1) & !is.na(REV_2) & REV_1 != REV_2 ~ "yes",
      TRUE ~ ""
    )
  )

n_ta_include <- sum(ta$ta_consensus == "include", na.rm = TRUE)
n_ta_exclude <- sum(ta$ta_consensus == "exclude", na.rm = TRUE)
n_ta_blank   <- nrow(ta) - (n_ta_include + n_ta_exclude)

cat("\nTITLE/ABSTRACT SCREENING STATUS\n")
cat("Records identified (databases):     ", n_ident_db, "\n", sep="")
cat("Records identified (other methods): ", n_ident_other, "\n", sep="")
cat("Records identified (total):         ", n_ident_total, "\n", sep="")
cat("Duplicates removed:                 ", n_dup, "\n", sep="")
cat("Records after dedupe:               ", n_after, "\n", sep="")
cat("TA include (consensus):             ", n_ta_include, "\n", sep="")
cat("TA exclude (consensus):             ", n_ta_exclude, "\n", sep="")
cat("TA blank / pending:                 ", n_ta_blank, "\n", sep="")

# -------------------------- Build / update Full-text template for included ----
ft_path <- "data/decisions/20_full_text_screening.csv"
ft_xlsx <- "data/decisions/20_full_text_screening.xlsx"

if (n_ta_include > 0) {
  include_ids <- ta %>% filter(ta_consensus == "include") %>% pull(study_id) %>% unique()
  
  ft_base <- kept %>%
    filter(study_id %in% include_ids) %>%
    transmute(
      study_id,
      title, year, doi, pmid, journal, authors,
      cluster_n, sources, files,
      fulltext_retrieved = "",  # yes | no
      ft_decision = "",         # include | exclude
      ft_reason = "",
      ft_notes = ""
    )
  
  if (!file.exists(ft_path)) {
    write_csv(ft_base, ft_path, na = "")
    cat("\nCreated full-text template:\n", ft_path, "\n", sep = "")
  } else {
    ft_old <- readr::read_csv(ft_path, show_col_types = FALSE)
    for (cc in c("study_id","fulltext_retrieved","ft_decision","ft_reason","ft_notes")) {
      if (!cc %in% names(ft_old)) ft_old[[cc]] <- ""
    }
    
    ft_old2 <- ft_old %>% select(study_id, fulltext_retrieved, ft_decision, ft_reason, ft_notes)
    
    ft_new <- ft_base %>%
      left_join(ft_old2, by = "study_id", suffix = c("", "_old")) %>%
      mutate(
        fulltext_retrieved = ifelse(!is.na(fulltext_retrieved_old) & fulltext_retrieved_old != "", fulltext_retrieved_old, fulltext_retrieved),
        ft_decision        = ifelse(!is.na(ft_decision_old)        & ft_decision_old        != "", ft_decision_old,        ft_decision),
        ft_reason          = ifelse(!is.na(ft_reason_old)          & ft_reason_old          != "", ft_reason_old,          ft_reason),
        ft_notes           = ifelse(!is.na(ft_notes_old)           & ft_notes_old           != "", ft_notes_old,           ft_notes)
      ) %>%
      select(-ends_with("_old"))
    
    write_csv(ft_new, ft_path, na = "")
    cat("\nUpdated full-text template (preserved existing decisions):\n", ft_path, "\n", sep = "")
  }
  
  # Export FT to XLSX
  ft_df <- readr::read_csv(ft_path, show_col_types = FALSE)
  backup_if_exists(ft_xlsx)
  writexl::write_xlsx(ft_df, ft_xlsx)
  cat("Wrote FT Excel file: ", ft_xlsx, "\n", sep = "")
  
} else {
  cat("\nFull-text template not created/updated yet (no TA includes).\n")
  cat("Abra e preencha no Excel:\n  ", ta_xlsx, "\n", sep = "")
  cat("Preencha REV_1 e REV_2 com include/exclude. Conflitos serão sinalizados.\n")
}

# -------------------------- Compute full-text stage counts --------------------
n_not_retrieved <- NA_integer_
n_assessed      <- NA_integer_
n_ft_excluded   <- NA_integer_
n_included      <- NA_integer_

if (file.exists(ft_path)) {
  ft <- readr::read_csv(ft_path, show_col_types = FALSE)
  for (cc in c("fulltext_retrieved","ft_decision","ft_reason")) if (!cc %in% names(ft)) ft[[cc]] <- ""
  
  ft <- ft %>%
    mutate(
      fulltext_retrieved = norm_dec(fulltext_retrieved),
      ft_decision = norm_dec(ft_decision),
      ft_reason = norm_dec(ft_reason)
    )
  
  allowed_r <- c(NA_character_, "yes", "no")
  bad_r <- sort(unique(ft$fulltext_retrieved[!(ft$fulltext_retrieved %in% allowed_r)]))
  if (length(bad_r)) stop("Valores inválidos em fulltext_retrieved: ", paste(bad_r, collapse=", "), " (use yes|no|vazio)")
  
  allowed_d <- c(NA_character_, "include", "exclude")
  bad_d <- sort(unique(ft$ft_decision[!(ft$ft_decision %in% allowed_d)]))
  if (length(bad_d)) stop("Valores inválidos em ft_decision: ", paste(bad_d, collapse=", "), " (use include|exclude|vazio)")
  
  n_not_retrieved <- sum(ft$fulltext_retrieved == "no", na.rm = TRUE)
  n_assessed      <- sum(ft$fulltext_retrieved == "yes", na.rm = TRUE)
  n_ft_excluded   <- sum(ft$ft_decision == "exclude" & ft$fulltext_retrieved == "yes", na.rm = TRUE)
  n_included      <- sum(ft$ft_decision == "include" & ft$fulltext_retrieved == "yes", na.rm = TRUE)
  
  # Exclusion reasons
  ft_reasons <- ft %>%
    filter(fulltext_retrieved == "yes" & ft_decision == "exclude") %>%
    count(ft_reason, name = "n") %>%
    arrange(desc(n), ft_reason)
  
  write_csv(ft_reasons, "out/prisma/08_fulltext_exclusion_reasons.csv", na = "")
}

# -------------------------- PRISMA stage counts ------------------------------
prisma_stage <- tibble(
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
    ifelse(n_ta_exclude == 0, NA_integer_, n_ta_exclude),
    ifelse(n_ta_include == 0, NA_integer_, n_ta_include),
    n_not_retrieved,
    n_assessed,
    n_ft_excluded,
    n_included
  )
)
write_csv(prisma_stage, "out/prisma/07_prisma_stage_counts.csv", na = "")

# -------------------------- PRISMA fill (Word labels) -------------------------
prisma_fill <- tibble(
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
    ifelse(n_ta_exclude == 0, NA_integer_, n_ta_exclude),
    ifelse(n_ta_include == 0, NA_integer_, n_ta_include),
    n_not_retrieved,
    n_assessed,
    n_ft_excluded,
    n_included
  )
)
write_csv(prisma_fill, "out/prisma/prisma_fill_values_for_docx.csv", na = "")

cat("\nPRISMA (current)\n")
print(prisma_fill)

cat("\nSTEP 3 FINALIZADO.\n")

# Guidance
if (n_ta_blank > 0) {
  cat("\nAção humana necessária (TA):\n")
  cat("  Abra: ", ta_xlsx, "\n", sep = "")
  cat("  Preencha REV_1 e REV_2 com include/exclude.\n")
  cat("  Rode novamente o Step 3 para atualizar PRISMA e gerar FT (quando houver includes).\n")
} else {
  cat("\nTA completo (sem pendências). Rode Step 3 novamente após resolver conflitos ou seguir para adjudicação.\n")
}