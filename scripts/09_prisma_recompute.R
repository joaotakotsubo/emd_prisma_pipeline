###############################################################################
# scripts/09_prisma_recompute.R
# Deterministic PRISMA recompute (db vs other methods split; canonical TA/FT)
# MODERNIZED for NO-CARRYOVER + PRISMA-consistent FT rules
#
# Key rules:
# - TA must be complete (no blanks in ta_decision)
# - FT:
#     * fulltext_retrieved = yes  -> ft_decision must be include/exclude
#     * fulltext_retrieved = no   -> ft_decision may be blank (preferred) OR exclude
#     * fulltext_retrieved = no & ft_decision = include -> fatal
###############################################################################

options(stringsAsFactors = FALSE)
options(warn = 1)
options(error = NULL)

cat("== EMD PIPELINE: PRISMA recompute (deterministic) ==\n")

# Root check (accept any *.Rproj)
rproj_found <- list.files(pattern = "\\.Rproj$", ignore.case = TRUE)
if (length(rproj_found) == 0) stop("Você não está no root do projeto. getwd() = ", getwd())
cat("ROOT: ", normalizePath(getwd(), winslash="/"), "\n", sep = "")
cat("RPROJ: ", rproj_found[1], "\n", sep = "")

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tibble)
})

P_ALL  <- "out/01_all_raw_import.csv"
P_KEPT <- "out/02_master_deduped.csv"
P_REM  <- "out/03_removed_duplicates.csv"
P_TA   <- "data/decisions/10_title_abstract_screening.csv"
P_FT   <- "data/decisions/20_full_text_screening.csv"

for (pp in c(P_ALL, P_KEPT, P_REM, P_TA, P_FT)) if (!file.exists(pp)) stop("Missing: ", pp)

dir.create("out/prisma", recursive = TRUE, showWarnings = FALSE)
dir.create("out/logs",  recursive = TRUE, showWarnings = FALSE)

log_path <- file.path("out","logs","09_prisma_recompute.log.txt")
sink(log_path, split = TRUE)
on.exit({ try(sink(), silent = TRUE) }, add = TRUE)
cat("LOG: ", normalizePath(log_path, winslash="/", mustWork=FALSE), "\n", sep = "")

read_csv_chr <- function(path) readr::read_csv(path, show_col_types = FALSE, col_types = cols(.default = col_character()))
all_raw <- read_csv_chr(P_ALL)
kept    <- read_csv_chr(P_KEPT)
removed <- read_csv_chr(P_REM)
ta      <- read_csv_chr(P_TA)
ft      <- read_csv_chr(P_FT)

norm_yesno <- function(x){
  x <- tolower(str_trim(ifelse(is.na(x), "", x))); x[x==""] <- NA_character_
  dplyr::case_when(
    x %in% c("yes","y","true","t","1","sim","s") ~ "yes",
    x %in% c("no","n","false","f","0","nao","não") ~ "no",
    TRUE ~ NA_character_
  )
}
norm_incexc <- function(x){
  x <- tolower(str_trim(ifelse(is.na(x), "", x))); x[x==""] <- NA_character_
  dplyr::case_when(
    x %in% c("include","included","incluir","inclui","i","yes","y","sim","s","1","true","t") ~ "include",
    x %in% c("exclude","excluded","excluir","exclui","e","no","n","nao","não","0","false","f") ~ "exclude",
    TRUE ~ NA_character_
  )
}

backup_if_exists <- function(path) {
  if (file.exists(path)) {
    bk <- paste0(path, ".bak_", format(Sys.time(), "%Y%m%d_%H%M%S"))
    file.copy(path, bk, overwrite = TRUE)
    return(bk)
  }
  NA_character_
}

# -------------------- Identification (db vs other methods) --------------------
if (!"source_db" %in% names(all_raw)) stop("out/01_all_raw_import.csv sem coluna source_db")
src <- tolower(str_trim(ifelse(is.na(all_raw$source_db), "", all_raw$source_db)))

n_total_ident <- nrow(all_raw)
n_other_ident <- sum(src == "snowball", na.rm = TRUE)
n_db_ident    <- n_total_ident - n_other_ident

n_dupes_removed <- nrow(removed)
n_after_dedup   <- nrow(kept)

# -------------------- TA (must be complete) ----------------------------------
if (!"ta_decision" %in% names(ta)) stop("10_title_abstract_screening.csv sem coluna ta_decision")
ta_dec <- norm_incexc(ta$ta_decision)

if (nrow(ta) != n_after_dedup) stop("Inconsistência: nrow(TA) != n_after_dedup. ", nrow(ta), " vs ", n_after_dedup)

n_ta_include <- sum(ta_dec=="include", na.rm=TRUE)
n_ta_exclude <- sum(ta_dec=="exclude", na.rm=TRUE)
n_ta_blank   <- sum(is.na(ta_dec))
if (n_ta_blank > 0) stop("TA possui blanks em ta_decision: ", n_ta_blank)

# -------------------- FT (PRISMA-consistent) ---------------------------------
if (!"fulltext_retrieved" %in% names(ft)) ft$fulltext_retrieved <- ""
if (!"ft_decision" %in% names(ft))        ft$ft_decision <- ""
if (!"ft_reason" %in% names(ft))          ft$ft_reason <- ""

ft_ret <- norm_yesno(ft$fulltext_retrieved)
ft_dec <- norm_incexc(ft$ft_decision)

n_reports_sought <- nrow(ft)
if (n_reports_sought != n_ta_include) stop("Inconsistência: TA include != nrow(FT). ", n_ta_include, " vs ", n_reports_sought)

# Validations:
# 1) retrieved must be filled (yes/no) for all FT rows
blank_retr <- sum(is.na(ft_ret))
if (blank_retr > 0) stop("FT possui blanks em fulltext_retrieved: ", blank_retr)

# 2) retrieved=yes => decision required
missing_dec_yes <- sum(ft_ret=="yes" & is.na(ft_dec))
if (missing_dec_yes > 0) stop("FT: há retrieved='yes' com ft_decision vazio: ", missing_dec_yes)

# 3) retrieved=no => decision may be blank OR exclude; but cannot be include
bad_include_no <- sum(ft_ret=="no" & ft_dec=="include", na.rm=TRUE)
if (bad_include_no > 0) stop("FT: inconsistência fatal: retrieved='no' com ft_decision='include': ", bad_include_no)

# Counts
n_reports_not_retrieved <- sum(ft_ret=="no",  na.rm=TRUE)
n_reports_assessed      <- sum(ft_ret=="yes", na.rm=TRUE)

n_ft_excluded_fulltext  <- sum(ft_ret=="yes" & ft_dec=="exclude", na.rm=TRUE)
n_ft_included           <- sum(ft_ret=="yes" & ft_dec=="include", na.rm=TRUE)

# diagnostic: total excludes in file (includes retrieved=no excludes if provided)
n_ft_excluded_total <- sum(ft_dec=="exclude", na.rm=TRUE)

# -------------------- Backups + outputs --------------------------------------
bk_fill  <- backup_if_exists("out/prisma/prisma_fill_values_for_docx.csv")
bk_id    <- backup_if_exists("out/prisma/06_prisma_identification.csv")
bk_split <- backup_if_exists("out/prisma/06_prisma_identification_split.csv")
bk_stage <- backup_if_exists("out/prisma/07_prisma_stage_counts.csv")
bk_rsn   <- backup_if_exists("out/prisma/09_fulltext_exclusion_reason_counts.csv")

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
    n_db_ident,
    n_other_ident,
    0L,
    n_dupes_removed,
    0L,
    0L,
    n_after_dedup,
    n_ta_exclude,
    n_reports_sought,
    n_reports_not_retrieved,
    n_reports_assessed,
    n_ft_excluded_fulltext,
    n_ft_included
  )
)

prisma_ident <- tibble(
  n_records_identified_databases      = n_db_ident,
  n_records_identified_other_methods  = n_other_ident,
  n_duplicates_removed                = n_dupes_removed,
  n_records_after_dedup               = n_after_dedup
)

prisma_ident_split <- tibble(
  n_records_identified_databases = n_db_ident,
  n_records_identified_other_methods_snowball = n_other_ident,
  n_duplicates_removed = n_dupes_removed,
  n_records_after_dedup = n_after_dedup
)

prisma_stage <- tibble(
  stage = c(
    "identified_total",
    "identified_databases",
    "identified_other_methods",
    "duplicates_removed",
    "after_dedup",
    "ta_include",
    "ta_exclude",
    "reports_sought_for_retrieval",
    "reports_not_retrieved",
    "reports_assessed_for_eligibility",
    "reports_excluded_full_text",
    "studies_included"
  ),
  n = c(
    n_total_ident,
    n_db_ident,
    n_other_ident,
    n_dupes_removed,
    n_after_dedup,
    n_ta_include,
    n_ta_exclude,
    n_reports_sought,
    n_reports_not_retrieved,
    n_reports_assessed,
    n_ft_excluded_fulltext,
    n_ft_included
  )
)

reason_counts <- ft %>%
  mutate(
    fulltext_retrieved = ft_ret,
    ft_decision = ft_dec,
    ft_reason = tolower(str_trim(ifelse(is.na(ft$ft_reason), "", ft$ft_reason))),
    ft_reason = ifelse(ft_reason=="", "unspecified", ft_reason)
  ) %>%
  filter(fulltext_retrieved=="yes", ft_decision=="exclude") %>%
  count(ft_reason, name="n") %>%
  arrange(desc(n), ft_reason)

write_csv(prisma_fill,        "out/prisma/prisma_fill_values_for_docx.csv", na = "")
write_csv(prisma_ident,       "out/prisma/06_prisma_identification.csv", na = "")
write_csv(prisma_ident_split, "out/prisma/06_prisma_identification_split.csv", na = "")
write_csv(prisma_stage,       "out/prisma/07_prisma_stage_counts.csv", na = "")
write_csv(reason_counts,      "out/prisma/09_fulltext_exclusion_reason_counts.csv", na = "")

cat("OK: wrote out/prisma/prisma_fill_values_for_docx.csv\n")
cat("OK: wrote out/prisma/06_prisma_identification.csv\n")
cat("OK: wrote out/prisma/06_prisma_identification_split.csv\n")
cat("OK: wrote out/prisma/07_prisma_stage_counts.csv\n")
cat("OK: wrote out/prisma/09_fulltext_exclusion_reason_counts.csv\n\n")

cat("SUMMARY\n")
cat("Identified total: ", n_total_ident, "\n", sep="")
cat(" - Databases: ", n_db_ident, "\n", sep="")
cat(" - Other methods (snowball): ", n_other_ident, "\n", sep="")
cat("Duplicates removed: ", n_dupes_removed, "\n", sep="")
cat("After dedupe: ", n_after_dedup, "\n", sep="")
cat("TA include: ", n_ta_include, "  TA exclude: ", n_ta_exclude, "  TA blank: ", n_ta_blank, "\n", sep="")
cat("FT sought: ", n_reports_sought, "  not retrieved: ", n_reports_not_retrieved, "  assessed: ", n_reports_assessed, "\n", sep="")
cat("FT excluded (full text): ", n_ft_excluded_fulltext, "  included: ", n_ft_included, "\n", sep="")
cat("FT excluded total (incl not retrieved if marked exclude): ", n_ft_excluded_total, "\n", sep="")

cat("\nBackups (if any):\n")
cat(" - fill:  ", bk_fill,  "\n", sep="")
cat(" - id:    ", bk_id,    "\n", sep="")
cat(" - split: ", bk_split, "\n", sep="")
cat(" - stage: ", bk_stage, "\n", sep="")
cat(" - reason:", bk_rsn,   "\n", sep="")

cat("\nDONE.\n")