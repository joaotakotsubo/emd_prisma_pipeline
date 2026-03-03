###############################################################################
# scripts/06_build_included_dataset.R
# Step 6 — Build final included dataset (full-text includes) + summaries + audit
# Compatible with Step 5 PRISMA-consistent rules)
#
# Reads:
#   out/02_master_deduped.csv
#   data/decisions/20_full_text_screening.csv   (canonical from Step 5)
#
# Writes:
#   out/10_included_studies.csv
#   out/10_included_studies.xlsx
#   out/tables/06_included_by_year.csv
#   out/tables/06_included_by_ft_reason.csv
#   out/tables/06_included_by_ft_notes.csv
#   out/tables/06_included_by_source_db.csv
#   out/tables/06_included_by_has_snowball.csv
#   out/audit/06_included_dataset_audit.csv
#   out/audit/06_missing_in_master.csv             (if mismatch, fatal)
#   out/logs/06_build_included_dataset.log.txt
###############################################################################

options(stringsAsFactors = FALSE)
options(warn = 1)
options(error = NULL)

cat("== EMD PIPELINE: STEP 6 (build included dataset) ==\n")

# --- Root check (accept any *.Rproj) ---
rproj_found <- list.files(pattern = "\\.Rproj$", ignore.case = TRUE)
if (length(rproj_found) == 0) stop("Você não está no root do projeto. getwd() = ", getwd())
cat("ROOT: ", normalizePath(getwd(), winslash = "/"), "\n", sep = "")
cat("RPROJ: ", rproj_found[1], "\n", sep = "")

# Folders
dir.create("out", showWarnings = FALSE)
dir.create("out/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("out/audit",  recursive = TRUE, showWarnings = FALSE)
dir.create("out/logs",   recursive = TRUE, showWarnings = FALSE)

# Log (keeps console output while writing to file)
log_path <- file.path("out", "logs", "06_build_included_dataset.log.txt")
sink(log_path, split = TRUE)
on.exit({ try(sink(), silent = TRUE) }, add = TRUE)
cat("LOG: ", normalizePath(log_path, winslash="/", mustWork = FALSE), "\n", sep = "")

# Packages
pkgs <- c("readr","dplyr","stringr","tibble","digest","openxlsx")
miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) install.packages(miss, dependencies = TRUE)

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(stringr)
  library(tibble)
  library(digest)
  library(openxlsx)
})

sha256_file <- function(path) digest::digest(path, algo = "sha256", file = TRUE)

master_path <- "out/02_master_deduped.csv"
ft_path     <- "data/decisions/20_full_text_screening.csv"

if (!file.exists(master_path)) stop("Missing: ", master_path, " (rode Step 2).")
if (!file.exists(ft_path))     stop("Missing: ", ft_path, " (rode Step 5).")

# --- helpers ---
norm_space <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  x <- str_replace_all(x, "[\r\n\t]+", " ")
  str_squish(x)
}

norm_yesno <- function(x){
  x <- tolower(trimws(as.character(x)))
  x[x==""] <- NA_character_
  dplyr::case_when(
    x %in% c("yes","y","true","t","1","sim","s") ~ "yes",
    x %in% c("no","n","false","f","0","nao","não") ~ "no",
    TRUE ~ NA_character_
  )
}

norm_incexc <- function(x){
  x <- tolower(trimws(as.character(x)))
  x[x==""] <- NA_character_
  dplyr::case_when(
    x %in% c("include","included","incluir","inclui","i","yes","y","sim","s","1") ~ "include",
    x %in% c("exclude","excluded","excluir","exclui","e","no","n","nao","não","0") ~ "exclude",
    TRUE ~ NA_character_
  )
}

has_snowball <- function(x) str_detect(tolower(ifelse(is.na(x),"",x)), "\\bsnowball\\b")

# derive a representative source_db when missing
derive_source_db <- function(sources) {
  s <- tolower(norm_space(sources))
  if (is.na(s) || s == "") return("unknown")
  # sources like "pubmed; embase; wos" -> take first token
  tok <- str_split(s, ";", simplify = TRUE)
  tok1 <- norm_space(tok[,1])
  ifelse(tok1 == "" | is.na(tok1), "unknown", tok1)
}

# Load as character to avoid coercion surprises
master <- readr::read_csv(master_path, show_col_types = FALSE, col_types = cols(.default = col_character()))
ft     <- readr::read_csv(ft_path,     show_col_types = FALSE, col_types = cols(.default = col_character()))

# Required columns check
need_master <- c("study_id","title","abstract","year","doi","pmid","journal","authors","cluster_n","sources","files")
need_ft     <- c("study_id","fulltext_retrieved","ft_decision","ft_reason","ft_notes")

for (cc in need_master) if (!cc %in% names(master)) master[[cc]] <- NA_character_
for (cc in need_ft)     if (!cc %in% names(ft))     stop("Full-text CSV missing column: ", cc)

# Ensure source_db exists or derive it
if (!("source_db" %in% names(master))) {
  master$source_db <- derive_source_db(master$sources)
  cat("NOTE: master had no source_db column; derived from sources.\n")
} else {
  master$source_db <- ifelse(is.na(master$source_db) | norm_space(master$source_db)=="",
                             derive_source_db(master$sources),
                             tolower(norm_space(master$source_db)))
}

# Normalize FT filters defensively
ft <- ft %>%
  mutate(
    study_id = as.character(study_id),
    fulltext_retrieved = norm_yesno(fulltext_retrieved),
    ft_decision        = norm_incexc(ft_decision),
    ft_reason          = ifelse(is.na(ft_reason), NA_character_, as.character(ft_reason)),
    ft_notes           = ifelse(is.na(ft_notes),  NA_character_, as.character(ft_notes))
  )

included_ids <- ft %>%
  filter(fulltext_retrieved == "yes", ft_decision == "include") %>%
  pull(study_id) %>%
  unique()

if (length(included_ids) == 0) stop("Nenhum estudo incluído encontrado (retrieved=yes & ft_decision=include).")

# Build included dataset (prefer master bibliographic fields; attach ft tags)
inc <- master %>%
  mutate(study_id = as.character(study_id)) %>%
  filter(study_id %in% included_ids) %>%
  left_join(
    ft %>%
      select(study_id, fulltext_retrieved, ft_decision, ft_reason, ft_notes,
             any_of(c("ft_reason_short","ft_reason_truncated","ft_notes_short","ft_notes_truncated"))),
    by = "study_id"
  ) %>%
  mutate(
    year = suppressWarnings(as.integer(year)),
    doi  = ifelse(is.na(doi), NA_character_, as.character(doi)),
    title = ifelse(is.na(title), NA_character_, norm_space(title)),
    abstract = ifelse(is.na(abstract), NA_character_, norm_space(abstract)),
    sources = ifelse(is.na(sources), NA_character_, as.character(sources)),
    has_snowball = has_snowball(sources),
    source_db = tolower(norm_space(source_db))
  ) %>%
  arrange(desc(year), title, study_id)

# Sanity check counts
n_inc_ft <- length(included_ids)
n_inc_master <- nrow(inc)
if (n_inc_master != n_inc_ft) {
  miss_ids <- setdiff(included_ids, inc$study_id)
  write_csv(tibble(study_id = miss_ids), "out/audit/06_missing_in_master.csv", na = "")
  stop(
    "Mismatch: full-text inclui ", n_inc_ft, " study_id, mas master retornou ", n_inc_master,
    "\nVeja: out/audit/06_missing_in_master.csv"
  )
}

# Outputs
out_csv  <- "out/10_included_studies.csv"
out_xlsx <- "out/10_included_studies.xlsx"

write_csv(inc, out_csv, na = "")

wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "included_studies")
openxlsx::writeData(wb, "included_studies", inc, withFilter = TRUE)
openxlsx::freezePane(wb, "included_studies", firstRow = TRUE)
openxlsx::saveWorkbook(wb, out_xlsx, overwrite = TRUE)

# Summaries
by_year <- inc %>% count(year, name = "n") %>% arrange(year)
write_csv(by_year, "out/tables/06_included_by_year.csv", na = "")

by_reason <- inc %>% count(ft_reason, name = "n") %>% arrange(desc(n), ft_reason)
write_csv(by_reason, "out/tables/06_included_by_ft_reason.csv", na = "")

# Notes can be high-cardinality; if short exists, use it; else use raw notes
notes_col <- if ("ft_notes_short" %in% names(inc)) "ft_notes_short" else "ft_notes"
tmp_notes <- inc[[notes_col]]
tmp_notes <- ifelse(is.na(tmp_notes), "", as.character(tmp_notes))
if (all(trimws(tmp_notes) == "")) {
  warning("ft_notes está completamente vazio; tabela 06_included_by_ft_notes.csv será vazia.")
  by_notes <- tibble(ft_notes_bucket = character(0), n = integer(0))
} else {
  by_notes <- inc %>% count(.data[[notes_col]], name = "n") %>% arrange(desc(n), .data[[notes_col]])
  names(by_notes)[1] <- "ft_notes_bucket"
}
write_csv(by_notes, "out/tables/06_included_by_ft_notes.csv", na = "")

# Source contribution
by_source <- inc %>% count(source_db, name = "n") %>% arrange(desc(n), source_db)
write_csv(by_source, "out/tables/06_included_by_source_db.csv", na = "")

# Snowball presence inside clusters
by_snow <- inc %>% count(has_snowball, name = "n") %>% arrange(desc(n))
write_csv(by_snow, "out/tables/06_included_by_has_snowball.csv", na = "")

# Audit
audit <- data.frame(
  timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
  master_path = master_path,
  master_sha256 = sha256_file(master_path),
  ft_path = ft_path,
  ft_sha256 = sha256_file(ft_path),
  out_csv = out_csv,
  out_csv_sha256 = sha256_file(out_csv),
  out_xlsx = out_xlsx,
  out_xlsx_sha256 = sha256_file(out_xlsx),
  included_n = nrow(inc),
  included_has_snowball_n = sum(inc$has_snowball, na.rm = TRUE),
  stringsAsFactors = FALSE
)
write.csv(audit, "out/audit/06_included_dataset_audit.csv", row.names = FALSE)

cat("\nINCLUDED DATASET SUMMARY\n")
cat("Included (full text): ", nrow(inc), "\n", sep = "")
cat("Included with snowball in cluster: ", sum(inc$has_snowball, na.rm=TRUE), "\n", sep="")
cat("Wrote: ", out_csv, "\n", sep = "")
cat("Wrote: ", out_xlsx, "\n", sep = "")
cat("Tables: out/tables/06_included_by_year.csv\n")
cat("        out/tables/06_included_by_ft_reason.csv\n")
cat("        out/tables/06_included_by_ft_notes.csv\n")
cat("        out/tables/06_included_by_source_db.csv\n")
cat("        out/tables/06_included_by_has_snowball.csv\n")
cat("Audit : out/audit/06_included_dataset_audit.csv\n")
cat("\nSTEP 6 FINALIZADO.\n")