###############################################################################
# scripts/02_dedupe.R
# Step 2 — Deterministic deduplication (audit-ready) [STUDY-LEVEL UNION CLUSTERING]
#
# Key design:
#   - Generate keys: doi, pmid, title+year, title-only
#   - Union clusters on: DOI / PMID / title+year
#   - Title-only union is CONSERVATIVE:
#       * Only records flagged "unsafe" may participate in title-only unions
#         unsafe := missing year OR missing BOTH DOI+PMID
#       This prevents broad false merges.
#
# Outputs:
#   out/02_master_deduped.csv
#   out/03_removed_duplicates.csv
#   out/04_cluster_audit.csv
#   out/qc/02_flags_for_manual_check.csv
#   out/prisma/06_prisma_identification.csv
#   out/prisma/prisma_fill_values_for_docx.csv
#
# Also creates/overwrites (clean-room):
#   data/decisions/10_title_abstract_screening.csv  (REV_1/REV_2 empty)
###############################################################################

options(stringsAsFactors = FALSE)
options(warn = 1)
options(error = NULL)

cat("== EMD PIPELINE: STEP 2 (dedupe) ==\n")

# --------------------------- 0) Root / prerequisites --------------------------
rproj_candidates <- list.files(pattern = "\\.Rproj$", ignore.case = TRUE)
rproj_found <- rproj_candidates[file.exists(rproj_candidates)]
if (length(rproj_found) == 0) stop("Você não está no root do projeto. getwd() = ", getwd())
cat("ROOT: ", normalizePath(getwd(), winslash = "/"), "\n", sep = "")
cat("RPROJ: ", rproj_found[1], "\n", sep = "")

if (!file.exists("out/01_all_raw_import.csv")) {
  stop("Missing: out/01_all_raw_import.csv (rode Step 1).")
}

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(readr)
  library(tibble)
  library(digest)
  library(stringi)
})

dir.create("out", showWarnings = FALSE)
dir.create("out/prisma", recursive = TRUE, showWarnings = FALSE)
dir.create("out/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("out/qc", recursive = TRUE, showWarnings = FALSE)
dir.create("data/decisions", recursive = TRUE, showWarnings = FALSE)

# --------------------------- 1) Helpers --------------------------------------
norm_space <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  x <- str_replace_all(x, "[\r\n\t]+", " ")
  str_squish(x)
}
strip_accents <- function(x) stringi::stri_trans_general(norm_space(x), "Latin-ASCII")

norm_title <- function(x) {
  x <- tolower(strip_accents(x))
  x <- str_replace_all(x, "[^a-z0-9 ]", " ")
  str_squish(x)
}

norm_doi <- function(x) {
  x <- tolower(strip_accents(x))
  x <- str_replace_all(x, "(^doi:\\s*|^https?://(dx\\.)?doi\\.org/)", "")
  doi <- str_extract(x, "10\\.[0-9]{4,9}/[^\\s;>]+")
  doi <- str_replace_all(doi, "[\\.,;\\)\\]]+$", "")
  ifelse(is.na(doi), "", doi)
}

norm_pmid_chr <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  x <- trimws(x)
  x <- sub("\\.0+$", "", x)
  x <- gsub("[^0-9]", "", x)
  x[x == ""] <- NA_character_
  x
}

safe_chr <- function(x) ifelse(is.na(x), "", as.character(x))

mk_study_key <- function(doi, pmid, title_n, year) {
  doi_n <- norm_doi(doi)
  pmid_n <- norm_pmid_chr(pmid)
  y <- suppressWarnings(as.integer(year))
  ty <- ifelse(!is.na(title_n) & title_n != "" & !is.na(y), paste0(title_n, ":", y), NA_character_)
  t  <- ifelse(!is.na(title_n) & title_n != "", title_n, NA_character_)
  
  ifelse(!is.na(doi_n) & doi_n != "", paste0("doi:", doi_n),
         ifelse(!is.na(pmid_n),            paste0("pmid:", pmid_n),
                ifelse(!is.na(ty),                paste0("ty:", ty),
                       ifelse(!is.na(t),                 paste0("t:",  t), NA_character_))))
}

# --------------------------- 2) Load + normalize -----------------------------
all_raw <- readr::read_csv(
  "out/01_all_raw_import.csv",
  show_col_types = FALSE,
  col_types = readr::cols(.default = readr::col_character())
)

need_cols <- c("source_db","source_file","title","year","doi","pmid","journal","authors","abstract")
for (cc in need_cols) if (!cc %in% names(all_raw)) all_raw[[cc]] <- NA_character_

all_raw <- all_raw %>%
  mutate(
    source_db = tolower(norm_space(source_db)),
    source_file = norm_space(source_file),
    title    = ifelse(is.na(title), NA_character_, norm_space(title)),
    journal  = ifelse(is.na(journal), NA_character_, norm_space(journal)),
    authors  = ifelse(is.na(authors), NA_character_, norm_space(authors)),
    abstract = ifelse(is.na(abstract), NA_character_, norm_space(abstract)),
    year = suppressWarnings(as.integer(year)),
    doi  = ifelse(is.na(doi), NA_character_, norm_doi(doi)),
    pmid = norm_pmid_chr(pmid) # keep as character for stability
  )

if (!("row_in_import" %in% names(all_raw))) all_raw <- all_raw %>% mutate(row_in_import = row_number())

# record_uuid deterministic + stable
if (!("record_uuid" %in% names(all_raw))) {
  all_raw <- all_raw %>%
    mutate(
      record_uuid = vapply(
        paste0(
          safe_chr(source_db), "|", safe_chr(source_file), "|", safe_chr(row_in_import), "|",
          safe_chr(doi), "|", safe_chr(pmid), "|", safe_chr(title), "|", safe_chr(year)
        ),
        digest, character(1), algo = "sha1"
      )
    )
}

all_raw <- all_raw %>%
  mutate(
    title_n = ifelse(is.na(title), "", norm_title(title)),
    doi_n   = ifelse(is.na(doi), "", norm_doi(doi)),
    
    has_doi   = as.integer(!is.na(doi) & doi != ""),
    has_pmid  = as.integer(!is.na(pmid)),
    has_year  = as.integer(!is.na(year)),
    has_title = as.integer(!is.na(title) & title != ""),
    has_abs   = as.integer(!is.na(abstract) & abstract != ""),
    has_journal = as.integer(!is.na(journal) & journal != ""),
    has_authors = as.integer(!is.na(authors) & authors != ""),
    
    key_doi  = ifelse(has_doi == 1L, paste0("doi:", doi_n), NA_character_),
    key_pmid = ifelse(has_pmid == 1L, paste0("pmid:", pmid), NA_character_),
    key_ty   = ifelse(has_title == 1L & has_year == 1L, paste0("ty:", title_n, ":", as.character(year)), NA_character_),
    key_t    = ifelse(has_title == 1L, paste0("t:", title_n), NA_character_),
    
    record_id = record_uuid
  )

# --------------------------- 3) Build key table + gating ----------------------
# unsafe := missing year OR missing BOTH doi+pmid
unsafe <- (all_raw$has_year == 0L) | ((all_raw$has_doi == 0L) & (all_raw$has_pmid == 0L))

keys_long <- bind_rows(
  all_raw %>% select(record_id, key = key_doi)  %>% mutate(kind = "doi",  t_gate = FALSE),
  all_raw %>% select(record_id, key = key_pmid) %>% mutate(kind = "pmid", t_gate = FALSE),
  all_raw %>% select(record_id, key = key_ty)   %>% mutate(kind = "ty",   t_gate = FALSE),
  all_raw %>% select(record_id, key = key_t)    %>% mutate(kind = "t",    t_gate = unsafe)
) %>%
  filter(!is.na(key) & key != "") %>%
  distinct(record_id, key, kind, t_gate)

# Conservative title-only unions:
# keep title-only keys only for unsafe records
keys_long2 <- keys_long %>%
  filter(kind != "t" | t_gate == TRUE)

# Deterministic ordering to avoid any dependence on internal ordering
keys_long2 <- keys_long2 %>%
  arrange(key, record_id, kind)

# --------------------------- 4) Union-Find (DSU) ------------------------------
ids <- sort(unique(all_raw$record_id))
parent <- setNames(ids, ids)

find_root <- function(x) {
  while (parent[[x]] != x) {
    parent[[x]] <<- parent[[ parent[[x]] ]]
    x <- parent[[x]]
  }
  x
}
union_set <- function(a, b) {
  ra <- find_root(a); rb <- find_root(b)
  if (ra != rb) parent[[rb]] <<- ra
}

key_groups <- keys_long2 %>%
  group_by(key) %>%
  summarise(ids = list(sort(unique(record_id))), .groups = "drop") %>%
  arrange(key)

for (i in seq_len(nrow(key_groups))) {
  v <- key_groups$ids[[i]]
  if (length(v) >= 2L) {
    base <- v[[1]]
    for (j in 2:length(v)) union_set(base, v[[j]])
  }
}

root_map <- tibble(record_id = ids) %>%
  mutate(cluster_root = vapply(record_id, find_root, character(1)))

all_raw <- all_raw %>%
  left_join(root_map, by = "record_id") %>%
  mutate(study_id = vapply(cluster_root, digest, character(1), algo = "sha1"))

# --------------------------- 5) Cluster meta ---------------------------------
cluster_meta <- all_raw %>%
  group_by(study_id) %>%
  summarise(
    cluster_n = n(),
    sources = paste(sort(unique(source_db)), collapse = "; "),
    files   = paste(sort(unique(source_file)), collapse = "; "),
    .groups = "drop"
  ) %>%
  mutate(
    sources = tolower(str_trim(ifelse(is.na(sources), "", sources))),
    has_snowball = str_detect(sources, "\\bsnowball\\b")
  )

all_raw <- all_raw %>% left_join(cluster_meta, by = "study_id")

# --------------------------- 6) Deterministic retention -----------------------
src_rank_map <- c(pubmed=1L, embase=2L, wos=3L, scopus=4L, scielo=5L, snowball=6L)

all_raw <- all_raw %>%
  mutate(
    src_rank = ifelse(source_db %in% names(src_rank_map), unname(src_rank_map[source_db]), 9L),
    completeness = (has_doi + has_pmid + has_year + has_title + has_journal + has_authors + has_abs),
    score = (has_doi*1000L) + (has_pmid*300L) + (completeness*10L) + (20L - pmin(src_rank, 20L))
  )

kept <- all_raw %>%
  group_by(study_id) %>%
  arrange(desc(score), src_rank, source_db, source_file, row_in_import) %>%
  slice(1) %>%
  ungroup()

removed <- all_raw %>%
  anti_join(kept %>% select(record_uuid), by = "record_uuid") %>%
  mutate(removal_reason = "dedupe_cluster_duplicate")

kept <- kept %>%
  mutate(
    study_key = mk_study_key(doi, pmid, title_n, year),
    key_type = case_when(
      str_starts(study_key, "doi:")  ~ "doi",
      str_starts(study_key, "pmid:") ~ "pmid",
      str_starts(study_key, "ty:")   ~ "title_year",
      str_starts(study_key, "t:")    ~ "title_only",
      TRUE ~ "row_fallback"
    )
  )

# --------------------------- 7) QC -------------------------------------------
dup_doi <- kept %>% filter(!is.na(doi) & doi != "") %>% count(doi) %>% filter(n > 1)
dup_pmid <- kept %>% filter(!is.na(pmid)) %>% count(pmid) %>% filter(n > 1)

if (nrow(dup_doi) > 0) { write_csv(dup_doi, "out/qc/02_qc_dup_doi_in_kept.csv"); stop("QC failed: duplicate DOI in kept.") }
if (nrow(dup_pmid) > 0) { write_csv(dup_pmid, "out/qc/02_qc_dup_pmid_in_kept.csv"); stop("QC failed: duplicate PMID in kept.") }

bad_title_pat <- regex("^(ecollection|ahead of print|epub|online ahead|in press|\\d{4}\\.?$)", ignore_case = TRUE)
flags <- kept %>%
  mutate(
    flag_bad_title = str_detect(str_trim(title), bad_title_pat),
    flag_missing_year = is.na(as.integer(year)),
    flag_missing_id = (is.na(doi) | doi=="") & is.na(pmid)
  ) %>%
  filter(flag_bad_title | flag_missing_year | flag_missing_id) %>%
  select(source_db, source_file, title, year, doi, pmid, study_id, study_key,
         flag_bad_title, flag_missing_year, flag_missing_id)

cluster_audit <- cluster_meta %>%
  arrange(desc(cluster_n), study_id)

# --------------------------- 8) Write outputs --------------------------------
write_csv(kept,          "out/02_master_deduped.csv", na = "")
write_csv(removed,       "out/03_removed_duplicates.csv", na = "")
write_csv(cluster_audit, "out/04_cluster_audit.csv", na = "")
write_csv(flags,         "out/qc/02_flags_for_manual_check.csv", na = "")

keytype_summary <- bind_rows(
  kept    %>% mutate(set="kept")    %>% select(set, key_type),
  removed %>% mutate(set="removed", key_type = NA_character_) %>% select(set, key_type)
) %>%
  count(set, key_type, name="n") %>%
  arrange(set, desc(n))
write_csv(keytype_summary, "out/tables/02_keytype_summary.csv", na="")

year_summary <- kept %>%
  mutate(year = suppressWarnings(as.integer(year))) %>%
  count(year, name="n") %>%
  arrange(year)
write_csv(year_summary, "out/tables/02_year_distribution_kept.csv", na="")

# --------------------------- 9) PRISMA identification -------------------------
all_src <- tolower(str_trim(ifelse(is.na(all_raw$source_db), "", all_raw$source_db)))
n_total_ident <- nrow(all_raw)
n_other_ident <- sum(all_src == "snowball", na.rm = TRUE)
n_db_ident    <- n_total_ident - n_other_ident

prisma_ident <- tibble(
  n_records_identified_databases      = n_db_ident,
  n_records_identified_other_methods  = n_other_ident,
  n_duplicates_removed                = nrow(removed),
  n_records_after_dedup               = nrow(kept)
)
write_csv(prisma_ident, "out/prisma/06_prisma_identification.csv", na = "")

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
    "Studies included in review (n = )"
  ),
  value = c(
    n_db_ident,
    n_other_ident,
    0L,
    nrow(removed),
    0L,
    0L,
    nrow(kept),
    NA_integer_,
    NA_integer_,
    NA_integer_,
    NA_integer_,
    NA_integer_
  )
)
write_csv(prisma_fill, "out/prisma/prisma_fill_values_for_docx.csv", na = "")

# --------------------------- 10) NO-CARRYOVER: create TA dual template --------
ta_path <- "data/decisions/10_title_abstract_screening.csv"
if (file.exists(ta_path)) {
  bk <- paste0("data/decisions/10_title_abstract_screening.BAK_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
  file.copy(ta_path, bk, overwrite = TRUE)
  cat("NOTE: existing TA file backed up -> ", bk, "\n", sep = "")
}

ta_template <- kept %>%
  transmute(
    study_id,
    REV_1 = "",
    REV_2 = "",
    TITLE    = title,
    ABSTRACT = abstract,
    YEAR     = year,
    DOI      = doi,
    PMID     = pmid,
    journal, authors,
    cluster_n, sources, files,
    ta_decision = "",
    ta_conflict = "",
    ta_reason   = "",
    ta_notes    = ""
  )
write_csv(ta_template, ta_path, na = "")
cat("Wrote fresh dual-review TA template: ", ta_path, "\n", sep = "")

# --------------------------- 11) Summary -------------------------------------
cat("\nDEDUPE SUMMARY\n")
cat("Retrieved total:     ", nrow(all_raw), "\n", sep="")
cat("Unique after dedupe: ", nrow(kept), "\n", sep="")
cat("Duplicates removed:  ", nrow(removed), "\n", sep="")
cat("Snowball clusters:   ", sum(kept$has_snowball, na.rm=TRUE), "\n", sep="")
cat("Wrote: out/02_master_deduped.csv\n")
cat("      out/03_removed_duplicates.csv\n")
cat("      out/04_cluster_audit.csv\n")
cat("      out/qc/02_flags_for_manual_check.csv\n")
cat("      data/decisions/10_title_abstract_screening.csv\n")
cat("\nSTEP 2 FINALIZADO COM SUCESSO.\n")