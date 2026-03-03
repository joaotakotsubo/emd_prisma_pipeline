###############################################################################
# scripts/03e_apply_adjudication_to_master.R
# Step 3e — Apply REV_Decision (adjudication) to master and compute ta_decision
#
# Inputs:
#   data/decisions/10_title_abstract_screening_REV1_FILLED_v8.xlsx
#   data/decisions/11_ta_adjudication.xlsx
#
# Outputs:
#   data/decisions/10_title_abstract_screening.csv          (canonical for pipeline)
#   data/decisions/10_title_abstract_screening_consensus.xlsx
#   out/audit/03e_apply_adjudication_audit.csv
#   out/audit/03e_unresolved.csv
#
# STRICT = TRUE: script stops if any ta_decision remains NA after applying consensus
###############################################################################

options(stringsAsFactors = FALSE)
options(warn = 1)
options(error = NULL)

cat("== STEP 3e (apply adjudication to master) ==\n")
if (!file.exists("emd.Rproj")) stop("Você não está no root do projeto. getwd() = ", getwd())

STRICT <- TRUE

dir.create("out/audit", recursive = TRUE, showWarnings = FALSE)
dir.create("data/decisions", recursive = TRUE, showWarnings = FALSE)

# Packages
pkgs <- c("readxl","openxlsx","dplyr","stringr","readr","digest")
miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) install.packages(miss, dependencies = TRUE)

suppressPackageStartupMessages({
  library(readxl); library(openxlsx)
  library(dplyr); library(stringr); library(readr); library(digest)
})

master_xlsx <- "data/decisions/10_title_abstract_screening_REV1_FILLED_v8.xlsx"
adj_xlsx    <- "data/decisions/11_ta_adjudication.xlsx"

if (!file.exists(master_xlsx)) stop("Missing: ", master_xlsx)
if (!file.exists(adj_xlsx)) stop("Missing: ", adj_xlsx)

sha256_file <- function(path) digest(path, algo="sha256", file=TRUE)

norm_dec3 <- function(v, allow_dup = FALSE) {
  v <- toupper(trimws(as.character(v)))
  v[v == ""] <- NA_character_
  if (allow_dup) {
    dplyr::case_when(
      v %in% c("INCLUDE") ~ "INCLUDE",
      v %in% c("EXCLUDE") ~ "EXCLUDE",
      v %in% c("DUPLICATED") ~ "DUPLICATED",
      TRUE ~ NA_character_
    )
  } else {
    dplyr::case_when(
      v %in% c("INCLUDE") ~ "INCLUDE",
      v %in% c("EXCLUDE") ~ "EXCLUDE",
      TRUE ~ NA_character_
    )
  }
}

# --- Read master ---
m <- readxl::read_excel(master_xlsx, sheet=1, .name_repair="minimal")
m <- as.data.frame(m, stringsAsFactors = FALSE)

need <- c("REV_1","REV_2","REV_Decision","TITLE","ABSTRACT","YEAR","DOI","study_id","pmid",
          "journal","authors","cluster_n","sources","files","ta_decision","ta_reason","ta_notes")
for (cc in need) if (!cc %in% names(m)) m[[cc]] <- NA

# Preserve raw reviewer fields
m$REV_1_raw <- trimws(as.character(m$REV_1))
m$REV_2_raw <- trimws(as.character(m$REV_2))

# Normalize
m$REV_1_n <- norm_dec3(m$REV_1, allow_dup = TRUE)
m$REV_2_n <- norm_dec3(m$REV_2, allow_dup = TRUE)

# --- Read adjudication ---
a <- readxl::read_excel(adj_xlsx, sheet=1, .name_repair="minimal")
a <- as.data.frame(a, stringsAsFactors = FALSE)

if (!("study_id" %in% names(a))) stop("Adjudication file missing study_id")
if (!("REV_Decision" %in% names(a))) stop("Adjudication file missing REV_Decision")

a$REV_Decision_n <- norm_dec3(a$REV_Decision, allow_dup = FALSE)

# Map only needed columns back
a_map <- a %>%
  transmute(
    study_id = as.character(study_id),
    REV_Decision_n = REV_Decision_n,
    ta_reason_adj = if ("ta_reason" %in% names(a)) as.character(a$ta_reason) else NA_character_,
    ta_notes_adj  = if ("ta_notes"  %in% names(a)) as.character(a$ta_notes)  else NA_character_
  )

# --- Merge adjudication onto master ---
m2 <- m %>%
  mutate(study_id = as.character(study_id)) %>%
  left_join(a_map, by="study_id")

# Apply adjudicated reason/notes only if blank in master
m2$ta_reason <- ifelse(is.na(m2$ta_reason) | trimws(as.character(m2$ta_reason))=="",
                       m2$ta_reason_adj, m2$ta_reason)
m2$ta_notes  <- ifelse(is.na(m2$ta_notes)  | trimws(as.character(m2$ta_notes))=="",
                       m2$ta_notes_adj,  m2$ta_notes)

# Determine final decision:
# Priority:
#  1) any DUPLICATED flag -> EXCLUDE (duplicate_post_dedupe)
#  2) adjudicated REV_Decision_n
#  3) agreement REV_1_n == REV_2_n (include/exclude)
#  4) if only one reviewer filled validly -> that value
#  5) else unresolved (NA)
m2 <- m2 %>%
  mutate(
    dup_flag = ifelse(REV_1_n=="DUPLICATED" | REV_2_n=="DUPLICATED", 1L, 0L),
    ta_conflict = ifelse(REV_1_n %in% c("INCLUDE","EXCLUDE") &
                           REV_2_n %in% c("INCLUDE","EXCLUDE") &
                           REV_1_n != REV_2_n, 1L, 0L),
    
    final_up = case_when(
      dup_flag == 1L ~ "EXCLUDE",
      !is.na(REV_Decision_n) ~ REV_Decision_n,
      !is.na(REV_1_n) & !is.na(REV_2_n) & REV_1_n==REV_2_n & REV_1_n %in% c("INCLUDE","EXCLUDE") ~ REV_1_n,
      !is.na(REV_1_n) & is.na(REV_2_n) & REV_1_n %in% c("INCLUDE","EXCLUDE") ~ REV_1_n,
      is.na(REV_1_n) & !is.na(REV_2_n) & REV_2_n %in% c("INCLUDE","EXCLUDE") ~ REV_2_n,
      TRUE ~ NA_character_
    ),
    
    ta_decision = ifelse(is.na(final_up), NA_character_, tolower(final_up))
  )

# auto reason for duplicates if empty
m2$ta_reason <- ifelse(m2$dup_flag==1L & (is.na(m2$ta_reason) | trimws(as.character(m2$ta_reason))==""),
                       "duplicate_post_dedupe", m2$ta_reason)

# write unresolved for inspection
unresolved <- m2 %>% filter(is.na(ta_decision) | trimws(as.character(ta_decision))=="") %>%
  select(study_id, REV_1_raw, REV_2_raw, REV_1_n, REV_2_n, REV_Decision_n, TITLE)
write.csv(unresolved, "out/audit/03e_unresolved.csv", row.names = FALSE)

if (STRICT && nrow(unresolved) > 0) {
  stop("Ainda há linhas sem decisão final (ta_decision). n = ", nrow(unresolved),
       "\nVeja: out/audit/03e_unresolved.csv e preencha REV_Decision no 11_ta_adjudication.xlsx.")
}

# --- Output column order (front) ---
front <- c("REV_1","REV_2","REV_Decision","TITLE","ABSTRACT","YEAR","DOI")
front <- front[front %in% names(m2)]
rest <- setdiff(names(m2), front)

# Make REV_Decision column reflect the adjudicated value (INCLUDE/EXCLUDE) where present
m2$REV_Decision <- ifelse(is.na(m2$REV_Decision_n), m2$REV_Decision, m2$REV_Decision_n)

m_out <- m2[, c(front, rest), drop=FALSE]

# Backup previous canonical CSV if exists
out_csv <- "data/decisions/10_title_abstract_screening.csv"
if (file.exists(out_csv)) {
  bk <- paste0("data/decisions/10_title_abstract_screening.BAK_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
  file.copy(out_csv, bk, overwrite = TRUE)
}

readr::write_csv(m_out, out_csv)

# Write a consensus XLSX for editing/viewing
out_xlsx <- "data/decisions/10_title_abstract_screening_consensus.xlsx"
wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "TA_screening")
openxlsx::writeData(wb, "TA_screening", m_out)

# Dropdowns (optional UI)
if ("REV_2" %in% names(m_out)) {
  c2 <- which(names(m_out)=="REV_2")
  openxlsx::dataValidation(wb, "TA_screening", cols=c2, rows=2:(nrow(m_out)+1),
                           type="list", value='"INCLUDE,EXCLUDE,DUPLICATED"', allowBlank=TRUE)
}
if ("REV_Decision" %in% names(m_out)) {
  c3 <- which(names(m_out)=="REV_Decision")
  openxlsx::dataValidation(wb, "TA_screening", cols=c3, rows=2:(nrow(m_out)+1),
                           type="list", value='"INCLUDE,EXCLUDE"', allowBlank=TRUE)
}

openxlsx::freezePane(wb, "TA_screening", firstRow=TRUE)
openxlsx::saveWorkbook(wb, out_xlsx, overwrite=TRUE)

# Audit summary
audit <- data.frame(
  timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
  master_xlsx = master_xlsx,
  master_sha256 = sha256_file(master_xlsx),
  adj_xlsx = adj_xlsx,
  adj_sha256 = sha256_file(adj_xlsx),
  out_csv = out_csv,
  out_csv_sha256 = sha256_file(out_csv),
  n_rows = nrow(m_out),
  include_n = sum(m_out$ta_decision=="include", na.rm=TRUE),
  exclude_n = sum(m_out$ta_decision=="exclude", na.rm=TRUE),
  conflict_n = sum(m_out$ta_conflict==1L, na.rm=TRUE),
  dup_flag_n = sum(m_out$dup_flag==1L, na.rm=TRUE),
  unresolved_n = nrow(unresolved),
  stringsAsFactors = FALSE
)

write.csv(audit, "out/audit/03e_apply_adjudication_audit.csv", row.names = FALSE)

cat("OK: consenso aplicado.\n")
print(audit)
cat("\nPróximo passo: source('scripts/03_screening_prisma.R')\n")
