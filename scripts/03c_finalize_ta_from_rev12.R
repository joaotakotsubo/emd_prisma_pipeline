###############################################################################
# scripts/03c_finalize_ta_from_rev12.R
# Step 3c — Deterministically compute ta_decision from REV_1 and REV_2
#
# Rules (deterministic):
# - If REV_1 == REV_2 (both include or both exclude): ta_decision = that value
# - If only one reviewer filled: ta_decision = filled value
# - If conflict (include vs exclude): ta_decision = include (sensitivity-first),
#   and ta_conflict = 1
#
# Also:
# - Normalizes REV_1/REV_2 to {include, exclude, NA}
# - Writes kappa summary to out/audit/ta_kappa_step3c.csv
# - Appends an audit row to out/audit/decisions_manifest.csv
# - Backs up the CSV before overwriting
###############################################################################

options(stringsAsFactors = FALSE)
options(warn = 1)
options(error = NULL)

cat("== EMD PIPELINE: STEP 3c (finalize TA from REV_1/REV_2) ==\n")

if (!file.exists("emd.Rproj")) stop("Você não está no root do projeto. getwd() = ", getwd())

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(stringr)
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

# --- required cols ---
if (!"study_id" %in% names(ta)) stop("Missing column: study_id")
if (!"REV_1" %in% names(ta)) ta$REV_1 <- ""
if (!"REV_2" %in% names(ta)) ta$REV_2 <- ""
if (!"ta_decision" %in% names(ta)) ta$ta_decision <- ""
if (!"ta_reason" %in% names(ta)) ta$ta_reason <- ""
if (!"ta_notes" %in% names(ta)) ta$ta_notes <- ""

# --- normalize decisions (deterministic mapping) ---
norm_dec <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x[x == ""] <- NA_character_
  
  dplyr::case_when(
    x %in% c("include","incluir","inclui","i","yes","y","sim","1","ok") ~ "include",
    x %in% c("exclude","excluir","exclui","e","no","n","nao","não","0") ~ "exclude",
    TRUE ~ NA_character_
  )
}

rev1_raw <- ta$REV_1
rev2_raw <- ta$REV_2

ta$REV_1 <- norm_dec(ta$REV_1)
ta$REV_2 <- norm_dec(ta$REV_2)

# Validate (only include/exclude/NA allowed after normalization)
bad1 <- sort(unique(ta$REV_1[!(is.na(ta$REV_1) | ta$REV_1 %in% c("include","exclude"))]))
bad2 <- sort(unique(ta$REV_2[!(is.na(ta$REV_2) | ta$REV_2 %in% c("include","exclude"))]))
if (length(bad1) || length(bad2)) stop("Internal normalization error (unexpected values).")

# --- preserve previous ta_decision before overwrite ---
if (!"ta_decision_prev" %in% names(ta)) ta$ta_decision_prev <- ""
ta$ta_decision_prev <- ifelse(is.na(ta$ta_decision_prev) | ta$ta_decision_prev == "",
                              as.character(ta$ta_decision),
                              as.character(ta$ta_decision_prev))

# --- compute deterministic final decision + conflict flag ---
ta <- ta %>%
  mutate(
    rev1 = REV_1,
    rev2 = REV_2,
    ta_conflict = dplyr::case_when(
      !is.na(rev1) & !is.na(rev2) & rev1 != rev2 ~ 1L,
      TRUE ~ 0L
    ),
    ta_decision = dplyr::case_when(
      is.na(rev1) & is.na(rev2) ~ NA_character_,
      is.na(rev1) & !is.na(rev2) ~ rev2,
      !is.na(rev1) & is.na(rev2) ~ rev1,
      !is.na(rev1) & !is.na(rev2) & rev1 == rev2 ~ rev1,
      !is.na(rev1) & !is.na(rev2) & rev1 != rev2 ~ "include",  # deterministic tie-break
      TRUE ~ NA_character_
    )
  ) %>%
  select(-rev1, -rev2)

# --- kappa (binary include/exclude), using rows where both reviewers filled ---
compute_kappa <- function(a, b) {
  ok <- !is.na(a) & !is.na(b)
  a <- a[ok]; b <- b[ok]
  if (length(a) == 0) return(list(n=0L, po=NA_real_, pe=NA_real_, kappa=NA_real_))
  
  # confusion counts
  ii <- sum(a=="include" & b=="include")
  ie <- sum(a=="include" & b=="exclude")
  ei <- sum(a=="exclude" & b=="include")
  ee <- sum(a=="exclude" & b=="exclude")
  n <- ii + ie + ei + ee
  
  po <- (ii + ee) / n
  pa_inc <- (ii + ie) / n
  pa_exc <- (ei + ee) / n
  pb_inc <- (ii + ei) / n
  pb_exc <- (ie + ee) / n
  pe <- (pa_inc * pb_inc) + (pa_exc * pb_exc)
  
  k <- ifelse((1 - pe) == 0, NA_real_, (po - pe) / (1 - pe))
  list(n=n, po=po, pe=pe, kappa=k, ii=ii, ie=ie, ei=ei, ee=ee)
}

k <- compute_kappa(ta$REV_1, ta$REV_2)

kappa_row <- data.frame(
  timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
  n_compared = k$n,
  observed_agreement = k$po,
  expected_agreement = k$pe,
  kappa = k$kappa,
  ii = ifelse(is.null(k$ii), NA_integer_, k$ii),
  ie = ifelse(is.null(k$ie), NA_integer_, k$ie),
  ei = ifelse(is.null(k$ei), NA_integer_, k$ei),
  ee = ifelse(is.null(k$ee), NA_integer_, k$ee),
  stringsAsFactors = FALSE
)

write.csv(kappa_row, "out/audit/ta_kappa_step3c.csv", row.names = FALSE)

# --- audit checkpoint (manifest row) ---
fi  <- file.info(ta_path)
sha_before <- digest::digest(file = ta_path, algo = "sha256")

# Write updated CSV (with desired column order preserved at the front if present)
# Keep A1..A6: REV_1, REV_2, TITLE, ABSTRACT, YEAR, DOI
front <- c("REV_1","REV_2","TITLE","ABSTRACT","YEAR","DOI")
front <- front[front %in% names(ta)]
rest  <- setdiff(names(ta), front)

ta <- ta[, c(front, rest)]

readr::write_csv(ta, ta_path)

fi2 <- file.info(ta_path)
sha_after <- digest::digest(file = ta_path, algo = "sha256")

n_inc <- sum(ta$ta_decision == "include", na.rm = TRUE)
n_exc <- sum(ta$ta_decision == "exclude", na.rm = TRUE)
n_blank <- sum(is.na(ta$ta_decision) | trimws(as.character(ta$ta_decision)) == "")
n_conf <- sum(ta$ta_conflict == 1L, na.rm = TRUE)

audit_row <- data.frame(
  timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
  stage = "title_abstract_finalize_rev12",
  file = ta_path,
  bytes_before = as.numeric(fi$size),
  sha256_before = sha_before,
  bytes_after = as.numeric(fi2$size),
  sha256_after = sha_after,
  n_rows = nrow(ta),
  ta_include = n_inc,
  ta_exclude = n_exc,
  ta_blank = n_blank,
  ta_conflict = n_conf,
  kappa_n = k$n,
  kappa = k$kappa,
  stringsAsFactors = FALSE
)

audit_path <- "out/audit/decisions_manifest.csv"
if (!file.exists(audit_path)) {
  write.csv(audit_row, audit_path, row.names = FALSE)
} else {
  write.table(audit_row, audit_path, sep = ",", row.names = FALSE, col.names = FALSE,
              append = TRUE, qmethod = "double")
}

cat("OK: finalized ta_decision from REV_1/REV_2\n")
cat("Backup:", bk, "\n")
cat("Kappa file: out/audit/ta_kappa_step3c.csv\n")
cat(sprintf("Final counts: include=%d exclude=%d blank=%d conflict=%d\n", n_inc, n_exc, n_blank, n_conf))
cat(sprintf("Kappa (n=%d): %s\n", k$n, format(k$kappa, digits = 4)))
cat("Now run: source('scripts/03_screening_prisma.R') to refresh PRISMA + full-text template.\n")
