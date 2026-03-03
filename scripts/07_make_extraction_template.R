###############################################################################
# scripts/07_make_extraction_template.R
# Step 7 — Create data extraction template for INCLUDED studies (audit-ready)
# MODERNIZED (NO-CARRYOVER; Excel-safe; includes Table_S1-style sheet)
#
# Reads:
#   out/10_included_studies.csv
#
# Writes:
#   data/extraction/30_data_extraction_template.xlsx
#   data/extraction/30_data_extraction_template.csv
#   out/audit/07_extraction_template_audit.csv
#   out/logs/07_make_extraction_template.log.txt
#
# Notes:
# - Does NOT change prior decisions.
# - Creates:
#     (1) extraction sheet (Excel-safe, with dropdowns)
#     (2) codebook
#     (3) lists (for validation sources)
#     (4) Table_S1_EN (structure similar to your Table S1 model)
###############################################################################

options(stringsAsFactors = FALSE)
options(warn = 1)
options(error = NULL)

cat("== EMD PIPELINE: STEP 7 (make extraction template) ==\n")

# --- Root check (accept any *.Rproj) ---
rproj_found <- list.files(pattern = "\\.Rproj$", ignore.case = TRUE)
if (length(rproj_found) == 0) stop("Você não está no root do projeto. getwd() = ", getwd())
cat("ROOT: ", normalizePath(getwd(), winslash = "/"), "\n", sep = "")
cat("RPROJ: ", rproj_found[1], "\n", sep = "")

dir.create("data/extraction", recursive = TRUE, showWarnings = FALSE)
dir.create("out/audit",       recursive = TRUE, showWarnings = FALSE)
dir.create("out/logs",        recursive = TRUE, showWarnings = FALSE)

# Log
log_path <- file.path("out", "logs", "07_make_extraction_template.log.txt")
sink(log_path, split = TRUE)
on.exit({ try(sink(), silent = TRUE) }, add = TRUE)
cat("LOG: ", normalizePath(log_path, winslash="/", mustWork = FALSE), "\n", sep = "")

pkgs <- c("readr","dplyr","stringr","tibble","digest","openxlsx")
miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) install.packages(miss, dependencies = TRUE)

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tibble)
  library(digest); library(openxlsx)
})

sha256_file <- function(path) digest::digest(path, algo="sha256", file=TRUE)

in_path <- "out/10_included_studies.csv"
if (!file.exists(in_path)) stop("Missing: ", in_path, " (rode Step 6).")

inc <- readr::read_csv(
  in_path,
  show_col_types = FALSE,
  col_types = readr::cols(.default = readr::col_character())
)

# --------------------------- helpers ------------------------------------------
norm_space <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  x <- str_replace_all(x, "[\r\n\t]+", " ")
  str_squish(x)
}
has_snowball <- function(x) str_detect(tolower(ifelse(is.na(x),"",x)), "\\bsnowball\\b")

# Excel cell limit guard (32767 chars)
excel_limit <- 32767L
clip_excel <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  too <- nchar(x, type="chars", allowNA=FALSE) > excel_limit
  x2 <- ifelse(too, substr(x, 1, excel_limit), x)
  list(value=x2, truncated=too)
}

# Defensive: ensure core cols exist
core <- c("study_id","title","abstract","year","doi","pmid","journal","authors",
          "cluster_n","sources","files","source_db","ft_reason","ft_notes",
          "ft_reason_short","ft_reason_truncated","ft_notes_short","ft_notes_truncated","has_snowball")
for (cc in core) if (!cc %in% names(inc)) inc[[cc]] <- NA_character_

inc <- inc %>%
  mutate(
    study_id = as.character(study_id),
    year_i = suppressWarnings(as.integer(year)),
    title = ifelse(is.na(title), "", norm_space(title)),
    abstract = ifelse(is.na(abstract), "", norm_space(abstract)),
    ft_reason = ifelse(is.na(ft_reason), "", as.character(ft_reason)),
    ft_notes  = ifelse(is.na(ft_notes),  "", norm_space(ft_notes)),
    sources   = ifelse(is.na(sources), "", as.character(sources)),
    source_db = tolower(norm_space(ifelse(is.na(source_db), "", source_db))),
    has_snowball = ifelse(
      is.na(has_snowball) | has_snowball == "",
      as.character(has_snowball(sources)),
      as.character(tolower(trimws(as.character(has_snowball))) %in% c("true","t","1","yes","y"))
    )
  ) %>%
  arrange(desc(year_i), title, study_id) %>%
  select(-year_i)

# Excel-safe text fields
ct <- clip_excel(inc$title)
ca <- clip_excel(inc$abstract)
inc$title_xlsx <- ct$value
inc$abstract_xlsx <- ca$value
inc$title_truncated_xlsx <- as.integer(ct$truncated)
inc$abstract_truncated_xlsx <- as.integer(ca$truncated)

# --------------------------- Extraction sheet ---------------------------------
extract <- inc %>%
  transmute(
    # Read-only provenance/bibliography (Excel-safe)
    study_id,
    year,
    doi,
    pmid,
    journal,
    authors,
    source_db,
    sources,
    files,
    has_snowball,
    
    title_xlsx,
    abstract_xlsx,
    title_truncated_xlsx,
    abstract_truncated_xlsx,
    
    ft_reason,
    ft_reason_short,
    ft_reason_truncated,
    ft_notes,
    ft_notes_short,
    ft_notes_truncated,
    
    # Data extraction (fill manually)
    study_design = "",              # dropdown
    population_occupation = "",      # free text
    setting = "",                   # dropdown
    country = "",                   # free text
    sample_size_n = "",             # numeric as text
    body_region = "",               # dropdown
    condition_wmsd = "",            # free text
    comparator_reference = "",      # dropdown
    irt_device = "",                # free text
    protocol_key_points = "",       # free text
    multimodal_components = "",     # dropdown
    outcomes_measures = "",         # free text
    key_findings = "",              # free text
    limitations_bias_notes = "",    # free text
    include_in_main_narrative = ""  # dropdown yes/no
  )

# --------------------------- Controlled vocab ---------------------------------
vals_study_design <- c(
  "cross_sectional","case_control","cohort","before_after",
  "randomized_trial","nonrandomized_trial","method_validation",
  "case_series","case_report","other"
)
vals_setting <- c("workplace","lab","clinical","mixed","not_reported")
vals_body_region <- c("neck","shoulder","elbow","wrist_hand","low_back","hip","knee","ankle_foot","multi","not_reported")
vals_comparator <- c("none","clinical_exam","questionnaire_scale","emg","ultrasound","mri_ct","xray","dynamometry","nerve_conduction","other")
vals_multimodal <- c("none","emg","dynamometry","ultrasound","questionnaire_scale","biomarkers","other")
vals_yesno <- c("yes","no")

vals_ft_reason <- sort(unique(inc$ft_reason[inc$ft_reason != ""]))
if (length(vals_ft_reason) == 0) vals_ft_reason <- c("unspecified")

codebook <- tibble::tibble(
  field = c(
    "study_design","setting","body_region","comparator_reference","multimodal_components","include_in_main_narrative",
    "sample_size_n","population_occupation","country","condition_wmsd","irt_device","protocol_key_points",
    "outcomes_measures","key_findings","limitations_bias_notes",
    "ft_reason","ft_notes","has_snowball",
    "title_xlsx","abstract_xlsx","title_truncated_xlsx","abstract_truncated_xlsx"
  ),
  field_type = c(
    "dropdown","dropdown","dropdown","dropdown","dropdown","dropdown",
    "numeric_text","free_text","free_text","free_text","free_text","free_text",
    "free_text","free_text","free_text",
    "derived_label","free_text","derived_boolean",
    "read_only","read_only","derived_flag","derived_flag"
  ),
  allowed_values = c(
    "see lists sheet",
    "see lists sheet",
    "see lists sheet",
    "see lists sheet",
    "see lists sheet",
    "see lists sheet",
    "number (store as text)",
    "free text","free text","free text","free text","free text",
    "free text","free text","free text",
    paste(vals_ft_reason, collapse=", "),
    "free text (from full-text)",
    "TRUE/FALSE (derived)",
    "Excel-safe title (truncated if needed)",
    "Excel-safe abstract (truncated if needed)",
    "1 if title truncated",
    "1 if abstract truncated"
  ),
  notes = c(
    "Tipo de desenho do estudo.",
    "Ambiente principal do estudo.",
    "Região anatômica foco.",
    "Comparador/método de referência principal.",
    "Componente multimodal predominante associado à IRT.",
    "Se será citado na narrativa principal.",
    "Informe N como texto.",
    "População e ocupação/tarefa.",
    "País/Região.",
    "Condição/diagnóstico WMSD.",
    "Modelo/dispositivo IRT.",
    "Pontos-chave do protocolo.",
    "Desfechos e medidas.",
    "Achados principais.",
    "Limitações / notas de viés.",
    "Rótulo derivado do full-text (não editar).",
    "Notas do full-text (não editar).",
    "Flag derivada (não editar).",
    "Não editar.",
    "Não editar.",
    "Não editar.",
    "Não editar."
  )
)

# --------------------------- Table_S1_EN sheet --------------------------------
table_s1 <- inc %>%
  transmute(
    study_id,
    citation_short = "",
    year = suppressWarnings(as.integer(year)),
    title = title_xlsx,
    country = "",
    population_occupation = "",
    setting = "",
    study_design = "",
    sample_size_n = "",
    body_region = "",
    condition_wmsd = "",
    irt_device = "",
    protocol_key_points = "",
    comparator_reference = "",
    multimodal_components = "",
    outcomes_measures = "",
    key_findings = "",
    limitations_bias_notes = "",
    has_snowball = has_snowball,
    doi = ifelse(is.na(doi), "", as.character(doi)),
    pmid = ifelse(is.na(pmid), "", as.character(pmid)),
    journal = ifelse(is.na(journal), "", as.character(journal)),
    authors = ifelse(is.na(authors), "", as.character(authors))
  )

# --------------------------- Outputs ------------------------------------------
out_csv  <- "data/extraction/30_data_extraction_template.csv"
out_xlsx <- "data/extraction/30_data_extraction_template.xlsx"

# backups
if (file.exists(out_xlsx)) file.copy(out_xlsx, paste0(out_xlsx, ".BAK_", format(Sys.time(), "%Y%m%d_%H%M%S")), overwrite = TRUE)
if (file.exists(out_csv))  file.copy(out_csv,  paste0(out_csv,  ".BAK_", format(Sys.time(), "%Y%m%d_%H%M%S")), overwrite = TRUE)

readr::write_csv(extract, out_csv, na = "")

# XLSX with dropdowns using a "lists" sheet for robust validation sources
wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "extraction")
openxlsx::addWorksheet(wb, "codebook")
openxlsx::addWorksheet(wb, "lists")
openxlsx::addWorksheet(wb, "Table_S1_EN")

openxlsx::writeData(wb, "extraction", extract, withFilter = TRUE)
openxlsx::writeData(wb, "codebook", codebook, withFilter = TRUE)
openxlsx::writeData(wb, "Table_S1_EN", table_s1, withFilter = TRUE)

openxlsx::freezePane(wb, "extraction", firstRow = TRUE)
openxlsx::freezePane(wb, "codebook", firstRow = TRUE)
openxlsx::freezePane(wb, "Table_S1_EN", firstRow = TRUE)

# Write lists vertically (one column per list, separated by blank columns)
lists <- list(
  study_design = vals_study_design,
  setting = vals_setting,
  body_region = vals_body_region,
  comparator_reference = vals_comparator,
  multimodal_components = vals_multimodal,
  include_in_main_narrative = vals_yesno
)

# Write lists and remember which column each list is stored in
list_cols <- list()
col_idx <- 1
for (nm in names(lists)) {
  vals <- lists[[nm]]
  openxlsx::writeData(
    wb, "lists",
    x = data.frame(vals = vals),
    startCol = col_idx, startRow = 1,
    colNames = TRUE
  )
  list_cols[[nm]] <- list(col = col_idx, n = length(vals))
  col_idx <- col_idx + 2
}

# Apply dropdown via direct range reference (no defineName; compatible with openxlsx versions)
apply_dropdown_range <- function(colname, list_sheet_col, n_vals) {
  if (!colname %in% names(extract)) return(invisible(FALSE))
  col <- which(names(extract) == colname)
  
  col_letter <- openxlsx::int2col(list_sheet_col)
  rng <- paste0("lists!$", col_letter, "$2:$", col_letter, "$", n_vals + 1)
  
  ok <- tryCatch({
    openxlsx::dataValidation(
      wb, "extraction",
      cols = col, rows = 2:(nrow(extract)+1),
      type = "list", value = rng
    )
    TRUE
  }, error = function(e) {
    cat("WARN: dataValidation failed for ", colname, " (continuing).", "\n", sep = "")
    FALSE
  })
  invisible(ok)
}

apply_dropdown_range("study_design", list_cols$study_design$col, list_cols$study_design$n)
apply_dropdown_range("setting", list_cols$setting$col, list_cols$setting$n)
apply_dropdown_range("body_region", list_cols$body_region$col, list_cols$body_region$n)
apply_dropdown_range("comparator_reference", list_cols$comparator_reference$col, list_cols$comparator_reference$n)
apply_dropdown_range("multimodal_components", list_cols$multimodal_components$col, list_cols$multimodal_components$n)
apply_dropdown_range("include_in_main_narrative", list_cols$include_in_main_narrative$col, list_cols$include_in_main_narrative$n)

openxlsx::saveWorkbook(wb, out_xlsx, overwrite = TRUE)

# Audit
audit <- data.frame(
  timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
  in_path = in_path,
  in_sha256 = sha256_file(in_path),
  out_csv = out_csv,
  out_csv_sha256 = sha256_file(out_csv),
  out_xlsx = out_xlsx,
  out_xlsx_sha256 = sha256_file(out_xlsx),
  n_rows = nrow(extract),
  n_title_truncated = sum(extract$title_truncated_xlsx, na.rm = TRUE),
  n_abstract_truncated = sum(extract$abstract_truncated_xlsx, na.rm = TRUE),
  stringsAsFactors = FALSE
)
write.csv(audit, "out/audit/07_extraction_template_audit.csv", row.names = FALSE)

cat("\nEXTRACTION TEMPLATE SUMMARY\n")
cat("Rows (included studies): ", nrow(extract), "\n", sep="")
cat("Title truncated (xlsx): ", sum(extract$title_truncated_xlsx, na.rm=TRUE), "\n", sep="")
cat("Abstract truncated (xlsx): ", sum(extract$abstract_truncated_xlsx, na.rm=TRUE), "\n", sep="")
cat("Wrote: ", out_xlsx, "\n", sep="")
cat("Wrote: ", out_csv, "\n", sep="")
cat("Audit: out/audit/07_extraction_template_audit.csv\n")
cat("\nSTEP 7 FINALIZADO.\n")