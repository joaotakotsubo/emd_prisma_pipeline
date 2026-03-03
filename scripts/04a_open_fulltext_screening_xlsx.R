###############################################################################
# scripts/04_open_fulltext_screening_xlsx.R
# Create an XLSX view of full-text screening with dropdowns (reduces errors)
###############################################################################

options(stringsAsFactors = FALSE)
options(warn = 1)
options(error = NULL)

cat("== STEP 4 (open full-text screening as XLSX) ==\n")
stopifnot(file.exists("emd.Rproj"))

pkgs <- c("readr","dplyr","openxlsx")
miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) install.packages(miss, dependencies = TRUE)

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(openxlsx)
})

ft_csv <- "data/decisions/20_full_text_screening.csv"
if (!file.exists(ft_csv)) stop("Missing: ", ft_csv, "\nRun: source('scripts/03_screening_prisma.R') first.")

ft <- readr::read_csv(ft_csv, show_col_types = FALSE)

# Ensure columns exist
need <- c("study_id","title","year","doi","pmid","journal","authors",
          "fulltext_retrieved","ft_decision","ft_reason","ft_notes")
for (cc in need) if (!cc %in% names(ft)) ft[[cc]] <- ""

# Write XLSX
out_xlsx <- "data/decisions/20_full_text_screening.xlsx"

wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "FullText")
openxlsx::writeData(wb, "FullText", ft)

# Dropdown validations
col_r <- which(names(ft)=="fulltext_retrieved")
col_d <- which(names(ft)=="ft_decision")

if (length(col_r)==1) {
  openxlsx::dataValidation(
    wb, "FullText",
    cols = col_r, rows = 2:(nrow(ft)+1),
    type = "list",
    value = '"yes,no"',
    allowBlank = TRUE
  )
}

if (length(col_d)==1) {
  openxlsx::dataValidation(
    wb, "FullText",
    cols = col_d, rows = 2:(nrow(ft)+1),
    type = "list",
    value = '"include,exclude"',
    allowBlank = TRUE
  )
}

openxlsx::freezePane(wb, "FullText", firstRow = TRUE)
openxlsx::saveWorkbook(wb, out_xlsx, overwrite = TRUE)

cat("Wrote: ", out_xlsx, "\n", sep="")

# On macOS, this opens Excel/Numbers
try(system2("open", shQuote(out_xlsx)), silent = TRUE)
