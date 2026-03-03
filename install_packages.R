# install_packages.R
# Installs all packages used across the pipeline scripts.
# Run once:
#   Rscript install_packages.R

options(repos = c(CRAN = "https://cloud.r-project.org"))

pkgs <- c(
  "dplyr","stringr","readr","tibble","purrr","digest","janitor",
  "stringi","jsonlite","openxlsx","readxl","xml2","rentrez","rcrossref"
)

missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, dependencies = TRUE)

cat("OK. Installed/verified packages:\n")
cat(paste(" -", pkgs), sep="\n")
cat("\n")
