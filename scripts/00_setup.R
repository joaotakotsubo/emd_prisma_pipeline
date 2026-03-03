###############################################################################
# scripts/00_setup.R
# Step 0 — Setup + environment checks (no parsing yet)
###############################################################################

options(stringsAsFactors = FALSE)
options(repos = c(CRAN = "https://cloud.r-project.org"))
options(warn = 1)

cat("== EMD PIPELINE: STEP 0 (setup) ==\n")

# 1) Confirm project root:
# Accept either emd.Rproj OR any *.Rproj in the current working directory.
rproj_candidates <- unique(c("emd.Rproj", list.files(pattern = "\\.Rproj$", ignore.case = TRUE)))
rproj_found <- rproj_candidates[file.exists(rproj_candidates)]

if (length(rproj_found) == 0) {
  stop(
    "Você não está no root do projeto.\n",
    "Abra o arquivo *.Rproj NO ROOT do projeto (ex.: emd_final.Rproj) no RStudio e rode novamente.\n",
    "getwd() = ", getwd()
  )
}

cat("OK: Rproj encontrado -> ", rproj_found[1], "\n", sep = "")
cat("ROOT: ", normalizePath(getwd(), winslash = "/"), "\n\n", sep = "")

# 2) Create folders (idempotent) — aligned with canonical structure
dirs <- c(
  "files",
  file.path("files", "snowballing"),
  "scripts",
  "out", file.path("out","logs"), file.path("out","prisma"), file.path("out","qc"),
  file.path("out","tables"), file.path("out","audit"),
  "data", file.path("data","decisions"), file.path("data","extraction")
)
for (d in dirs) dir.create(d, recursive = TRUE, showWarnings = FALSE)
cat("OK: estrutura de pastas garantida\n")

# 3) Prevent renv startup failures (if .Rprofile sources renv/activate.R)
if (file.exists(".Rprofile")) {
  prof <- readLines(".Rprofile", warn = FALSE)
  uses_renv <- any(grepl("renv/activate\\.R", prof))
  if (uses_renv && !file.exists("renv/activate.R")) {
    dir.create("renv", showWarnings = FALSE)
    writeLines(c(
      "# Minimal stub to prevent failures if .Rprofile calls source('renv/activate.R')",
      "invisible(TRUE)"
    ), "renv/activate.R")
    cat("OK: criado renv/activate.R (stub)\n")
  }
}

# 4) Input files check (including snowballing)
req_paths <- c(
  file.path("files","embase_core.txt"),
  file.path("files","pubmed_core.txt"),
  file.path("files","pubmed_multi.txt"),
  file.path("files","pubmed_pattern.txt"),
  file.path("files","wos_core.txt"),
  file.path("files","scopus_core.txt"),
  file.path("files","scielo_pt.csv"),
  file.path("files","scielo_es.csv"),
  file.path("files","snowballing","snowball_raw.csv")
)

missing <- req_paths[!file.exists(req_paths)]

cat("\n== INPUT FILES ==\n")
for (p in req_paths) {
  label <- sub("^files/", "", p)
  if (file.exists(p)) {
    sz <- file.info(p)$size
    cat(sprintf("OK      %-32s (%s bytes)\n", label, format(sz, scientific = FALSE)))
  } else {
    cat(sprintf("MISSING %-32s\n", label))
  }
}

if (length(missing)) {
  stop("\nFaltam arquivos necessários no projeto: ", paste(sub("^files/","",missing), collapse = ", "))
}
cat("OK: todos os arquivos necessários existem em ./files (inclui snowballing)\n")

# 5) Packages install/load
req_pkgs <- c("dplyr","stringr","readr","tibble","purrr","digest","janitor","stringi","jsonlite")

miss <- req_pkgs[!vapply(req_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) {
  cat("\nInstalando pacotes ausentes:\n - ", paste(miss, collapse = "\n - "), "\n\n", sep = "")
  install.packages(miss, dependencies = TRUE)
} else {
  cat("\nOK: todos os pacotes já estão instalados\n")
}

suppressPackageStartupMessages({
  library(dplyr); library(stringr); library(readr); library(tibble); library(purrr)
  library(digest); library(janitor); library(stringi); library(jsonlite)
})

cat("OK: pacotes carregados\n")

# 6) Session info snapshot
sink("out/00_sessionInfo_setup.txt")
cat("Run time: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n\n", sep = "")
print(sessionInfo())
sink()

cat("\nSTEP 0 FINALIZADO COM SUCESSO.\n")
cat("Próximo passo será importar/parsear as bases (Step 1).\n")
