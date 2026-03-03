# EMD PRISMA pipeline (R)

This repository contains the **R scripts** used to:
- import and normalize bibliographic exports from multiple databases,
- deduplicate records (audit-ready),
- generate screening spreadsheets (Title/Abstract and Full-text),
- compute PRISMA stage counts and exclusion reason summaries.

## Requirements
- R (tested with recent R 4.x versions)
- RStudio (recommended) or command line `Rscript`
- Packages (can be installed via `install_packages.R`)

## Repository structure
- `scripts/` — pipeline steps (`00_setup.R` to `09_prisma_recompute.R`)
- `files/` — **raw database exports** (NOT committed by default; see licensing note)
- `data/` — screening decisions and extraction templates/datasets (author-generated)
- `out/` — generated outputs (logs, PRISMA counts, QC files)

## Reproducing the workflow
1) Clone/download the repository and open `emd.Rproj` in RStudio.

2) Place your database exports in `files/` **with the exact filenames** listed in `files/README.md`.

3) Run the pipeline scripts in order:

```bash
Rscript scripts/00_setup.R
Rscript scripts/01_import_parse.R
Rscript scripts/02_dedupe.R
Rscript scripts/03_screening_prisma.R
# (Human screening happens in the generated .xlsx spreadsheets)
Rscript scripts/05_fulltext_finalize.R
Rscript scripts/06_build_included_dataset.R
Rscript scripts/07_make_extraction_template.R
Rscript scripts/08_prisma_finalize.R
Rscript scripts/09_prisma_recompute.R
```

> Some steps are **interactive**: the scripts generate Excel files under `data/decisions/` for human screening.  
> After reviewers fill in decisions, re-run the corresponding finalize scripts.

## Licensing / database terms of use
Some bibliographic exports originate from **subscription databases** (e.g., Embase, Scopus, Web of Science).  
To keep this repository public and compliant, raw exports are **not tracked** by Git (see `.gitignore`).

The exact search strategies used in the study are provided in:
- `docs/Supplementary_File_S1_search_strategies.docx`

Readers with appropriate access can reproduce the raw corpus by re-running the searches and placing the exports in `files/`.

## Suggested citation
Use `CITATION.cff`. If you archive a GitHub release in Zenodo, add the DOI here and cite the DOI in your manuscript.
