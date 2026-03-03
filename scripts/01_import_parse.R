###############################################################################
# scripts/01_import_parse.R
# Step 1 — Import/parse raw exports -> write out/01_all_raw_import.csv
###############################################################################

options(stringsAsFactors = FALSE)
options(warn = 1)

cat("== EMD PIPELINE: STEP 1 (import/parse) ==\n")

# -------------------------- helpers: root detection --------------------------
get_script_path <- function() {
  # 1) when run via Rscript --file=
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg)) return(sub("^--file=", "", file_arg[1]))

  # 2) when sourced in RStudio
  # Try to find 'ofile' in frames
  for (i in rev(seq_len(sys.nframe()))) {
    of <- tryCatch(get("ofile", envir = sys.frame(i)), error = function(e) NULL)
    if (is.character(of) && length(of) == 1 && nzchar(of)) return(of)
  }
  NA_character_
}

maybe_set_root_from_script <- function() {
  sp <- get_script_path()
  if (is.na(sp)) return(invisible(FALSE))
  sp <- tryCatch(normalizePath(sp, winslash = "/", mustWork = FALSE), error = function(e) sp)
  # assume script lives in <root>/scripts/
  root <- normalizePath(file.path(dirname(sp), ".."), winslash = "/", mustWork = FALSE)
  if (dir.exists(root)) {
    setwd(root)
    return(invisible(TRUE))
  }
  invisible(FALSE)
}

# Attempt to align wd with project root if script path is known
maybe_set_root_from_script()

# Confirm project root (accept any *.Rproj in root; emd.Rproj optional)
rproj_candidates <- list.files(pattern = "\\.Rproj$", ignore.case = TRUE)
if (file.exists("emd.Rproj")) rproj_candidates <- unique(c("emd.Rproj", rproj_candidates))
rproj_found <- rproj_candidates[file.exists(rproj_candidates)]

if (length(rproj_found) == 0) {
  stop(
    "Você não está no root do projeto.\n",
    "Abra o *.Rproj do projeto no RStudio e rode novamente.\n",
    "getwd() = ", getwd()
  )
}

cat("ROOT:  ", normalizePath(getwd(), winslash = "/"), "\n", sep = "")
cat("RPROJ: ", rproj_found[1], "\n", sep = "")

# -------------------------- ensure folders + logging --------------------------
dir.create("out", showWarnings = FALSE)
dir.create("out/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("out/logs", recursive = TRUE, showWarnings = FALSE)

log_path <- file.path("out", "logs", "01_import_parse.log.txt")
sink(log_path, split = TRUE)
on.exit({
  try(sink(), silent = TRUE)
}, add = TRUE)

cat("\nLOG:", normalizePath(log_path, winslash = "/", mustWork = FALSE), "\n")

# -------------------------- packages --------------------------
suppressPackageStartupMessages({
  library(dplyr); library(stringr); library(readr); library(tibble); library(purrr)
  library(digest); library(janitor); library(stringi); library(jsonlite)
})

# -------------------------- inputs --------------------------
FILES <- list(
  embase = file.path("files","embase_core.txt"),
  pub1   = file.path("files","pubmed_core.txt"),
  pub2   = file.path("files","pubmed_multi.txt"),
  pub3   = file.path("files","pubmed_pattern.txt"),
  wos    = file.path("files","wos_core.txt"),
  scopus = file.path("files","scopus_core.txt"),
  scpt   = file.path("files","scielo_pt.csv"),
  sces   = file.path("files","scielo_es.csv"),
  snow   = file.path("files","snowballing","snowball_raw.csv")
)

missing <- names(FILES)[!file.exists(unlist(FILES))]
if (length(missing)) stop("Missing input files: ", paste(missing, collapse = ", "))
cat("\nOK: inputs found\n")

# -------------------------- manifest (sha256) --------------------------
sha256_file <- function(path) digest(path, algo = "sha256", file = TRUE)

fi <- file.info(unname(unlist(FILES)))
manifest <- tibble(
  key        = names(FILES),
  path       = unname(unlist(FILES)),
  size_bytes = as.numeric(fi$size),
  mtime      = as.character(fi$mtime),
  sha256     = vapply(unname(unlist(FILES)), sha256_file, character(1))
)

write_csv(manifest, "out/00_input_manifest.csv")
jsonlite::write_json(manifest, "out/00_input_manifest.json", pretty = TRUE, auto_unbox = TRUE)
cat("OK: wrote out/00_input_manifest.csv/.json\n")

# -------------------------- normalization helpers --------------------------
norm_space <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  x <- str_replace_all(x, "[\r\n\t]+", " ")
  str_squish(x)
}
strip_accents <- function(x) stringi::stri_trans_general(norm_space(x), "Latin-ASCII")
norm_doi <- function(x) {
  x <- tolower(strip_accents(x))
  x <- str_replace_all(x, "(^doi:\\s*|^https?://(dx\\.)?doi\\.org/)", "")
  doi <- str_extract(x, "10\\.[0-9]{4,9}/[^\\s;>]+")
  doi <- str_replace_all(doi, "[\\.,;\\)\\]]+$", "")
  ifelse(is.na(doi), "", doi)
}
extract_year_any <- function(x) suppressWarnings(as.integer(str_extract(norm_space(x), "\\b(19|20)\\d{2}\\b")))
extract_first <- function(x) { x <- x[!is.na(x) & x!=""]; if (length(x)==0) NA_character_ else x[[1]] }
safe_chr <- function(x) ifelse(is.na(x), "", as.character(x))

# -------------------------- Embase parser --------------------------
is_header_line_embase <- function(x) {
  z <- str_trim(x)
  str_detect(z, "^[A-Z0-9][A-Z0-9 /()&._-]{2,}$")
}

parse_embase <- function(path) {
  txt <- readLines(path, warn = FALSE, encoding = "UTF-8")
  if (!length(txt)) stop("Embase empty/unreadable: ", path)
  txt <- str_replace_all(txt, "\\uFEFF", "")
  txt <- str_replace_all(txt, "[ \\t]+$", "")
  starts <- which(str_detect(txt, "^RECORD\\s+\\d+\\b"))
  if (!length(starts)) stop("Embase: RECORD markers not found: ", path)
  ends <- c(starts[-1] - 1, length(txt))

  get_section <- function(lines, header) {
    idx <- which(str_trim(lines) == header)
    if (!length(idx)) return(NA_character_)
    i <- idx[1] + 1
    out <- c()
    while (i <= length(lines)) {
      ln <- lines[i]
      if (is_header_line_embase(ln)) break
      out <- c(out, ln)
      i <- i + 1
    }
    val <- norm_space(paste(out, collapse = " "))
    if (val == "") NA_character_ else val
  }

  parse_one <- function(lines) {
    title    <- get_section(lines, "TITLE")
    authors  <- get_section(lines, "AUTHOR NAMES")
    journal  <- get_section(lines, "SOURCE TITLE")
    year     <- extract_year_any(get_section(lines, "PUBLICATION YEAR"))
    doi      <- norm_doi(get_section(lines, "DOI"))
    pmid_s   <- get_section(lines, "MEDLINE PMID")
    pmid     <- suppressWarnings(as.integer(str_extract(norm_space(pmid_s), "\\b\\d{6,9}\\b")))
    abstract <- get_section(lines, "ABSTRACT")

    tibble(
      source_db="embase", source_file=basename(path),
      title=title, year=year,
      doi=ifelse(doi=="", NA_character_, doi),
      pmid=ifelse(is.na(pmid), NA_integer_, pmid),
      journal=journal, authors=authors, abstract=abstract
    )
  }

  blocks <- Map(function(a,b) txt[a:b], starts, ends)
  bind_rows(lapply(blocks, parse_one)) %>%
    filter(!(is.na(title) & is.na(doi) & is.na(pmid)))
}

# -------------------------- PubMed parser --------------------------
parse_pubmed_plain <- function(path) {
  txt <- readLines(path, warn = FALSE, encoding = "UTF-8")
  if (!length(txt)) stop("PubMed empty/unreadable: ", path)
  txt <- str_replace_all(txt, "\\uFEFF", "")
  txt <- str_replace_all(txt, "[ \\t]+$", "")

  starts <- which(str_detect(txt, "^\\d+\\.\\s"))
  if (!length(starts)) stop("PubMed: numbered records not found in: ", path)
  ends <- c(starts[-1] - 1, length(txt))

  bad_title_pat <- regex("^(ecollection|ahead of print|epub|online ahead|in press|\\d{4}\\.?$)", ignore_case = TRUE)

  parse_one <- function(lines) {
    lines[1] <- str_replace(lines[1], "^\\d+\\.\\s*", "")
    blanks <- which(str_trim(lines) == "")

    doi_raw <- extract_first(str_extract(lines, "(?i)\\b10\\.[0-9]{4,9}/[^\\s]+"))
    doi <- norm_doi(doi_raw)

    pmid_raw <- extract_first(str_extract(lines, "(?i)PMID:\\s*\\d{6,9}"))
    pmid <- suppressWarnings(as.integer(str_extract(pmid_raw, "\\d{6,9}")))

    year <- suppressWarnings(as.integer(str_extract(lines[1], "\\b(19|20)\\d{2}\\b")))
    if (is.na(year)) year <- suppressWarnings(as.integer(extract_first(str_extract(lines, "\\b(19|20)\\d{2}\\b"))))

    journal <- str_extract(lines[1], "^[^\\.]+\\.")
    journal <- norm_space(str_replace(journal, "\\.$", ""))

    title <- NA_character_
    if (length(blanks) >= 2) {
      a <- blanks[1] + 1
      b <- blanks[2] - 1
      if (a <= b) title <- norm_space(paste(lines[a:b], collapse = " "))
    }
    if (is.na(title) || title == "") title <- norm_space(lines[1])
    if (str_detect(str_trim(title), bad_title_pat)) title <- norm_space(lines[1])

    authors <- NA_character_
    if (length(blanks) >= 3) {
      a <- blanks[2] + 1
      b <- blanks[3] - 1
      if (a <= b) authors <- norm_space(paste(lines[a:b], collapse = " "))
      if (is.na(authors) || authors == "") authors <- NA_character_
    }

    abstract <- NA_character_

    # Primary: after Author information block
    ai <- which(str_detect(lines, "^Author information:"))
    if (length(ai)) {
      i0 <- ai[1] + 1
      if (i0 <= length(lines)) {
        rel_blanks <- which(str_trim(lines[i0:length(lines)]) == "")
        if (length(rel_blanks)) {
          start_abs <- i0 + rel_blanks[1]
          while (start_abs <= length(lines) && str_trim(lines[start_abs]) == "") start_abs <- start_abs + 1
          if (start_abs <= length(lines)) {
            stop_pat <- "^(DOI:|PMID:|PMCID:|Grant support|Publication type|Conflict of interest|Copyright|Erratum|Comment)"
            stop_rel <- which(str_detect(lines[start_abs:length(lines)], regex(stop_pat, ignore_case = TRUE)))
            end_abs <- if (length(stop_rel)) (start_abs + stop_rel[1] - 2) else length(lines)
            if (end_abs >= start_abs) {
              abs_lines <- lines[start_abs:end_abs]
              abs_lines <- abs_lines[str_trim(abs_lines) != ""]
              if (length(abs_lines)) abstract <- norm_space(paste(abs_lines, collapse = " "))
            }
          }
        }
      }
    }

    # Fallback: after authors block (only if there is NO Author information section)
    if ((is.na(abstract) || abstract == "") && length(ai) == 0 && length(blanks) >= 3) {
      start_abs <- blanks[3] + 1
      while (start_abs <= length(lines) && str_trim(lines[start_abs]) == "") start_abs <- start_abs + 1
      if (start_abs <= length(lines)) {
        stop_pat <- "^(DOI:|PMID:|PMCID:|Grant support|Publication type|Conflict of interest|Copyright|Erratum|Comment)"
        stop_rel <- which(str_detect(lines[start_abs:length(lines)], regex(stop_pat, ignore_case = TRUE)))
        end_abs <- if (length(stop_rel)) (start_abs + stop_rel[1] - 2) else length(lines)
        if (end_abs >= start_abs) {
          abs_lines <- lines[start_abs:end_abs]
          abs_lines <- abs_lines[str_trim(abs_lines) != ""]
          if (length(abs_lines)) abstract <- norm_space(paste(abs_lines, collapse = " "))
        }
      }
    }

    tibble(
      source_db   = "pubmed",
      source_file = basename(path),
      title       = ifelse(title == "", NA_character_, title),
      year        = year,
      doi         = ifelse(doi == "", NA_character_, doi),
      pmid        = ifelse(is.na(pmid), NA_integer_, pmid),
      journal     = ifelse(journal == "", NA_character_, journal),
      authors     = authors,
      abstract    = ifelse(is.na(abstract) || abstract == "", NA_character_, abstract)
    )
  }

  blocks <- Map(function(a,b) txt[a:b], starts, ends)
  out <- bind_rows(lapply(blocks, parse_one))
  out %>% filter(!(is.na(title) & is.na(doi) & is.na(pmid)))
}

# -------------------------- WoS parser --------------------------
parse_wos <- function(path) {
  txt <- readLines(path, warn = FALSE, encoding = "UTF-8")
  if (!length(txt)) stop("WoS empty/unreadable: ", path)
  txt <- str_replace_all(txt, "\\uFEFF", "")
  txt <- str_replace_all(txt, "[ \\t]+$", "")

  er <- which(str_detect(txt, "^ER\\s*$"))
  if (!length(er)) stop("WoS: ER terminators not found: ", path)
  starts <- c(1, er[-length(er)] + 1); ends <- er

  get_tag_multiline <- function(lines, tag) {
    i <- which(str_detect(lines, paste0("^", tag, "\\s")))
    if (!length(i)) return(NA_character_)
    i <- i[1]
    out <- str_replace(lines[i], paste0("^", tag, "\\s+"), "")
    j <- i + 1
    while (j <= length(lines) && str_detect(lines[j], "^\\s{2,}")) {
      out <- paste(out, str_trim(lines[j])); j <- j + 1
    }
    out <- norm_space(out); if (out=="") NA_character_ else out
  }

  get_tag_all <- function(lines, tag) {
    hits <- lines[str_detect(lines, paste0("^", tag, "\\s"))]
    if (!length(hits)) return(NA_character_)
    vals <- str_replace(hits, paste0("^", tag, "\\s+"), "")
    out <- norm_space(paste(vals, collapse="; ")); if (out=="") NA_character_ else out
  }

  parse_one <- function(lines) {
    doi <- norm_doi(get_tag_multiline(lines, "DI"))
    pm  <- get_tag_multiline(lines, "PM")
    tibble(
      source_db="wos", source_file=basename(path),
      title=get_tag_multiline(lines, "TI"),
      year=suppressWarnings(as.integer(get_tag_multiline(lines, "PY"))),
      doi=ifelse(doi=="", NA_character_, doi),
      pmid=suppressWarnings(as.integer(str_extract(norm_space(pm), "\\b\\d{6,9}\\b"))),
      journal=get_tag_multiline(lines, "SO"),
      authors=get_tag_all(lines, "AU"),
      abstract=get_tag_multiline(lines, "AB")
    )
  }

  blocks <- Map(function(a,b) txt[a:b], starts, ends)
  bind_rows(lapply(blocks, parse_one)) %>% filter(!(is.na(title) & is.na(doi) & is.na(pmid)))
}

# -------------------------- Scopus parser --------------------------
parse_scopus_plain <- function(path) {
  txt <- readLines(path, warn = FALSE, encoding = "UTF-8")
  if (!length(txt)) stop("Scopus empty/unreadable: ", path)
  txt <- str_replace_all(txt, "\\uFEFF", "")
  txt <- str_replace_all(txt, "[ \\t]+$", "")

  idx_full <- which(str_detect(txt, "^AUTHOR FULL NAMES:"))
  if (!length(idx_full)) stop("Scopus: AUTHOR FULL NAMES not found: ", path)

  starts <- vapply(idx_full, function(i) {
    j <- i - 1L
    while (j >= 1L && str_trim(txt[j]) == "") j <- j - 1L
    as.integer(j)
  }, integer(1))
  starts <- sort(unique(starts))
  ends <- c(starts[-1] - 1, length(txt))

  get_block_field <- function(lines, prefix) {
    i <- which(str_detect(lines, paste0("^", fixed(prefix))))
    if (!length(i)) return(NA_character_)
    out <- str_replace(lines[i[1]], paste0("^", fixed(prefix)), "")
    out <- norm_space(out)
    if (out == "") NA_character_ else out
  }

  parse_one <- function(lines) {
    lines <- lines[str_trim(lines) != ""]
    authors_line <- if (length(lines)) norm_space(lines[1]) else NA_character_

    id_line <- which(str_detect(lines, "^[0-9; ]{6,}$") & str_detect(lines, ";"))
    title <- NA_character_
    title_idx <- NA_integer_
    if (length(id_line)) {
      title_idx <- id_line[1] + 1
      if (title_idx <= length(lines)) title <- norm_space(lines[title_idx])
    }

    year <- NA_integer_
    journal <- NA_character_
    if (!is.na(title_idx) && (title_idx + 1) <= length(lines)) {
      info <- lines[title_idx + 1]
      yr <- str_extract(info, "\\((19|20)\\d{2}\\)")
      year <- suppressWarnings(as.integer(str_replace_all(yr, "[\\(\\)]", "")))
      jn <- str_match(info, "\\)\\s*([^,]+)")[,2]
      journal <- ifelse(is.na(jn), NA_character_, norm_space(jn))
    }

    if (!is.na(title) && title != "") {
      title <- str_replace(title, regex("^(Article|Review|Conference Paper|Conference Review)\\s+", ignore_case = TRUE), "")
      title <- norm_space(title)
    }

    doi <- norm_doi(get_block_field(lines, "DOI:"))
    pmid <- suppressWarnings(as.integer(str_extract(norm_space(get_block_field(lines, "PUBMED ID:")), "\\b\\d{6,9}\\b")))

    abstract <- NA_character_
    ab_i <- which(str_detect(lines, "^ABSTRACT:"))
    if (length(ab_i)) {
      i <- ab_i[1]
      ab <- str_replace(lines[i], "^ABSTRACT:\\s*", "")
      j <- i + 1
      while (j <= length(lines) && !str_detect(lines[j], "^[A-Z][A-Z _-]+:")) {
        ab <- paste(ab, lines[j])
        j <- j + 1
      }
      ab <- norm_space(ab)
      if (ab != "") abstract <- ab
    }

    tibble(
      source_db   = "scopus",
      source_file = basename(path),
      title       = ifelse(is.na(title) || title == "", NA_character_, title),
      year        = year,
      doi         = ifelse(doi == "", NA_character_, doi),
      pmid        = ifelse(is.na(pmid), NA_integer_, pmid),
      journal     = journal,
      authors     = authors_line,
      abstract    = abstract
    )
  }

  blocks <- Map(function(a,b) txt[a:b], starts, ends)
  out <- bind_rows(lapply(blocks, parse_one))
  out %>% filter(!(is.na(title) & is.na(doi) & is.na(pmid)))
}

# -------------------------- SciELO parser --------------------------
read_scielo_anycsv <- function(path) {
  x1 <- tryCatch(readr::read_csv(path, show_col_types = FALSE), error = function(e) NULL)
  if (!is.null(x1)) return(x1)
  readr::read_delim(path, delim = ";", show_col_types = FALSE)
}

parse_scielo_csv <- function(path, lang) {
  df <- read_scielo_anycsv(path)
  dfc <- janitor::clean_names(df)
  get_col <- function(orig, clean) {
    if (orig %in% names(df)) return(df[[orig]])
    if (clean %in% names(dfc)) return(dfc[[clean]])
    rep(NA_character_, nrow(df))
  }
  title <- get_col("Title","title")
  auth  <- get_col("Author(s)","author_s")
  jour  <- get_col("Journal","journal")
  year  <- suppressWarnings(as.integer(get_col("Publication year","publication_year")))
  url   <- get_col("Fulltext URL","fulltext_url")

  tibble(
    source_db="scielo", source_file=basename(path),
    title=ifelse(norm_space(title)=="", NA_character_, norm_space(title)),
    year=year, doi=NA_character_, pmid=NA_integer_,
    journal=ifelse(norm_space(jour)=="", NA_character_, norm_space(jour)),
    authors=ifelse(norm_space(auth)=="", NA_character_, norm_space(auth)),
    abstract=NA_character_, scielo_lang=lang,
    fulltext_url=ifelse(norm_space(url)=="", NA_character_, norm_space(url))
  ) %>% filter(!(is.na(title) & is.na(year)))
}

# -------------------------- Snowball parser --------------------------
guess_delim <- function(path) {
  first <- readLines(path, n = 1, warn = FALSE, encoding = "UTF-8")
  if (!length(first)) return(";")
  first <- stringr::str_replace_all(first[1], "\ufeff", "")
  counts <- c(
    ";" = stringr::str_count(first, fixed(";")),
    "," = stringr::str_count(first, fixed(",")),
    "\t" = stringr::str_count(first, fixed("\t"))
  )
  if (max(counts) == 0) return(";")
  names(which.max(counts))[1]
}

read_snowball_any <- function(path) {
  delim <- guess_delim(path)
  df <- tryCatch(
    readr::read_delim(
      path, delim = delim,
      show_col_types = FALSE,
      col_types = readr::cols(.default = readr::col_character()),
      locale = readr::locale(encoding = "UTF-8")
    ),
    error = function(e) NULL
  )
  if (!is.null(df) && nrow(df) > 0) return(df)

  # fallback attempts
  for (d in c(";", ",", "\t")) {
    df2 <- tryCatch(
      readr::read_delim(
        path, delim = d,
        show_col_types = FALSE,
        col_types = readr::cols(.default = readr::col_character()),
        locale = readr::locale(encoding = "UTF-8")
      ),
      error = function(e) NULL
    )
    if (!is.null(df2) && nrow(df2) > 0) return(df2)
  }
  tibble::tibble()
}

pick_col <- function(dfc, patterns) {
  nm <- names(dfc)
  for (rx in patterns) {
    hit <- nm[stringr::str_detect(nm, stringr::regex(rx, ignore_case = TRUE))]
    if (length(hit)) return(dfc[[hit[1]]])
  }
  rep(NA_character_, nrow(dfc))
}

parse_snowball_csv <- function(path) {
  df <- read_snowball_any(path)
  if (is.null(df) || nrow(df) == 0) return(tibble::tibble())
  dfc <- janitor::clean_names(df)

  title   <- pick_col(dfc, c("^title$", "^titulo$", "title", "titulo"))
  year    <- pick_col(dfc, c("^year$", "^ano$", "publication_year", "year", "ano"))
  doi     <- pick_col(dfc, c("^doi$", "doi"))
  pmid    <- pick_col(dfc, c("^pmid$", "pmid"))
  journal <- pick_col(dfc, c("^journal$", "journal", "periodico", "revista"))
  authors <- pick_col(dfc, c("^authors?$", "^autores?$", "author", "autor"))
  batch   <- pick_col(dfc, c("snowball_batch", "batch"))
  ref_id  <- pick_col(dfc, c("^ref_id$", "reference_id", "ref_id", "id_ref"))
  method  <- pick_col(dfc, c("source_method", "method", "metodo", "methodology"))
  urlnote <- pick_col(dfc, c("url_or_note", "url", "link", "note", "nota", "obs", "observ"))

  out <- tibble::tibble(
    source_db   = "snowball",
    source_file = basename(path),
    title   = ifelse(norm_space(title)=="", NA_character_, norm_space(title)),
    year    = suppressWarnings(as.integer(norm_space(year))),
    doi     = ifelse(norm_doi(doi)=="", NA_character_, norm_doi(doi)),
    pmid    = suppressWarnings(as.integer(stringr::str_extract(norm_space(pmid), "\\\\b\\\\d{6,9}\\\\b"))),
    journal = ifelse(norm_space(journal)=="", NA_character_, norm_space(journal)),
    authors = ifelse(norm_space(authors)=="", NA_character_, norm_space(authors)),
    abstract = NA_character_,
    snowball_batch = ifelse(norm_space(batch)=="", NA_character_, norm_space(batch)),
    snowball_ref_id = ifelse(norm_space(ref_id)=="", NA_character_, norm_space(ref_id)),
    snowball_source_method = ifelse(norm_space(method)=="", NA_character_, norm_space(method)),
    snowball_url_or_note = ifelse(norm_space(urlnote)=="", NA_character_, norm_space(urlnote))
  )

  out %>% dplyr::filter(!(is.na(title) & is.na(doi) & is.na(pmid)))
}


# -------------------------- run import --------------------------
cat("\nImporting...\n")

D_embase <- parse_embase(FILES$embase)
D_pubmed <- bind_rows(
  parse_pubmed_plain(FILES$pub1),
  parse_pubmed_plain(FILES$pub2),
  parse_pubmed_plain(FILES$pub3)
)
D_wos    <- parse_wos(FILES$wos)
D_scopus <- parse_scopus_plain(FILES$scopus)
D_scpt   <- parse_scielo_csv(FILES$scpt, "pt")
D_sces   <- parse_scielo_csv(FILES$sces, "es")
D_snow   <- parse_snowball_csv(FILES$snow)

all_raw <- bind_rows(D_pubmed, D_embase, D_wos, D_scopus, D_scpt, D_sces, D_snow) %>%
  mutate(
    year = suppressWarnings(as.integer(year)),
    pmid = suppressWarnings(as.integer(pmid)),
    doi  = ifelse(is.na(doi), NA_character_, norm_doi(doi)),
    title = ifelse(is.na(title), NA_character_, norm_space(title)),
    journal = ifelse(is.na(journal), NA_character_, norm_space(journal)),
    authors = ifelse(is.na(authors), NA_character_, norm_space(authors)),
    abstract = ifelse(is.na(abstract), NA_character_, norm_space(abstract))
  ) %>%
  mutate(
    row_in_import = row_number(),
    record_uuid = vapply(
      paste0(
        safe_chr(source_db),"|",safe_chr(source_file),"|",safe_chr(row_in_import),"|",
        safe_chr(doi),"|",safe_chr(pmid),"|",safe_chr(title),"|",safe_chr(year)
      ),
      digest, character(1), algo = "sha1"
    )
  )

write_csv(all_raw, "out/01_all_raw_import.csv")

retrieval_by_db <- all_raw %>% count(source_db, name="n_retrieved") %>% arrange(desc(n_retrieved))
write_csv(retrieval_by_db, "out/tables/01_retrieval_by_db.csv")

cat("\nIMPORT SUMMARY\n")
cat("Retrieved total:", nrow(all_raw), "\n")
print(retrieval_by_db)
cat("\nSTEP 1 FINALIZADO COM SUCESSO.\n")
cat("Próximo passo: Step 2 (dedupe).\n")
