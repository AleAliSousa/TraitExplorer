# data_layer.R
# All data access for TraitExplorer: fetching Evo-Trait-Data from GitHub,
# caching it locally, and building the tables the app displays. No function
# in this file ever reads the user's local Evo-Trait-Data checkout --
# TraitExplorer's only source of truth is the GitHub repository named below.
#
# Sourced by both app.R (interactively, inside Shiny) and refresh_cache.R
# (a plain Rscript that warms/updates the cache without launching the app).
# Keeping this logic out of app.R is what makes that second use possible.

required_data_packages <- c("readr", "readxl", "httr", "jsonlite", "stringr", "dplyr")
missing_data_packages <- required_data_packages[
  !vapply(required_data_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_data_packages)) {
  stop(
    "Please install the missing R package(s): ",
    paste(missing_data_packages, collapse = ", "),
    call. = FALSE
  )
}

`%||%` <- function(x, y) if (is.null(x) || !length(x) || is.na(x)) y else x

# Some Evo-Trait-Data paths carry non-ASCII characters (e.g.
# "Barbeito-Andr\u00e9s_etal_2019/"). Under a C/POSIX locale (the R default on many
# servers and CI runners), base functions like dirname()/basename() abort
# with "unable to translate ... to native encoding" the moment they see one.
# Switching LC_CTYPE to a UTF-8 locale, if one is available on this machine,
# fixes it without changing any path-handling logic; on a system that is
# already UTF-8 (most desktop R installs) this is a harmless no-op.
if (l10n_info()$`UTF-8` != TRUE) {
  for (loc in c("en_US.UTF-8", "C.UTF-8", "UTF-8")) {
    if (isTRUE(tryCatch(nzchar(Sys.setlocale("LC_CTYPE", loc)), error = function(e) FALSE))) break
  }
}

# --------------------------------------------------
# CONFIG
# --------------------------------------------------
# config.R (if present, sourced by app.R before this file) may set
# GITHUB_OWNER / GITHUB_REPO / GITHUB_BRANCH. Fall back to the known repo.
if (!exists("GITHUB_OWNER"))  GITHUB_OWNER  <- Sys.getenv("TRAIT_DATA_OWNER",  unset = "AleAliSousa")
if (!exists("GITHUB_REPO"))   GITHUB_REPO   <- Sys.getenv("TRAIT_DATA_REPO_NAME", unset = "Evo-Trait-Data")
if (!exists("GITHUB_BRANCH")) GITHUB_BRANCH <- Sys.getenv("TRAIT_DATA_BRANCH", unset = "main")

GITHUB_BASE_URL <- sprintf("https://github.com/%s/%s/blob/%s", GITHUB_OWNER, GITHUB_REPO, GITHUB_BRANCH)
RAW_BASE_URL    <- sprintf("https://raw.githubusercontent.com/%s/%s/%s", GITHUB_OWNER, GITHUB_REPO, GITHUB_BRANCH)
API_TREE_URL    <- sprintf(
  "https://api.github.com/repos/%s/%s/git/trees/%s?recursive=1",
  GITHUB_OWNER, GITHUB_REPO, GITHUB_BRANCH
)

# Every file TraitExplorer reads is fetched from GitHub and cached here,
# mirroring the repo's folder layout. This is NOT the user's local
# Evo-Trait-Data checkout -- it is a private, disposable cache the app
# manages itself; deleting it just means the next load re-downloads.
#
# The cache is KEYED by owner, repository and branch: CACHE_DIR is a sub-folder
# of CACHE_ROOT named <owner>__<repo>__<branch>. A cache filled from one
# repository (e.g. before a repository was renamed) is therefore never read
# under another name, and a repository whose listing cannot be fetched stops
# the app instead of silently serving another repository's tree. Cached files
# are still never revalidated within one key (use Refresh / refresh_cache.R).
# Keep gh_cache_key() identical to the copy in check_setup.R.
gh_cache_key <- function(owner, repo, branch)
  gsub("[^A-Za-z0-9._-]", "_", paste(owner, repo, branch, sep = "__"))
CACHE_ROOT <- Sys.getenv("TRAITEXPLORER_CACHE_DIR", unset = file.path(app_dir, ".gh_cache"))
CACHE_DIR  <- file.path(CACHE_ROOT, gh_cache_key(GITHUB_OWNER, GITHUB_REPO, GITHUB_BRANCH))
dir.create(CACHE_DIR, recursive = TRUE, showWarnings = FALSE)
if (file.exists(file.path(CACHE_ROOT, "_tree.json")))
  message("TraitExplorer: ignoring the un-keyed cache files directly in ", CACHE_ROOT,
          " (written by an earlier version, possibly from another repository; safe to delete). ",
          "This version reads and writes only ", CACHE_DIR, ".")

# Shared with the Evo-Trait-Data app (__ShinyApp/structure_reconcile.R): structure
# profile within a species and cross-source trait reconciliation. Keep the
# two copies identical.
source(file.path(app_dir, "structure_reconcile.R"), local = TRUE)

gh_ua <- httr::user_agent("TraitExplorer (https://github.com/AleAliSousa/TraitExplorer)")

# OPT-IN preview of a local Evo-Trait-Data checkout. Off by default: the
# app's source of truth stays GitHub. Set TRAIT_DATA_LOCAL_DIR to the folder
# of a local checkout (e.g. the OneDrive copy) to preview data edits BEFORE
# they are pushed -- the tree listing is built from the folder and every
# fetch reads the local file. Nothing is written into that folder.
LOCAL_REPO_DIR <- Sys.getenv("TRAIT_DATA_LOCAL_DIR", unset = "")
USING_LOCAL_REPO <- nzchar(LOCAL_REPO_DIR) && dir.exists(LOCAL_REPO_DIR)
if (nzchar(LOCAL_REPO_DIR) && !USING_LOCAL_REPO) {
  message("TRAIT_DATA_LOCAL_DIR is set but does not exist (", LOCAL_REPO_DIR, "); falling back to GitHub.")
}

local_list_tree <- function() {
  files <- list.files(LOCAL_REPO_DIR, recursive = TRUE, all.files = FALSE, full.names = FALSE)
  files <- files[!grepl("(^|/)[.]git(/|$)", files)]
  sizes <- file.info(file.path(LOCAL_REPO_DIR, files))$size
  list(
    sha = "local",
    tree = Map(function(p, s) list(path = p, type = "blob", size = s), files, sizes),
    truncated = FALSE
  )
}

# --------------------------------------------------
# GITHUB ACCESS
# --------------------------------------------------

# One recursive listing of every file in the repo (path, type, size), via a
# single GitHub API call. Cached to _tree.json; a stale cache is used as a
# fallback if GitHub is briefly unreachable, so a network hiccup degrades to
# "last known state" rather than a crash.
gh_list_tree <- function(force = FALSE) {
  if (USING_LOCAL_REPO) return(local_list_tree())
  cache_file <- file.path(CACHE_DIR, "_tree.json")

  if (!force && file.exists(cache_file)) {
    cached <- tryCatch(jsonlite::fromJSON(cache_file, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(cached)) return(cached)
  }

  resp <- tryCatch(httr::GET(API_TREE_URL, gh_ua), error = function(e) NULL)
  if (is.null(resp) || httr::http_error(resp)) {
    if (file.exists(cache_file)) {
      message("GitHub tree listing request failed; using the last cached listing.")
      cached <- tryCatch(jsonlite::fromJSON(cache_file, simplifyVector = FALSE), error = function(e) NULL)
      if (!is.null(cached)) return(cached)
    }
    stop(
      "Could not list ", GITHUB_OWNER, "/", GITHUB_REPO, "@", GITHUB_BRANCH,
      " from the GitHub API, and no cached listing exists at ", cache_file, ".",
      call. = FALSE
    )
  }

  txt <- httr::content(resp, as = "text", encoding = "UTF-8")
  writeLines(txt, cache_file)
  jsonlite::fromJSON(txt, simplifyVector = FALSE)
}

# Blob paths only (files, not tree/directory entries), as a plain character
# vector -- what build_index()/load_specimen_system()/load_trait_data() walk
# to discover which files exist, without ever touching local disk outside
# CACHE_DIR.
gh_blob_paths <- function(tree) {
  entries <- tree$tree
  is_blob <- vapply(entries, function(e) identical(e$type, "blob"), logical(1))
  vapply(entries[is_blob], function(e) e$path, character(1))
}

gh_blob_sizes <- function(tree) {
  entries <- tree$tree
  is_blob <- vapply(entries, function(e) identical(e$type, "blob"), logical(1))
  vapply(entries[is_blob], function(e) if (is.null(e$size)) NA_real_ else as.numeric(e$size), numeric(1))
}

# Fetches one file's raw bytes from GitHub and writes them to CACHE_DIR,
# mirroring the repo path. Returns the local cache path (so every downstream
# reader -- read_csv/read_excel/readLines -- keeps taking a normal file
# path) or NULL on a 404/network failure with nothing cached yet. A stale
# cache entry is served if a forced re-fetch fails, same fallback logic as
# gh_list_tree().
gh_fetch <- function(rel_path, force = FALSE) {
  if (USING_LOCAL_REPO) {
    p <- file.path(LOCAL_REPO_DIR, rel_path)
    return(if (file.exists(p)) p else NULL)
  }
  local_path <- file.path(CACHE_DIR, rel_path)
  if (!force && file.exists(local_path)) return(local_path)

  url <- paste0(RAW_BASE_URL, "/", utils::URLencode(rel_path))
  resp <- tryCatch(httr::GET(url, gh_ua), error = function(e) NULL)
  if (is.null(resp) || httr::http_error(resp)) {
    return(if (file.exists(local_path)) local_path else NULL)
  }

  dir.create(dirname(local_path), recursive = TRUE, showWarnings = FALSE)
  writeBin(httr::content(resp, "raw"), local_path)
  local_path
}

read_gh_csv <- function(rel_path, force = FALSE) {
  p <- gh_fetch(rel_path, force = force)
  if (is.null(p)) return(data.frame())
  tryCatch(
    read.csv(p, stringsAsFactors = FALSE, na.strings = c("", "NA"), check.names = FALSE),
    error = function(e) data.frame()
  )
}

# Generic tabular reader kept for parity with the original local-disk
# version; not currently called from app.R (no call site reads an arbitrary
# file into a data.frame outside the fixed lookups below), but any future
# feature that wants to preview an arbitrary repo file can call
# read_data_file(gh_fetch(rel_path)) rather than reinventing this switch.
read_data_file <- function(f) {
  if (is.null(f) || !file.exists(f)) return(NULL)
  ext <- tolower(tools::file_ext(f))
  tryCatch(
    switch(
      ext,
      csv = readr::read_csv(f, show_col_types = FALSE),
      tsv = readr::read_tsv(f, show_col_types = FALSE),
      xls = readxl::read_excel(f),
      xlsx = readxl::read_excel(f),
      NULL
    ),
    error = function(e) NULL
  )
}

match_terms <- function(values, query) {
  if (!length(values)) return(logical())
  terms <- strsplit(trimws(tolower(query)), "[[:space:]]+")[[1]]
  terms <- terms[nzchar(terms)]
  if (!length(terms)) return(rep(TRUE, length(values)))
  Reduce(`&`, lapply(terms, function(term) grepl(term, values, fixed = TRUE)))
}

make_fast_search_blob <- function(df) {
  if (!nrow(df) || !ncol(df)) return(character())
  clean_cols <- lapply(df, function(col) {
    col <- as.character(col)
    col[is.na(col) | col == "NA"] <- ""
    col
  })
  tolower(do.call(paste, c(clean_cols, sep = " ")))
}

# --------------------------------------------------
# REPOSITORY INDEX
# --------------------------------------------------

# Publisher-origin files (article and supplement PDFs, supplement downloads, saved web pages) left the public repository in data repository
# step 42 and are held in a private source repository. The public register _SOURCE_DISPOSITION/private_source_register.csv (column path)
# lists them. The Repository Explorer lists neither a registered path nor any PDF, so no link to a file that is not there remains, also
# when the cached tree listing is older than the move. An absent register hides nothing but the PDFs.
PRIVATE_SOURCE_REGISTER <- "_SOURCE_DISPOSITION/private_source_register.csv"

nfc_path <- function(x) {
  x <- as.character(x)
  if (requireNamespace("stringi", quietly = TRUE)) stringi::stri_trans_nfc(x) else x
}

load_private_source_paths <- function(force = FALSE) {
  reg <- read_gh_csv(PRIVATE_SOURCE_REGISTER, force)
  if (!nrow(reg) || !("path" %in% names(reg))) return(character())
  unique(nfc_path(reg$path))
}

build_index <- function(tree, hidden_paths = character()) {
  paths <- gh_blob_paths(tree)
  sizes <- gh_blob_sizes(tree)

  # Hide git internals, editor/session state, and OS/filesystem junk from the
  # browsable index -- none of it is comparative trait data. Dotfiles are
  # excluded by basename generally (matches normal file-browser convention:
  # .gitignore, .gitattributes, .DS_Store, .Rhistory, .fuse_hidden* -- the
  # last are FUSE-mounted-filesystem temp files left behind when a program
  # deletes an open file on a network/cloud-sync mount, arbitrary leftover
  # bytes never meant to be read); *.RData session dumps are excluded by
  # extension since they aren't dotfiles.
  basenames <- basename(paths)
  # Root-level planning/audit notes for maintaining the repo itself -- not
  # comparative trait data, so they don't belong in a data browser either.
  # (The audit note is moving from the root to _keys/: done locally on 2026-10-08,
  # on GitHub once pushed. Both paths are listed so it stays hidden either way.)
  internal_docs <- c("APP_PLAN.md", "AUDIT_brain_size_compatibility.md",
                     "_keys/AUDIT_brain_size_compatibility.md")
  keep <- !grepl("(^|/)([.]git|[.]Rproj[.]user)(/|$)", paths) &
    !startsWith(basenames, ".") &
    !grepl("[.]RData$", basenames) &
    !(paths %in% internal_docs) &
    !grepl("[.]pdf$", basenames, ignore.case = TRUE) &
    !(nfc_path(paths) %in% nfc_path(hidden_paths))
  paths <- paths[keep]; sizes <- sizes[keep]

  dplyr::tibble(
    relative_path = paths,
    size_kb = round(sizes / 1024, 1)
  ) |>
    dplyr::mutate(
      folder = dirname(relative_path),
      filename = basename(relative_path),
      extension = tolower(tools::file_ext(filename)),
      study_folder = vapply(
        strsplit(relative_path, "/", fixed = TRUE),
        function(x) if (length(x) >= 2) x[[1]] else "(root)",
        character(1)
      ),
      year = stringr::str_extract(study_folder, "(?:19|20)[0-9]{2}"),
      author = stringr::str_replace(study_folder, "_etal.*|__.*", ""),
      is_paper_folder = !startsWith(study_folder, "__"),
      github_url = paste0(GITHUB_BASE_URL, "/", relative_path)
    )
}

# --------------------------------------------------
# SPECIMEN SYSTEM LOADER
# --------------------------------------------------

load_specimen_system <- function(tree, force = FALSE) {
  key_dir <- "_keys/specimen_crosswalk"

  spec_crosswalk   <- read_gh_csv(file.path(key_dir, "specimen_crosswalk.csv"), force)
  fossil_crosswalk <- read_gh_csv(file.path(key_dir, "fossil_specimen_crosswalk.csv"), force)
  spec_sources     <- read_gh_csv(file.path(key_dir, "specimen_source_registry.csv"), force)
  taxon_concepts   <- read_gh_csv(file.path(key_dir, "taxon_concept_registry.csv"), force)
  external_links   <- read_gh_csv(file.path(key_dir, "specimen_external_links.csv"), force)
  collections      <- read_gh_csv("_keys/collection_registry.csv", force)
  fossil_comp      <- read_gh_csv(file.path(key_dir, "fossil_specimen_cerebellum_comparison.csv"), force)

  # Clean collection_group / collection_qualifier -- built by
  # _keys/build_collection_resolution.R from collection_registry.csv, so the
  # app never re-derives (or re-drifts) the raw `collection` string's meaning
  # itself. Joined onto the crosswalk here rather than shipping the raw
  # string alone: collection_group separates the actual holding collection
  # from the institute that hosts it (Hirnforschung hosts Stephan/Zilles, it
  # is not itself a fourth collection) and from the animal's source colony
  # (Yerkes is where the animal lived, not a holder -- it gets its own YERKES
  # group and never gets conflated with the Duesseldorf holding collection a
  # Yerkes-sourced animal's brain actually lives in).
  collection_resolution <- read_gh_csv("_keys/collection_resolution.csv", force)
  if (nrow(spec_crosswalk) && nrow(collection_resolution)) {
    res_idx <- match(spec_crosswalk$collection, collection_resolution$collection)
    spec_crosswalk$collection_group <- collection_resolution$collection_group[res_idx]
    spec_crosswalk$collection_qualifier <- collection_resolution$collection_qualifier[res_idx]
  } else {
    spec_crosswalk$collection_group <- NA_character_
    spec_crosswalk$collection_qualifier <- NA_character_
  }

  # Species-level accepted name for every resolved_taxon string, from
  # _keys/specimen_crosswalk/specimen_taxon_resolution.csv (built 2026-10-31).
  # resolved_taxon is kept verbatim (it may legitimately be a trinomial such
  # as Gorilla beringei graueri, or a genus-only label); accepted_name is the
  # species_reference name the rest of the database joins on, so the Species
  # filter and the cross-domain tabs group one animal under one name. Rows
  # whose resolution is still under review (status = review) keep their
  # resolved_taxon string as accepted_name -- so they stay selectable -- and
  # are tagged basis = "needs_review" so the inspector says so.
  taxon_resolution <- read_gh_csv(file.path(key_dir, "specimen_taxon_resolution.csv"), force)
  if (nrow(spec_crosswalk)) {
    if (nrow(taxon_resolution)) {
      res_idx <- match(spec_crosswalk$resolved_taxon, taxon_resolution$resolved_taxon)
      in_key <- !is.na(res_idx)
      resolved_ok <- in_key & taxon_resolution$status[res_idx] %in% "resolved"
      spec_crosswalk$accepted_name <- NA_character_
      spec_crosswalk$taxon_resolution_basis <- NA_character_
      spec_crosswalk$accepted_name[resolved_ok] <- taxon_resolution$accepted_name[res_idx[resolved_ok]]
      spec_crosswalk$taxon_resolution_basis[resolved_ok] <- taxon_resolution$basis[res_idx[resolved_ok]]
      review <- in_key & !resolved_ok
      spec_crosswalk$accepted_name[review] <- spec_crosswalk$resolved_taxon[review]
      spec_crosswalk$taxon_resolution_basis[review] <- "needs_review"
      # Anything the key does not cover (a new upstream row) falls back to
      # resolved_taxon itself so it is never silently dropped from the filter.
      miss <- !in_key & !is.na(spec_crosswalk$resolved_taxon)
      spec_crosswalk$accepted_name[miss] <- spec_crosswalk$resolved_taxon[miss]
      spec_crosswalk$taxon_resolution_basis[miss] <- "not in resolution key"
    } else {
      spec_crosswalk$accepted_name <- spec_crosswalk$resolved_taxon
      spec_crosswalk$taxon_resolution_basis <- NA_character_
    }
  }

  # Markdown notes: discovered from the GitHub tree listing (folder prefix +
  # .md extension) rather than list.files() on a local directory.
  note_dirs <- c("____Collections and Specimen notes", key_dir)
  blob_paths <- gh_blob_paths(tree)
  specimen_notes <- list()
  for (nd in note_dirs) {
    md_paths <- blob_paths[startsWith(blob_paths, paste0(nd, "/")) & grepl("[.]md$", blob_paths)]
    for (mp in md_paths) {
      nm <- basename(mp)
      if (nm %in% names(specimen_notes)) next
      p <- gh_fetch(mp, force = force)
      if (!is.null(p)) specimen_notes[[nm]] <- paste(readLines(p, warn = FALSE), collapse = "\n")
    }
  }

  # Published specimen-level measurement tables, at their fixed repo paths.
  pt_defs <- list(
    "MacLeod 2000 (Appendix I - 47 primates)" = "MacLeod__2000/MacLeod__2000_APPENDIXI.csv",
    "Smaers 2010 (Table 1 - Stephan specimens via Frahm)" =
      "Smaers_etal_2010/Smaers_etal_2010_Table1_Stephan_specimen_data_via_Frahm.csv",
    "de Sousa et al. 2010 (Table 1 - Hominoids)" = "deSousa_etal_2010/deSousa_etal_2010_Table1.csv",
    "Kochiyama et al. 2018 (Fossil Specimens Text)" =
      "Kochiyama_etal_2018/Kochiyama_etal_2018_FossilSpecimensText.csv",
    "Weaver 2001 (Table A-15 Fossils & Extant)" = "Weaver__2001/Weaver__2001_TableA-15.csv",
    "Barger et al. 2007 (Table 1 - Ape Amygdala)" = "Barger_etal_2007/Barger_etal_2007_Table1.csv",
    "Collins et al. 2016 (Table 1 - Chimpanzee Cortex)" = "Collins_etal_2016/Collins_etal_2016_Table1.csv",
    "Armstrong 1979 (Specimen Crosswalk)" = "Armstrong__1979/Armstrong__1979_specimen_crosswalk.csv",
    # Fobbs & Johnson 2011 catalogs the NMHM/AFIP-held collections; these are
    # the primary evidence behind several _keys/collection_registry.csv groups
    # (JOHNSON_MSU, MEYER_PHIPPS_JHU, CROSBY_UMICH) -- browsing them alongside
    # the Specimen Explorer's collection_group filter shows exactly what each
    # resolved group is grounded in.
    "Fobbs & Johnson 2011 (Table S1a - developmental specimens, diagnostic categories)" =
      "Fobbs_etal_2011/Fobbs_etal_2011_TableS1a.csv",
    "Fobbs & Johnson 2011 (Table S1b - species/study catalog)" =
      "Fobbs_etal_2011/Fobbs_etal_2011_TableS1b.csv",
    "Fobbs & Johnson 2011 (Table S2 - stains and sectioning catalog)" =
      "Fobbs_etal_2011/Fobbs_etal_2011_TableS2.csv",
    "Fobbs & Johnson 2011 (Table S3 - Johnson Michigan State collection)" =
      "Fobbs_etal_2011/Fobbs_etal_2011_TableS3.csv",
    "Fobbs & Johnson 2011 (Table S4 - Meyer-Phipps collection)" =
      "Fobbs_etal_2011/Fobbs_etal_2011_TableS4.csv",
    "Fobbs & Johnson 2011 (Table S5a - Huber-Crosby collection)" =
      "Fobbs_etal_2011/Fobbs_etal_2011_TableS5a.csv",
    "Fobbs & Johnson 2011 (Table S5b - Crosby-Lauer collection)" =
      "Fobbs_etal_2011/Fobbs_etal_2011_TableS5b.csv",
    # Zilles et al. 2011 catalogs the Duesseldorf Hirnforschung institute's
    # three brain collections -- the evidence behind the DUSSELDORF_HIRNFORSCHUNG
    # group (Stephan/Zilles/Zilles-Amunts share this one building).
    "Zilles et al. 2011 (Table S1 - Stephan/Zilles collection)" =
      "Zilles_etal_2011/Zilles_etal_2011_TableS1.csv",
    "Zilles et al. 2011 (Table S2 - Hirnforschung shared collection)" =
      "Zilles_etal_2011/Zilles_etal_2011_TableS2.csv",
    "Zilles et al. 2011 (Table S3 - Zilles/Amunts developmental sub-collection)" =
      "Zilles_etal_2011/Zilles_etal_2011_TableS3.csv",
    # Case tables kept next to the crosswalk: which studies used the gibbon
    # Disco, and the Glendenning-vs-Nudo green monkey (FSU) value comparison.
    "Disco (gibbon GPZ-5542) - public study list" =
      file.path(key_dir, "Disco_study_list_public.csv"),
    "Green monkey FSU - Glendenning vs Nudo value comparison" =
      file.path(key_dir, "Green_monkey_FSU_glendenning_vs_nudo.csv"),
    "Specimen taxon resolution key (resolved_taxon -> accepted_name)" =
      file.path(key_dir, "specimen_taxon_resolution.csv")
  )
  paper_tables <- list()
  for (lbl in names(pt_defs)) {
    d <- read_gh_csv(pt_defs[[lbl]], force)
    if (nrow(d) > 0) paper_tables[[lbl]] <- d
  }

  spec_search_blob <- make_fast_search_blob(spec_crosswalk)

  list(
    crosswalk = spec_crosswalk,
    fossil_crosswalk = fossil_crosswalk,
    sources = spec_sources,
    taxon_concepts = taxon_concepts,
    taxon_resolution = taxon_resolution,
    external_links = external_links,
    collections = collections,
    fossil_comp = fossil_comp,
    notes = specimen_notes,
    paper_tables = paper_tables,
    search_blob = spec_search_blob
  )
}

# --------------------------------------------------
# TRAIT DATA LOADER (HARMONIZED MERGES)
# --------------------------------------------------

# Reads the ONE table the database feeds to the apps, __compiled/
# compiled_long.csv.gz (built in the data repo by __compiled/build_compiled.R;
# the Evo-Trait-Data app reads the same file). Every trait value TraitExplorer shows in
# Trait Search, Species Coverage, Structure Profile and Trait Reconciliation
# comes from it. There is no fallback: if the file cannot be fetched or is not
# that table, stop and say so.
COMPILED_FEED <- "__compiled/compiled_long.csv.gz"
COMPILED_COLS <- c(Species = "character", Dataset = "character", Variable = "character",
                   Value = "character", Value_num = "numeric", Source = "character",
                   Items = "character", Source_details = "character", Teams = "character",
                   N_sources = "integer", Variable_raw = "character", Unit = "character",
                   Unit_raw = "character", population_verdict = "character",
                   domain = "character", measure_class = "character", Subspecies = "character")
# Columns kept when the table has them and filled with "" when it does not, so
# an older table still loads (they are not in colClasses, which would warn
# about an absent column). Hemispheres (added 2026-11-23) says that a value
# is 2 x one hemisphere (doubled), or one hemisphere as measured. region,
# layer, cell_type, measure and n_printed (data repository step 39) are filled
# for the cells of the eight Region Comparison datasets (REGION_DATASETS) and
# blank elsewhere; n_printed is the sum, over the reports that enter the cell,
# of the sample sizes those reports print (blank where none prints one).
COMPILED_OPTIONAL <- c(Hemispheres = "character", region = "character", layer = "character",
                       cell_type = "character", measure = "character", n_printed = "character")

load_compiled_feed <- function(force = FALSE) {
  from <- if (USING_LOCAL_REPO) LOCAL_REPO_DIR else paste0(GITHUB_OWNER, "/", GITHUB_REPO, "@", GITHUB_BRANCH)
  p <- gh_fetch(COMPILED_FEED, force = force)
  if (is.null(p))
    stop("Could not fetch ", COMPILED_FEED, " from ", from, ". TraitExplorer takes every trait value ",
         "from that one file; it is built in the data repo by __compiled/build_compiled.R.", call. = FALSE)
  # the optional columns present in the file are read as text too (n_printed "100000" must not become 1e+05)
  in_file <- tryCatch(names(read.csv(p, nrows = 1, check.names = FALSE)), error = function(e) character())
  d <- tryCatch(read.csv(p, colClasses = c(COMPILED_COLS, COMPILED_OPTIONAL[names(COMPILED_OPTIONAL) %in% in_file]),
                         check.names = FALSE, stringsAsFactors = FALSE),
                error = function(e) conditionMessage(e))
  if (!is.data.frame(d) || !nrow(d) || !all(names(COMPILED_COLS) %in% names(d)))
    stop(COMPILED_FEED, " from ", from, " is not the compiled table (", if (is.data.frame(d))
         paste0(nrow(d), " rows; columns needed: ", paste(names(COMPILED_COLS), collapse = ", ")) else d,
         ").", call. = FALSE)
  for (cl in names(COMPILED_OPTIONAL)) {
    if (!cl %in% names(d)) d[[cl]] <- rep("", nrow(d))
    d[[cl]] <- as.character(d[[cl]])
    d[[cl]][is.na(d[[cl]])] <- ""
  }
  d[c(names(COMPILED_COLS), names(COMPILED_OPTIONAL))]
}

# Display names for source datasets: _keys/dataset_labels.csv (Dataset,
# display_label, note) in the data repo. Where the app lists datasets, a dataset
# with a row there is shown under its display_label; one without a row, or a
# missing key, under its own name. Returns a named vector, Dataset -> label.
load_dataset_labels <- function(force = FALSE) {
  k <- read_gh_csv("_keys/dataset_labels.csv", force)
  if (!nrow(k) || !all(c("Dataset", "display_label") %in% names(k))) return(setNames(character(0), character(0)))
  k <- k[!is.na(k$Dataset) & !is.na(k$display_label), , drop = FALSE]
  setNames(as.character(k$display_label), k$Dataset)
}
dataset_display <- function(x, labels) {
  d <- unname(labels[as.character(x)])
  ifelse(is.na(d) | !nzchar(d), as.character(x), d)
}
# A category value as shown: a blank one is named, as in the Evo-Trait-Data app.
category_value <- function(x, blank) { x <- as.character(x); x[is.na(x) | !nzchar(x)] <- blank; x }

# The eight datasets of the compiled table that Region Comparison lists, under the domain tag the tab and
# _keys/anatomy_crosswalk.csv use (data repository step 39: the tab reads the compiled table alone).
REGION_DATASETS <- c(GLI = "Grey-level index", weights = "Brain-part weights",
                     volumes = "Brain-structure volumes", cellcounts = "Cell counts",
                     cortical_layers = "Cortical layer thickness",
                     cell_morphology = "Cell type, size & morphology",
                     CMR = "Cerebral metabolic rate",
                     cortical_areas = "Cortical areas & surfaces")

load_trait_data <- function(compiled, force = FALSE) {
  # Trait Search and Species Coverage: the compiled table. Variables are found
  # and grouped by its two category columns, shown as "Domain" and
  # "Measure_class" (domain and measure_class of _keys/variable_definitions.csv).
  # "Dataset" is the merge a value came from: provenance. It stays as a column
  # and as a filter (dataset_tables: one full-column table per source dataset)
  # and is never used as a category.
  dataset_tables <- split(compiled, compiled$Dataset)
  dataset_tables <- lapply(dataset_tables, function(d) { rownames(d) <- NULL; d })
  combined_df <- data.frame(
    Domain = category_value(compiled$domain, "Unclassified"),
    Measure_class = category_value(compiled$measure_class, "other"),
    Species = compiled$Species, Subspecies = compiled$Subspecies, Hemispheres = compiled$Hemispheres,
    Variable = compiled$Variable, Value = compiled$Value,
    Units = ifelse(is.na(compiled$Unit), "", compiled$Unit), Source = compiled$Source,
    Dataset = compiled$Dataset,
    stringsAsFactors = FALSE
  )
  # Species names in the compiled table are already harmonised by the builder
  # (aliases and NCBI's homotypic synonyms; __compiled/species_names.csv).
  species_keys <- load_species_keys(force)
  combined_search_blob <- make_fast_search_blob(combined_df)

  # Region Comparison: the served cells of the eight REGION_DATASETS, from the compiled table alone.
  anatomy_keys <- load_anatomy_keys(force)
  region_tbl <- tryCatch(
    build_region_table(compiled, anatomy_keys),
    error = function(e) {
      message("Region table could not be built: ", conditionMessage(e))
      # keep the reason so the Region Comparison tab can show it
      structure(data.frame(), build_error = conditionMessage(e))
    }
  )

  list(
    dataset_tables = dataset_tables,
    dataset_labels = load_dataset_labels(force),
    combined = combined_df,
    search_blob = combined_search_blob,
    species_keys = species_keys,
    anatomy_keys = anatomy_keys,
    region = region_tbl
  )
}

# --------------------------------------------------
# HARMONIZED VALUES (Evo-Trait-Data app labels) -- for the Structure Profile and
# Trait Reconciliation tabs
# --------------------------------------------------
# The values are the compiled table itself: the same rows, labels and datasets
# the Evo-Trait-Data app shows, because both apps read the one file. TraitExplorer no
# longer carries a port of the app's loader or reads a feed list. Every
# source column is served under its compiled label (data repository step 30:
# the map, __compiled/item_columns.csv, and fill-only derived traits,
# __compiled/derived_traits.csv; _keys/variable_canonical.csv is retired). The
# owner's decisions on pairs of labels (keep_separate, structure_alias) are in
# __compiled/label_decisions.csv and are shown next to each pair.

load_harmonized_values <- function(compiled, force = FALSE) {
  values <- data.frame(Species = compiled$Species, Dataset = compiled$Dataset, Variable = compiled$Variable,
                       Value = compiled$Value, Value_num = compiled$Value_num,
                       Source = compiled$Source, Unit = compiled$Unit,
                       Hemispheres = compiled$Hemispheres, stringsAsFactors = FALSE)
  values <- values[!is.na(values$Value) & nzchar(values$Value) & values$Value != "NA", , drop = FALSE]
  vardef <- read_gh_csv("_keys/variable_definitions.csv", force)
  decisions <- read_gh_csv("__compiled/label_decisions.csv", force)
  if (!nrow(vardef)) vardef <- NULL
  first <- values[!duplicated(values$Variable), c("Variable", "Dataset")]
  meta <- sr_label_meta(first$Variable, first$Dataset, vardef)
  srows <- sr_structure_rows(values, meta)
  cands <- tryCatch(sr_candidates(values, meta, decisions), error = function(e) {
    message("Reconciliation candidates not built: ", conditionMessage(e)); data.frame()
  })
  list(values = values, meta = meta, structure_rows = srows,
       species_choices = sr_species_choices(srows), candidates = cands)
}

# --------------------------------------------------
# SPECIMEN LOOKUP HELPERS (pure functions over already-loaded data)
# --------------------------------------------------

lookup_specimen_measurements <- function(canonical, p_id = NA, alt_ids = NA, name = NA, paper_tables = list()) {
  res <- list()
  split_alts <- if (!is.na(alt_ids) && is.character(alt_ids) && nzchar(alt_ids)) {
    strsplit(alt_ids, "[; ]+")[[1]]
  } else character()
  all_ids <- unique(c(canonical, p_id, split_alts, name))
  all_ids <- all_ids[!is.na(all_ids) & nzchar(all_ids) & all_ids != "NA"]
  if (!length(all_ids)) return(res)

  if ("MacLeod 2000 (Appendix I - 47 primates)" %in% names(paper_tables)) {
    d <- paper_tables[["MacLeod 2000 (Appendix I - 47 primates)"]]
    mask <- Reduce(`|`, lapply(all_ids, function(id) {
      grepl(id, paste(d$primary_identifier, d$specimen_name, d$alternate_identifiers, d$specimen), fixed = TRUE)
    }))
    if (any(mask)) {
      cols <- intersect(c("primary_identifier", "specimen_name", "species", "brain_weight_g", "fixed_volume_cm3", "body_weight_kg", "collection_source", "cause_of_death"), names(d))
      res[["MacLeod 2000 (Appendix I)"]] <- d[mask, cols, drop = FALSE]
    }
  }

  if ("de Sousa et al. 2010 (Table 1 - Hominoids)" %in% names(paper_tables)) {
    d <- paper_tables[["de Sousa et al. 2010 (Table 1 - Hominoids)"]]
    mask <- Reduce(`|`, lapply(all_ids, function(id) grepl(id, d$code, fixed = TRUE)))
    if (any(mask)) {
      cols <- intersect(c("code", "species", "collection", "brain_mass_g", "brain_volume_cm3", "left_V1_volume_cm3", "left_LGN_volume_cm3", "neocortex_volume_cm3"), names(d))
      res[["de Sousa et al. 2010 (Table 1)"]] <- d[mask, cols, drop = FALSE]
    }
  }

  if ("Smaers 2010 (Table 1 - Stephan specimens via Frahm)" %in% names(paper_tables)) {
    d <- paper_tables[["Smaers 2010 (Table 1 - Stephan specimens via Frahm)"]]
    mask <- Reduce(`|`, lapply(all_ids, function(id) grepl(id, paste(d$specimen_key, d$catalogue_number), fixed = TRUE)))
    if (any(mask)) {
      cols <- intersect(c("specimen_key", "species", "catalogue_number", "total_brain_volume_mm3", "neopallium_volume_mm3", "basal_ganglia_volume_mm3"), names(d))
      res[["Smaers et al. 2010 (Table 1)"]] <- d[mask, cols, drop = FALSE]
    }
  }

  if ("Kochiyama et al. 2018 (Fossil Specimens Text)" %in% names(paper_tables)) {
    d <- paper_tables[["Kochiyama et al. 2018 (Fossil Specimens Text)"]]
    mask <- Reduce(`|`, lapply(all_ids, function(id) grepl(id, d$Specimen, fixed = TRUE)))
    if (any(mask)) {
      cols <- intersect(c("Specimen", "Species", "date_mean_yBP", "Cerebrum_Vol.cc", "Cerebellum_Vol.cc", "Cerebellum_Cerebrum_ratio"), names(d))
      res[["Kochiyama et al. 2018"]] <- d[mask, cols, drop = FALSE]
    }
  }

  if ("Weaver 2001 (Table A-15 Fossils & Extant)" %in% names(paper_tables)) {
    d <- paper_tables[["Weaver 2001 (Table A-15 Fossils & Extant)"]]
    clean_ids <- unique(c(all_ids, sub(" [0-9]+$", "", all_ids)))
    mask <- Reduce(`|`, lapply(clean_ids, function(id) grepl(id, d$Specimen, fixed = TRUE)))
    if (any(mask)) {
      cols <- intersect(c("Specimen", "Group_label", "CBLM_cc", "BoMass_kg", "BrMass_g"), names(d))
      res[["Weaver 2001 (Table A-15)"]] <- d[mask, cols, drop = FALSE]
    }
  }

  if ("Barger et al. 2007 (Table 1 - Ape Amygdala)" %in% names(paper_tables)) {
    d <- paper_tables[["Barger et al. 2007 (Table 1 - Ape Amygdala)"]]
    mask <- Reduce(`|`, lapply(all_ids, function(id) grepl(id, paste(d$specimen_name, d$specimen_id), fixed = TRUE)))
    if (any(mask)) {
      cols <- intersect(c("specimen_name", "specimen_id", "species", "sex", "age", "amygdala_volume_mm3"), names(d))
      res[["Barger et al. 2007 (Table 1)"]] <- d[mask, cols, drop = FALSE]
    }
  }

  res
}

# Which specimen note (dossier) is relevant to a crosswalk row. Two passes:
# (1) a small set of hand-written routing rules for the well-known cases;
# (2) a generic fallback that scans every note's text for the row's canonical
# id, primary identifier, or house name -- so a note added upstream (e.g. the
# green monkey or Sherwood/Karl notes) is surfaced without an app change.
# `notes` is the named list from load_specimen_system(); only notes that
# actually exist are ever returned.
lookup_specimen_dossier <- function(canonical, note_text = "", published_taxon = "", resolved_taxon = "",
                                    primary_id = "", specimen_name = "", notes = list()) {
  available <- names(notes)
  pick <- function(nm) if (!length(available) || nm %in% available) nm else NULL
  blob <- paste(canonical, note_text, published_taxon, resolved_taxon)
  hit <- NULL
  if (grepl("PONGO", canonical, ignore.case = TRUE) || grepl("Pongo", blob, ignore.case = TRUE)) {
    hit <- pick("Pongo_specimen_note.md")
  } else if (grepl("DISCO|5542", canonical, ignore.case = TRUE) || grepl("Disco", blob, ignore.case = TRUE)) {
    hit <- pick("Disco_gibbon_specimen_note.md")
  } else if (canonical %in% c("Cro-Magnon 1", "Qafzeh 9", "Skhul 5", "Mlade\u010d 1", "Amud 1", "La Chapelle-aux-Saints 1", "La Ferrassie 1") ||
      grepl("early Homo sapiens|Neanderthal|fossil hominin", blob, ignore.case = TRUE)) {
    hit <- pick("EarlyHomoSapiens_fossil_vs_extant_specimen_note.md")
  } else if (grepl("Kaas|Young|Collins|11_38|Turner", blob, ignore.case = TRUE)) {
    hit <- pick("Kaas_Young_Collins_specimen_overlap_note.md")
  } else if (grepl("Chlorocebus|green monkey|Glendenning|Nudo", blob, ignore.case = TRUE)) {
    hit <- pick("Green_monkey_FSU_specimen_note.md")
  } else if (grepl("Sherwood|Karl", blob, ignore.case = TRUE)) {
    hit <- pick("Sherwood2020_Karl2024_specimen_note.md")
  }
  if (!is.null(hit)) return(hit)

  # Generic pass: any note that mentions this animal's id or name.
  keys <- unique(c(canonical, primary_id, specimen_name))
  keys <- keys[!is.na(keys) & nzchar(keys) & keys != "NA" & nchar(keys) >= 4]
  if (length(keys) && length(notes)) {
    for (nm in available) {
      txt <- notes[[nm]]
      if (any(vapply(keys, function(k) grepl(k, txt, fixed = TRUE), logical(1)))) return(nm)
    }
  }
  NULL
}

# --------------------------------------------------
# SPECIES NAME HARMONIZATION (shared keys)
# --------------------------------------------------

# Builds one lookup: printed/variant species string -> the name the data repository serves,
# from __compiled/species_names.csv (written by the data repository's builder: the hand-kept
# _keys/species_display_aliases.csv plus NCBI's homotypic synonyms, one name per NCBI taxon).
# An older data repository without that file falls back to the aliases alone. Everything not
# covered maps to itself. Also returns the common-name table from _keys/species_cohorts.csv,
# used only for display ("Mus musculus (House mouse)") -- never for joining; its names are
# mapped the same way so a renamed species keeps its common name.
load_species_keys <- function(force = FALSE) {
  served    <- read_gh_csv("__compiled/species_names.csv", force)
  aliases   <- read_gh_csv("_keys/species_display_aliases.csv", force)
  cohorts   <- read_gh_csv("_keys/species_cohorts.csv", force)
  alias_map <- if (nrow(served) && all(c("name", "served_as") %in% names(served))) {
    stats::setNames(as.character(served$served_as), as.character(served$name))
  } else if (nrow(aliases) && all(c("variant", "canonical") %in% names(aliases))) {
    stats::setNames(as.character(aliases$canonical), as.character(aliases$variant))
  } else character()
  common <- if (nrow(cohorts) && all(c("species_sci", "common_name") %in% names(cohorts))) {
    cohorts <- cohorts[!is.na(cohorts$species_sci) & !is.na(cohorts$common_name), ]
    sci <- as.character(cohorts$species_sci)
    hit <- match(sci, names(alias_map)); sci[!is.na(hit)] <- unname(alias_map[hit[!is.na(hit)]])
    keep <- !duplicated(sci)
    stats::setNames(as.character(cohorts$common_name)[keep], sci[keep])
  } else character()
  list(alias_map = alias_map, common_names = common)
}

# "Mus musculus (House mouse)" when a common name is known, else the binomial.
species_display_label <- function(x, species_keys) {
  cn <- species_keys$common_names[x]
  ifelse(is.na(cn), x, paste0(x, " (", cn, ")"))
}

# --------------------------------------------------
# REGION-LEVEL TABLE (cross-domain, within-species comparisons)
# --------------------------------------------------

# One long table with one row per served cell (species, subspecies, label) of the
# eight REGION_DATASETS, so that two different kinds of measurement of the SAME
# structures in the SAME species can be paired -- e.g. mouse regional glucose
# metabolism (CMR) against mouse regional neuron numbers (cell counts). It is read
# from the compiled table alone (data repository step 39): Value is the table's value,
# the one Trait Search shows, Structure the table's region, Term the label, Measure,
# Unit and n the table's measure, Unit and n_printed. Structure names are harmonised
# through one upstream key:
#   _keys/anatomy_crosswalk.csv (domain, term) -> concept, link_class
# A structure with no crosswalk row keeps its own name as the concept, so
# domains that already spell a structure identically still pair up; the
# `link_class` column tells the user whether a pairing is 'direct',
# 'proxy' (overlapping / containing definitions) or 'own name' (unreviewed).
load_anatomy_keys <- function(force = FALSE) {
  list(anatomy_crosswalk = read_gh_csv("_keys/anatomy_crosswalk.csv", force))
}

# The picker's measure text of one cell: the table's measure, with the cell type and
# the layer where the domain names them in the picker (cell morphology: "soma_volume
# fusiform_L6 LVI"; cortical layers: "absolute thickness LII"; grey-level index:
# "GLI_granular").
region_measure_text <- function(domain, measure, layer, cell_type) {
  out <- measure
  cm <- domain == "cell_morphology"
  out[cm] <- trimws(gsub("[[:space:]]+", " ", paste(measure, cell_type, ifelse(nzchar(layer), paste0("L", layer), ""))[cm]))
  cl <- domain == "cortical_layers"; out[cl] <- paste0(measure[cl], " L", layer[cl])
  gl <- domain == "GLI"; out[gl] <- paste0(measure[gl], "_", layer[gl])
  out
}

# Cells without a numeric value (text and interval values, 180 cell-morphology cells) are not listed;
# neither are cells of these datasets whose label has no region (attribute cells_without_region).
build_region_table <- function(compiled, anatomy_keys) {
  ax <- anatomy_keys$anatomy_crosswalk
  tag <- names(REGION_DATASETS)[match(compiled$Dataset, REGION_DATASETS)]
  numeric_cell <- !is.na(tag) & is.finite(compiled$Value_num)
  has_region <- numeric_cell & !is.na(compiled$region) & nzchar(compiled$region)
  if (!any(has_region))
    stop("the compiled table has no region columns (region, layer, cell_type, measure, n_printed; data repository step 39) ",
         "for the datasets of Region Comparison. If the data repository has them, use 'Refresh data from GitHub'.", call. = FALSE)
  d <- compiled[has_region, , drop = FALSE]; tag <- tag[has_region]
  out <- data.frame(
    Domain = tag,
    Subspecies = d$Subspecies,
    Structure = d$region,
    Term = d$Variable,
    Measure = region_measure_text(tag, d$measure, d$layer, d$cell_type),
    Unit = ifelse(is.na(d$Unit), "", d$Unit),
    Value = d$Value_num,
    Source = d$Source,
    n = d$n_printed,
    Hemispheres = d$Hemispheres,
    Species = d$Species,
    stringsAsFactors = FALSE
  )

  # Concept + link class from the anatomy crosswalk. Domain names in the
  # crosswalk: volumes, cellcounts, CMR, weights, cortical_areas, GLI,
  # cortical_layers. A term may link to several concepts (Striatum ->
  # Striatum / Caudate / Putamen / Basal_ganglia); keep every link as its own
  # row so each concept sees it, and tag the link class.
  if (nrow(ax)) {
    ax_dom <- ax$domain
    ax_term <- as.character(ax$term)
    ax_key <- paste(ax_dom, ax_term, sep = "|")
    # cellcounts / weights / CMR link by structure name; volumes / cortical_areas by variable label
    row_key_term <- paste(out$Domain, out$Term, sep = "|")
    row_key_struct <- paste(out$Domain, out$Structure, sep = "|")
    linked <- list()
    for (k in seq_len(nrow(ax))) {
      m <- which(row_key_term == ax_key[k] | row_key_struct == ax_key[k])
      if (!length(m)) next
      sub <- out[m, ]
      sub$Concept <- ax$concept[k]
      sub$link_class <- ax$link_class[k]
      sub$link_relation <- ax$relation[k]
      linked[[length(linked) + 1L]] <- sub
    }
    linked_df <- if (length(linked)) do.call(rbind, linked) else out[0, ]
    has_link <- row_key_term %in% ax_key | row_key_struct %in% ax_key
    own <- out[!has_link, ]
    if (nrow(own)) {
      own$Concept <- own$Structure
      own$link_class <- "own name"
      own$link_relation <- "same (name not yet reviewed in anatomy_crosswalk)"
    }
    out <- rbind(linked_df, own)
  } else {
    out$Concept <- out$Structure
    out$link_class <- "own name"
    out$link_relation <- NA_character_
  }
  rownames(out) <- NULL
  # A readable variable label used in the pickers: "CMR: CMRgl (umol/100g/min)"
  out$VariableKey <- paste0(out$Domain, ": ", out$Measure, ifelse(is.na(out$Unit) | !nzchar(out$Unit), "", paste0(" (", out$Unit, ")")))
  attr(out, "cells_without_region") <- sum(numeric_cell & !has_region)
  out
}

# --------------------------------------------------
# TOP-LEVEL LOAD
# --------------------------------------------------

# Runs the whole GitHub-only pipeline. force_tree re-lists the repo (picks up
# added/removed/renamed files); force_content also re-downloads every fixed
# file load_specimen_system()/load_trait_data() read (crosswalks, paper
# tables, the compiled table, which also feeds the region table, markdown notes) -- a few dozen
# small requests, fast enough to run on every refresh. It does NOT bulk
# re-fetch the Repository Explorer's file contents; those are pulled lazily,
# one at a time, only when a user clicks Download.
# __compiled/label_renames.csv: old labels and the labels that serve their traits now (data repository step 34).
# An absent file gives NULL, and the apps then change nothing.
load_label_register <- function(force = FALSE) sr_label_register(read_gh_csv("__compiled/label_renames.csv", force = force))

load_all_data <- function(force_tree = FALSE, force_content = FALSE) {
  tree <- gh_list_tree(force = force_tree)
  compiled <- load_compiled_feed(force = force_content)
  list(
    tree = tree,
    index_tbl = build_index(tree, hidden_paths = load_private_source_paths(force = force_content)),
    specimen_data = load_specimen_system(tree, force = force_content),
    trait_data = load_trait_data(compiled, force = force_content),
    harmonized = load_harmonized_values(compiled, force = force_content),
    label_register = load_label_register(force = force_content),
    loaded_at = Sys.time()
  )
}
