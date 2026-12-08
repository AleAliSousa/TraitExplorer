# test_label_renames.R -- headless test of the old-label handling of TraitExplorer (data repository step 34).
# Usage: Rscript test_label_renames.R PATH-TO-DATA-REPOSITORY [label] [OUT.csv]
# The repository folder must hold __compiled/compiled_long.csv.gz; with __compiled/label_renames.csv the test checks the
# register, without it that the app is unchanged. Loads the whole table through the app's own loader, resolves every
# registered old label (OUT.csv lists what each one resolves to), then runs Trait Search and Reconciliation with an old
# label through shiny::testServer. Prints one line per check; an error is a failure.
args <- commandArgs(TRUE); repo <- args[1]; label <- if (length(args) > 1) args[2] else "TEST"; out_csv <- if (length(args) > 2) args[3] else ""
stopifnot(nzchar(repo), dir.exists(repo)); Sys.setenv(TRAIT_DATA_LOCAL_DIR = repo)
suppressPackageStartupMessages({library(shiny); library(dplyr)})
app_dir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1]), mustWork = FALSE))
if (is.na(app_dir) || !file.exists(file.path(app_dir, "app.R"))) app_dir <- getwd()
setwd(app_dir)
env <- new.env(); suppressMessages(sys.source("app.R", envir = env))
ck <- function(name, cond) { if (!isTRUE(cond)) stop("FAILED: ", name, call. = FALSE); cat(sprintf("[%s] ok  %s\n", label, name)) }
h <- env$initial_data$harmonized
cmp <- file.path(repo, "__compiled", "compiled_long.csv.gz")
hd <- names(read.csv(cmp, nrows = 1, check.names = FALSE))
v <- read.csv(cmp, colClasses = ifelse(hd %in% c("Variable", "Value"), "character", "NULL"), check.names = FALSE, na.strings = character(0), encoding = "UTF-8")
n_file <- nrow(v); n_values <- sum(!is.na(v$Value) & nzchar(v$Value) & v$Value != "NA")
cat(sprintf("[%s] compiled rows in the file=%d, with a value=%d; harmonized values=%d labels served=%d\n", label, n_file, n_values, nrow(h$values), length(unique(h$values$Variable))))
ck("the app loads every row of the table", nrow(h$values) == n_values)
regf <- file.path(repo, "__compiled", "label_renames.csv"); reg <- env$initial_data$label_register
if (!file.exists(regf)) {
  ck("no register file: the app has no register and searches as before", is.null(reg) && identical(env$sr_rewrite_label_query("Body_mass_Galan2019 (g)", reg)$query, "Body_mass_Galan2019 (g)"))
  cat(sprintf("[%s] test_label_renames.R: no register in %s; nothing else to test\n", label, repo)); quit(status = 0)
}
raw <- read.csv(regf, colClasses = "character", check.names = FALSE, na.strings = character(0))
ck(sprintf("the app read the register (%d rows)", nrow(raw)), !is.null(reg) && nrow(reg) == nrow(raw))
served <- unique(h$values$Variable)
res <- env$sr_resolve_labels(raw$old_label, reg, served)
still <- sum(raw$old_label %in% served)
cat(sprintf("[%s] old labels: %d registered, %d still served by this table; resolved as %s\n", label, nrow(raw), still,
            paste(names(table(res$status)), as.integer(table(res$status)), collapse = ", ")))
if (nzchar(out_csv)) { o <- cbind(res[c("input", "status", "label", "kind", "step")], still_served = res$input %in% served, note = res$note); write.csv(o, out_csv, row.names = FALSE, na = "") }
ck("a registered label that the table still serves stays current", all(res$status[res$input %in% served] == "current"))
ck("every other old label resolves to a label of this table, or is derived", all(res$status[!res$input %in% served] %in% c("renamed", "retired", "derived")))
ck("no old label resolves to another old label", !any(res$label[res$status != "current"] %in% raw$old_label))
gone <- raw[!raw$old_label %in% served & raw$kind == "rename", , drop = FALSE]
ret <- raw[!raw$old_label %in% served & raw$kind == "retired_copy" & !startsWith(raw$replaced_by, "derived:"), , drop = FALSE]
cnt <- function(session_fn) NULL
testServer(env$server, {
  session$setInputs(trait_domain = "All Domains (Combined)", trait_class = "All measure classes", trait_dataset = "All source datasets",
                    trait_column = "All fields", trait_limit = 100000, trait_search = "")
  hits <- function(q) { session$setInputs(trait_search = q); attr(trait_results(), "match_count") }
  ck("label_register is in the session state", !is.null(rv$label_register) && nrow(rv$label_register) == nrow(raw))
  if (nrow(gone)) {
    pairs <- head(gone, 12)
    for (i in seq_len(nrow(pairs))) {
      n_new <- hits(pairs$new_label[i]); n_old <- hits(pairs$old_label[i])
      ck(sprintf("Trait Search: old '%s' finds what '%s' finds (%d)", pairs$old_label[i], pairs$new_label[i], n_new), n_new > 0 && n_old == n_new)
    }
    ck("Trait Search: old label inside a longer text", hits(paste("Pan", pairs$old_label[1])) == hits(paste("Pan", pairs$new_label[1])))
  } else cat(sprintf("[%s] no renamed label is absent from this table: Trait Search rewrite not exercised\n", label))
  if (nrow(ret)) {
    tg <- ret[ret$replaced_by %in% served, , drop = FALSE]
    if (nrow(tg)) { i <- 1; ck(sprintf("Trait Search: retired copy '%s' finds what '%s' finds", tg$old_label[i], tg$replaced_by[i]), hits(tg$old_label[i]) == hits(tg$replaced_by[i]) && hits(tg$replaced_by[i]) > 0) }
  }
  ck("Trait Search: a label the table serves is searched as typed", hits(served[1]) > 0)
  session$setInputs(tr_verdict = env$SR_VERDICTS, tr_kind = "all", tr_search = "", tr_tol = 10)
  base_n <- nrow(tr_filtered())
  if (nrow(gone)) {
    n_pairs <- vapply(seq_len(nrow(gone)), function(i) { session$setInputs(tr_search = gone$old_label[i]); a <- nrow(tr_filtered())
      session$setInputs(tr_search = gone$new_label[i]); b <- nrow(tr_filtered()); if (a == b) b else -1L }, integer(1))
    ck(sprintf("Reconciliation 'Variable contains': for each of the %d renamed labels the old name lists what the new name lists (%d of them in some pair)", nrow(gone), sum(n_pairs > 0)), all(n_pairs >= 0))
  }
  ck("Reconciliation: empty search lists every pair", base_n > 0)
  # the address ?label=OLD
  ck("address parser reads ?label=", identical(env$sr_labels_from_url("?label=Body_mass_Galan2019%20(g)"), "Body_mass_Galan2019 (g)"))
  if (nrow(gone)) {
    pick <- open_old_label_url(paste0("?label=", utils::URLencode(gone$old_label[1], reserved = TRUE), "|", utils::URLencode(ret$old_label[1], reserved = TRUE)))
    ck(sprintf("address ?label=%s opens Trait Search at '%s'", gone$old_label[1], gone$new_label[1]), identical(pick, gone$new_label[1]))
    ck("an address without ?label= does nothing", is.null(open_old_label_url("")) && is.null(open_old_label_url("?other=1")))
  }
})
cat(sprintf("[%s] test_label_renames.R finished\n", label))
