# =====================================================================
# paths.R: a fallback for scripts run outside the contract. It sets
# project_dir, the manuscript's folders and sync_paper(); HILDA_ROOT decides
# the root, as in 00_contract.R.
# =====================================================================

# ONE ROOT, AND HILDA_ROOT DECIDES IT.
ROOT_DEFAULT  <- getwd()
PAPER_DEFAULT <- file.path(ROOT_DEFAULT, "els-cas-templates")

project_dir <- local({
  .e <- Sys.getenv("HILDA_ROOT")
  .p <- if (nzchar(.e)) .e else ROOT_DEFAULT
  if (!dir.exists(.p))
    stop("The project root does not exist: ", .p,
         "\n  Set HILDA_ROOT, or fix ROOT_DEFAULT in paths.R. Nothing below ",
         "is meaningful until this is right.", call. = FALSE)
  normalizePath(.p, winslash = "/", mustWork = FALSE)
})

# HILDA_ROOT IS EXPORTED IF IT WAS NOT SET, so 00_contract.R derives the
# same PROJ_ROOT from the same value. Without this the contract falls back
# to its own hard-coded default, and the two can disagree again in exactly
# the way that split the ledgers.
if (!nzchar(Sys.getenv("HILDA_ROOT"))) {
  Sys.setenv(HILDA_ROOT = project_dir)
  cat("HILDA_ROOT was unset; exported as ", project_dir,
      "\n  so 00_contract.R derives the same root.\n", sep = "")
} else if (!identical(normalizePath(Sys.getenv("HILDA_ROOT"), winslash = "/",
                                    mustWork = FALSE), project_dir)) {
  cat("NOTE: HILDA_ROOT is set and differs from ROOT_DEFAULT. The variable\n",
      "      wins, here and in the contract.\n", sep = "")
}

OUTDIR    <- file.path(project_dir, "output", "designs")
TD_DIR    <- file.path(project_dir, "handoff")

# THE MANUSCRIPT'S INPUTS SIT BESIDE THE MANUSCRIPT, not under project_dir.
MANUSCRIPT <- local({
  .c <- character(0)
  if (dir.exists(PAPER_DEFAULT))
    .c <- list.files(PAPER_DEFAULT, pattern = "^Motherhood_training.*\\.tex$",
                     full.names = TRUE)
  if (!length(.c))
    .c <- list.files(project_dir, pattern = "^Motherhood_training.*\\.tex$",
                     recursive = TRUE, full.names = TRUE)
  .c <- .c[!grepl("/(superseded|run_logs)/", .c)]
  if (!length(.c)) return(NA_character_)
  .c[order(file.info(.c)$mtime, decreasing = TRUE)][1]
})
TEXFILE <- MANUSCRIPT
TEXROOT <- if (is.na(MANUSCRIPT)) getwd() else dirname(MANUSCRIPT)

# TEXDIR AND FIGDIR ARE THE CONTRACT'S, NOT THE MANUSCRIPT'S.
TEXDIR <- if (exists("DIR_TABLES"))  DIR_TABLES  else
  file.path(project_dir, "output", "tables")
FIGDIR <- if (exists("DIR_FIGURES")) DIR_FIGURES else
  file.path(project_dir, "figures")
PAPER_TEX <- file.path(TEXROOT, "tables")
PAPER_FIG <- file.path(TEXROOT, "figures")
for (.d in c(TEXDIR, FIGDIR, PAPER_TEX, PAPER_FIG))
  if (!dir.exists(.d)) dir.create(.d, recursive = TRUE)

# ---------------------------------------------------------------------
# sync_paper()  -  copy the built artefacts into the manuscript's tree
# ---------------------------------------------------------------------
sync_paper <- function(what = c("tables", "figures"), quiet = FALSE) {
  what <- match.arg(what, c("tables", "figures"), several.ok = TRUE)
  .n_ok <- .n_skip <- 0L
  for (w in what) {
    .from <- if (w == "tables") TEXDIR else FIGDIR
    .to   <- if (w == "tables") PAPER_TEX else PAPER_FIG
    .pat  <- if (w == "tables") "[.]tex$" else "[.](pdf|png)$"
    .f <- list.files(.from, .pat, full.names = TRUE)
    if (!length(.f)) next
    for (p in .f) {
      .bad <- w == "tables" &&
        any(grepl("tofill", readLines(p, warn = FALSE), fixed = TRUE))
      if (.bad) {
        if (!quiet)
          cat("  *** NOT SYNCED:", basename(p),
              "contains \\tofill. The copy already in the paper is kept.\n")
        .n_skip <- .n_skip + 1L
      } else {
        file.copy(p, file.path(.to, basename(p)), overwrite = TRUE)
        .n_ok <- .n_ok + 1L
      }
    }
  }
  if (!quiet)
    cat(sprintf("  sync_paper: %d copied, %d withheld -> %s\n",
                .n_ok, .n_skip, TEXROOT))
  invisible(c(copied = .n_ok, withheld = .n_skip))
}

PANEL     <- file.path(project_dir, "hilda_panel_data_W12_W24_slim.rds")
ADDENDUM  <- file.path(project_dir, "output", "fte_experience",
                       "panel_fte_addendum.rds")
# WHERE paper_tables.R WRITES IT, which is TEXDIR.
MACROS    <- file.path(TEXDIR, "data_section_numbers.tex")

for (.d in c(OUTDIR, dirname(ADDENDUM)))
  if (!dir.exists(.d)) dir.create(.d, recursive = TRUE)

cat("project_dir : ", project_dir, "\n", sep = "")
cat("scripts in  : ", getwd(), "\n", sep = "")
for (.n in c("PANEL", "ADDENDUM", "MACROS")) {
  .p <- get(.n)
  cat(sprintf("%-12s: %s  %s\n", .n, .p,
              if (file.exists(.p)) "found" else "*** MISSING ***"))
}
cat("OUTDIR      : ", OUTDIR, "\n", sep = "")
cat("MANUSCRIPT  : ", if (is.na(MANUSCRIPT)) "*** NOT FOUND" else MANUSCRIPT,
    "\n", sep = "")
cat("TEXDIR      : ", TEXDIR, "   (built here)\n", sep = "")
cat("FIGDIR      : ", FIGDIR, "   (built here)\n", sep = "")
cat("PAPER_TEX   : ", PAPER_TEX, "   (synced here)\n", sep = "")
cat("PAPER_FIG   : ", PAPER_FIG, "   (synced here)\n", sep = "")
if (is.na(MANUSCRIPT))
  cat("  No Motherhood_training*.tex under ", project_dir, ".\n",
      "  TEXDIR and FIGDIR fall back to the working directory, and the\n",
      "  manuscript will not find what they hold. Set MANUSCRIPT by hand.\n",
      sep = "")
rm(.n, .p)
