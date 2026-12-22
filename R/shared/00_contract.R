# =============================================================================
# 00_contract.R, the handoff protocol. Source it first, before 00compat.R and
# everything else. It sets the project root and its folders, the shared
# helpers, the registry (td_put, td_get) and the analysis frame (td_frame),
# which applies the sample rule.
# =============================================================================

# --- Namespace protection (avoid MASS/stats masking dplyr verbs) ------
# Defined once here. Delete the copy at the head of the other four scripts;
# four identical copies are harmless but they invite a fifth that is not.
select <- dplyr::select;       filter    <- dplyr::filter
mutate <- dplyr::mutate;       slice     <- dplyr::slice
recode <- dplyr::recode;       rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange <- dplyr::arrange;     count     <- dplyr::count;  lag <- dplyr::lag

# =============================================================================
# 0. ONE ROOT: HILDA_ROOT, or the working directory, and every folder below it.
PROJ_ROOT_FROM <- if (nzchar(Sys.getenv("HILDA_ROOT"))) "HILDA_ROOT" else "default"
PROJ_ROOT <- normalizePath(
  Sys.getenv("HILDA_ROOT", getwd()),
  winslash = "/", mustWork = FALSE)

if (!dir.exists(PROJ_ROOT))
  stop("PROJ_ROOT does not exist: ", PROJ_ROOT,
       "\n  Set HILDA_ROOT, or fix the default in 00_contract.R. Nothing ",
       "below is meaningful until this is right.", call. = FALSE)

.wd_now   <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
.same_dir <- function(a, b)
  identical(tolower(sub("/+$", "", a)), tolower(sub("/+$", "", b)))
if (file.exists(file.path(.wd_now, "00_contract.R")) &&
    !.same_dir(.wd_now, PROJ_ROOT) &&
    !isTRUE(getOption("hilda_allow_root_mismatch", FALSE))) {
  stop("This session runs in ", .wd_now, ", which is a copy of the project,",
       "\n  but PROJ_ROOT is ", PROJ_ROOT, " (from ", PROJ_ROOT_FROM, ").",
       "\n  The run would read one copy and write the other. Set HILDA_ROOT",
       "\n  to the copy you mean, or setwd() into it, and restart R.",
       "\n  options(hilda_allow_root_mismatch = TRUE) allows a deliberate split.",
       call. = FALSE)
}
rm(.wd_now, .same_dir)

DIR_R       <- file.path(PROJ_ROOT, "R")
DIR_DATA    <- file.path(PROJ_ROOT, "data")
DIR_DESIGNS <- file.path(PROJ_ROOT, "output", "designs")
DIR_RESULTS <- file.path(PROJ_ROOT, "output", "results")
DIR_TABLES  <- file.path(PROJ_ROOT, "output", "tables")

# WORK THAT IS NOT A DELIVERABLE, and needs somewhere that is not beside one.
# pre_analysis_diagnostics.R writes six .tex fragments and a csv, of which
# exactly one window's worth is ever kept: they are a triage step whose whole
# purpose is that most of them are discarded.
DIR_DIAG    <- file.path(PROJ_ROOT, "output", "diagnostics")

# DIR_FIGURES IS DEFINED BELOW, not here, because it is now derived from the
# manuscript's location and MANUSCRIPT is set further down. See the block
# after PAPER_FIGURES.

# THE MANUSCRIPT, AND THE FOLDER IT READS.
MANUSCRIPT   <- file.path(PROJ_ROOT, "els-cas-templates",
                          "Motherhood_training_v10.21.tex")
PAPER_TABLES <- file.path(dirname(MANUSCRIPT), "tables")

# And its figures folder.
PAPER_FIGURES <- file.path(dirname(MANUSCRIPT), "figures")

# AND THERE IS ONLY ONE FIGURES FOLDER, WHICH IS THAT ONE.
DIR_FIGURES <- PAPER_FIGURES

if (!file.exists(MANUSCRIPT))
  cat("  NOTE: MANUSCRIPT does not exist:\n        ", MANUSCRIPT,
      "\n        Update it here when the draft is renamed.\n", sep = "")


# =============================================================================
# THE REPORTED WAGE-PATH WINDOW
WAGE_K_LO  <- -8L
WAGE_K_HI  <-  10L
WAGE_K_REF <-  -1L


if (!(WAGE_K_REF >= WAGE_K_LO && WAGE_K_REF <= WAGE_K_HI))
  stop("WAGE_K_REF = ", WAGE_K_REF, " is outside [", WAGE_K_LO,
       ", ", WAGE_K_HI, "].",
       call. = FALSE)


TD_DIR  <- file.path(PROJ_ROOT, "handoff")
LOG_DIR <- file.path(PROJ_ROOT, "run_logs")

for (.d in c(DIR_DATA, DIR_DESIGNS, DIR_RESULTS, DIR_FIGURES, DIR_TABLES,
             DIR_DIAG, TD_DIR, LOG_DIR))
  if (!dir.exists(.d)) dir.create(.d, recursive = TRUE, showWarnings = FALSE)
rm(.d)

# td_out("designs", "training_ledger.csv") rather than file.path(OUTDIR, ...).
# A module names WHAT KIND of output it writes and not where it goes, so the
# layout changes here alone.
td_out <- function(kind = c("designs", "results", "figures", "tables",
                            "data", "logs", "handoff", "diagnostics"), ...) {
  kind <- match.arg(kind)
  file.path(switch(kind,
                   designs = DIR_DESIGNS, results = DIR_RESULTS,
                   figures = DIR_FIGURES, tables  = DIR_TABLES,
                   data    = DIR_DATA,    logs    = LOG_DIR,
                   handoff = TD_DIR,      diagnostics = DIR_DIAG), ...)
}

# .out_path() IS td_out("results", ...)
.out_path <- function(f) td_out("results", f)


# BACK-COMPATIBILITY, DELIBERATELY TEMPORARY.
OUTDIR      <- DIR_DESIGNS
TD_OUTDIR   <- DIR_DESIGNS
project_dir <- PROJ_ROOT

# ---- legacy locations, reported and NOT moved -----------------------
# Advisory by design.
.td_legacy <- c(
  file.path(path.expand("~"), "..", "Documents - Copy", "Y2025",
            "HILDA_project", "training_designs"),
  file.path(PROJ_ROOT, "training_designs"),
  file.path(PROJ_ROOT, "figures"),
  file.path(PROJ_ROOT, "output", "figures"),
  file.path(dirname(MANUSCRIPT), "figs"))
.td_legacy <- .td_legacy[dir.exists(.td_legacy)]
# A path that resolves to a directory still in use is not legacy. Compared
# after normalisation because PROJ_ROOT/figures and the manuscript's figures
# folder are different strings that could, on another tree, be one directory.
.td_live <- normalizePath(c(DIR_DESIGNS, DIR_FIGURES, DIR_RESULTS,
                            DIR_TABLES, DIR_DIAG), mustWork = FALSE)
.td_legacy <- .td_legacy[!normalizePath(.td_legacy, mustWork = FALSE)
                         %in% .td_live]
if (length(.td_legacy)) {
  cat("\n  LEGACY ARTEFACT DIRECTORIES STILL PRESENT. Nothing writes them now:\n")
  for (.p in .td_legacy)
    cat(sprintf("    %s  (%d files)\n", normalizePath(.p, mustWork = FALSE),
                length(list.files(.p, recursive = TRUE))))
  cat("  Move anything you still want into the folder that replaces it,\n",
      "  then delete them. Designs go to ", DIR_DESIGNS, ";\n",
      "  figures to ", DIR_FIGURES, ".\n", sep = "")
  rm(.p)
}
rm(.td_legacy, .td_live)

# =============================================================================
# PER-SCRIPT LOGGING
# td_log_open() / td_log_close() wrap a script in its own transcript.
if (!exists(".TD_LOG", envir = globalenv()) ||
    !is.environment(get(".TD_LOG", envir = globalenv())))
  assign(".TD_LOG", new.env(parent = emptyenv()), envir = globalenv())
.TD_LOG <- get(".TD_LOG", envir = globalenv())

if (!exists(".TD_SINK_BASE", envir = globalenv()))
  assign(".TD_SINK_BASE", sink.number(), envir = globalenv())

# The loggers nest.
td_log_open <- function(script, echo = TRUE) {
  # CLEAN UP A LOG LEFT OPEN BY A FAILED RUN, before deciding whether this call
  # is nested.
  .base <- if (exists(".TD_SINK_BASE", envir = globalenv()))
    get(".TD_SINK_BASE", envir = globalenv()) else 0L
  if (!exists("depth", envir = .TD_LOG) && sink.number() > .base) {
    cat("  log: found", sink.number() - .base, "open sink(s) above the\n")
    cat("  caller's baseline of", .base, "and unaccounted for by the\n")
    cat("  registry, so a previous run died without closing its log.\n")
    cat("  Unwinding to the baseline, which leaves the caller's sink alone.\n")
    # sink.number(type = "message") RETURNS A CONNECTION NUMBER, NOT A COUNT,
    # and stderr is connection 2.
    if (sink.number(type = "message") > 2L) sink(type = "message")
    while (sink.number() > .base) sink()
  }
  # A CALLER'S SINK IS INHERITED, not replaced. Without this the master opens
  # a second file under RUN_ALL.R and the driver's log ends where the master
  # begins, which is what the 31 August logs show.
  if (!exists("depth", envir = .TD_LOG) && sink.number() > 0L) {
    assign("depth",  1L,      envir = .TD_LOG)
    assign("script", script,  envir = .TD_LOG)
    assign("file",   NA_character_, envir = .TD_LOG)
    assign("inherited", TRUE, envir = .TD_LOG)
    cat("  log: ", script, " inherits the caller's sink; no separate file,\n",
        "       so the run stays in one record.\n", sep = "")
    return(invisible(NA_character_))
  }
  if (exists("depth", envir = .TD_LOG)) {
    assign("depth", get("depth", envir = .TD_LOG) + 1L, envir = .TD_LOG)
    cat("  log: ", script, " inherits ",
        get("script", envir = .TD_LOG), "'s log (nested).\n", sep = "")
    return(invisible(get("file", envir = .TD_LOG)))
  }
  ts <- format(Sys.time(), "%Y%m%d_%H%M%S")
  f  <- file.path(LOG_DIR, sprintf("%s_%s.log", tools::file_path_sans_ext(script), ts))
  con <- file(f, open = "wt")
  assign("con", con, envir = .TD_LOG)
  assign("file", f, envir = .TD_LOG)
  assign("t0", Sys.time(), envir = .TD_LOG)
  assign("script", script, envir = .TD_LOG)
  assign("depth", 1L, envir = .TD_LOG)
  # AND AN EXIT HOOK, so the next failure does not leave this state behind.
  # The loader and RUN_FIGURES_EDA.R already do this; the contract's own
  # logger did not, which is why the cleanup above was needed at all.
  # on.exit cannot be used: it registers on the current frame, and this
  # function returns immediately.
  reg.finalizer(globalenv(), function(e) {
    if (exists("con", envir = .TD_LOG)) try(td_log_close("stopped"), silent = TRUE)
  }, onexit = TRUE)
  assign("sk_out", sink.number(), envir = .TD_LOG)
  assign("sk_msg", sink.number(type = "message"), envir = .TD_LOG)
  sink(con, split = echo)
  sink(con, type = "message")
  cat(strrep("=", 78), "\n", sep = "")
  cat(script, "  started ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n", sep = "")
  cat(strrep("=", 78), "\n\n", sep = "")
  invisible(f)
}

td_log_close <- function(status = "completed") {
  # AN INHERITED SINK IS RELEASED, NOT CLOSED, and the registry is cleared so
  # the next call in this session sees no open log. Without the clear, `depth`
  # would persist across the re-source the registry now survives, and a later
  # standalone run would nest onto a log that does not exist.
  if (isTRUE(mget("inherited", envir = .TD_LOG,
                  ifnotfound = list(FALSE))$inherited)) {
    rm(list = intersect(c("depth", "script", "file", "inherited"),
                        ls(envir = .TD_LOG, all.names = TRUE)),
       envir = .TD_LOG)
    return(invisible(NULL))
  }
  if (!exists("con", envir = .TD_LOG)) return(invisible(NULL))
  # A nested close only decrements. The script that opened the log is the
  # one that closes it.
  dep <- if (exists("depth", envir = .TD_LOG)) get("depth", envir = .TD_LOG) else 1L
  if (dep > 1L) {
    assign("depth", dep - 1L, envir = .TD_LOG)
    return(invisible(NULL))
  }
  el <- round(as.numeric(difftime(Sys.time(), get("t0", envir = .TD_LOG),
                                  units = "secs")))
  cat("\n", strrep("=", 78), "\n", sep = "")
  cat(get("script", envir = .TD_LOG), "  ", status,
      " in ", el, "s\n", sep = "")
  cat(strrep("=", 78), "\n", sep = "")
  # Unwind to the depth this log FOUND, not to zero. A caller outside the
  # contract may hold sinks of its own and they are not ours to remove.
  .so <- if (exists("sk_out", envir = .TD_LOG)) get("sk_out", envir = .TD_LOG) else 0L
  .sm <- if (exists("sk_msg", envir = .TD_LOG)) get("sk_msg", envir = .TD_LOG) else 0L
  # ONE conditional call, not a loop: there is at most one message sink and
  # sink.number(type = "message") is a connection number floored at 2
  # (stderr), so a while() over it cannot terminate once it reaches the
  # floor. Comparing against a captured .sm made this safe by accident;
  # writing it as a loop invited the copy that was not.
  if (sink.number(type = "message") > max(.sm, 2L)) sink(type = "message")
  while (sink.number() > .so) sink()
  try(close(get("con", envir = .TD_LOG)), silent = TRUE)
  cat("log: ", get("file", envir = .TD_LOG), " (", el, "s)\n", sep = "")
  rm(list = ls(.TD_LOG), envir = .TD_LOG)
  invisible(NULL)
}

# Safety net: if a script errors, the sinks are still open and every
# subsequent message disappears into a closed file. This restores them.
td_log_rescue <- function() {
  # Same correction: `> 0` on a connection number that floors at 2 spins
  # forever. td_log_rescue() is the thing you call when a run has already
  # gone wrong, so an infinite loop here would be found at the worst moment.
  if (sink.number(type = "message") > 2L) sink(type = "message")
  while (sink.number() > 0) sink()
  invisible(NULL)
}

.TD <- new.env(parent = emptyenv())   # the registry
.TD_SEALED <- character(0)            # names that may not be redefined

# =============================================================================
# 1. SHARED HELPERS
# POWER and ALPHA are the project's, not a script's.
POWER <- 0.80
ALPHA <- 0.05

# Vectorised. `if` errors on a condition of length > 1 in R 4.2+, and every
# real call site passes a column.
mde <- function(se, power = POWER, alpha = ALPHA)
  ifelse(is.finite(se) & se > 0,
         (stats::qnorm(1 - alpha / 2) + stats::qnorm(power)) * se,
         NA_real_)

# Women-minus-men (or any two-path) gap. Variances add because the two paths
# are fitted on disjoint persons; that is the only case this is valid for and
# the name should not be reused for a within-sample contrast.
gap <- function(a, b, keys = c("event_time", "att", "se")) {
  e <- intersect(a[[keys[1]]], b[[keys[1]]])
  data.frame(
    event_time = e,
    gap = a[[keys[2]]][match(e, a[[keys[1]]])] - b[[keys[2]]][match(e, b[[keys[1]]])],
    se  = sqrt(a[[keys[3]]][match(e, a[[keys[1]]])]^2 +
                 b[[keys[3]]][match(e, b[[keys[1]]])]^2))
}

fmt_est <- function(est, se, digits = 4) {
  m <- mde(se)
  sprintf(paste0("%+.", digits, "f (SE %.", digits, "f) MDE %.", digits, "f%s"),
          est, se, m,
          if (is.finite(m) && abs(est) < m) "  [below MDE]" else "")
}

# --- sealing ----------------------------------------------------------
# After td_seal("mde"), a later `mde <- function(...)` in a sourced script
# still overwrites the binding — R gives no way to prevent that without
# lockBinding on globalenv, which breaks too much else. What td_check_seals()
# does is DETECT it, and it is called at the end of every script.
td_seal <- function(...) {
  nm <- c(...)
  for (n in nm)
    if (exists(n, envir = globalenv()))
      assign(paste0(".TD_SEAL_", n), get(n, envir = globalenv()), envir = .TD)
  .TD_SEALED <<- union(.TD_SEALED, nm)
  invisible(nm)
}

td_check_seals <- function(context = "") {
  bad <- character(0)
  for (n in .TD_SEALED) {
    key <- paste0(".TD_SEAL_", n)
    if (!exists(key, envir = .TD)) next
    if (!exists(n, envir = globalenv())) { bad <- c(bad, paste0(n, " (gone)")); next }
    if (!identical(get(n, envir = globalenv()), get(key, envir = .TD)))
      bad <- c(bad, n)
  }
  if (length(bad)) {
    # PRINT BEFORE STOPPING, and flush.
    cat("\n", strrep("!", 78), "\n", sep = "")
    cat("CONTRACT: SEALED OBJECT(S) REDEFINED",
        if (nzchar(context)) paste(" BY", context) else "", "\n", sep = "")
    cat("  ", paste(bad, collapse = ", "), "\n", sep = "")
    # SAY WHAT IT BECAME, not just that it changed.
    for (.b in bad) {
      .n <- sub(" \\(gone\\)$", "", .b)
      if (!exists(.n, envir = globalenv())) next
      .now <- get(.n, envir = globalenv())
      .was <- get(paste0(".TD_SEAL_", .n), envir = .TD)
      cat(sprintf("    %s: sealed as %s", .n,
                  if (is.function(.was))
                    paste0("function(", paste(names(formals(.was)), collapse = ", "), ")")
                  else paste0(class(.was)[1], " length ", length(.was))), "\n", sep = "")
      cat(sprintf("       now %s", 
                  if (is.function(.now))
                    paste0("function(", paste(names(formals(.now)), collapse = ", "), ")")
                  else paste0(class(.now)[1], " length ", length(.now),
                              if (length(.now) && length(.now) <= 6)
                                paste0(": ", paste(utils::head(as.character(.now), 6),
                                                   collapse = ", ")) else "")), "\n", sep = "")
      if (!is.function(.now) && is.function(.was))
        cat("       -> a FUNCTION became data. Look for a for-loop variable,\n",
            "          an assign(), or a column pulled out of a data frame.\n", sep = "")
      else if (is.function(.now) && is.function(.was))
        cat("       -> a RIVAL DEFINITION. Delete it and use the contract's.\n")
    }
    rm(.b, .n, .now, .was)
    cat("  Change the shared helper in 00_contract.R. Do not shadow it\n")
    cat("  locally: the last definition sourced wins and no call site says\n")
    cat("  which one it got.\n")
    cat(strrep("!", 78), "\n", sep = "")
    if (exists("con", envir = .TD_LOG))
      try(flush(get("con", envir = .TD_LOG)), silent = TRUE)
    stop("contract: sealed object(s) redefined", if (nzchar(context))
      paste0(" by ", context) else "", ": ", paste(bad, collapse = ", "),
      ". A shared helper must be changed in 00_contract.R, not shadowed ",
      "locally: the last definition sourced wins and no call site says so.",
      call. = FALSE)
  }
  invisible(TRUE)
}

td_seal("mde", "gap", "POWER", "ALPHA")

# THE PATHS ARE SEALED TOO, and for the same reason the helpers are.
td_seal("PROJ_ROOT", "TD_DIR", "LOG_DIR", "DIR_DATA", "DIR_DESIGNS",
        "DIR_RESULTS", "DIR_FIGURES", "DIR_TABLES", "DIR_DIAG", "td_out",
        "TD_SAMPLE_LO", "TD_SAMPLE_HI", "TD_SAMPLE_RULE",
        "WAGE_K_LO", "WAGE_K_HI", "WAGE_K_REF", ".out_path",
        "MANUSCRIPT", "PAPER_TABLES", "PAPER_FIGURES")

# =============================================================================
# 2. THE REGISTRY
# Backed by disk so a script runs standalone (cold: reads the file) and under
# the master (warm: reads the registry).
td_put <- function(key, value, persist = TRUE) {
  assign(key, value, envir = .TD)
  if (persist)
    saveRDS(value, file.path(TD_DIR, paste0(key, ".rds")))
  invisible(value)
}

td_has <- function(key)
  exists(key, envir = .TD, inherits = FALSE) ||
  file.exists(file.path(TD_DIR, paste0(key, ".rds")))

td_get <- function(key, default = NULL) {
  if (exists(key, envir = .TD, inherits = FALSE)) return(get(key, envir = .TD))
  f <- file.path(TD_DIR, paste0(key, ".rds"))
  if (file.exists(f)) {
    v <- readRDS(f); assign(key, v, envir = .TD); return(v)
  }
  default
}

# Forgetting a key needs the session copy cleared as well as the file.
td_forget <- function(...) {
  keys <- c(...)
  if (!length(keys)) keys <- c("frame", "ev")
  gone <- character(0)
  for (k in keys) {
    if (exists(k, envir = .TD, inherits = FALSE)) {
      rm(list = k, envir = .TD); gone <- c(gone, paste0(k, " (memory)"))
    }
    f <- file.path(TD_DIR, paste0(k, ".rds"))
    if (file.exists(f) && unlink(f) == 0L) gone <- c(gone, paste0(k, " (disk)"))
  }
  cat("  td_forget: ",
      if (length(gone)) paste(gone, collapse = ", ") else "nothing to drop",
      "\n", sep = "")
  invisible(gone)
}

# Assert inputs AT THE TOP of the script that needs them. The failure this
# replaces is a NULL travelling 600 lines and surfacing as an unrelated
# subscript error.
td_require <- function(..., context = "") {
  need <- c(...)
  miss <- need[!vapply(need, td_has, logical(1))]
  if (length(miss))
    stop("contract: ", if (nzchar(context)) paste0(context, " ") else "",
         "requires ", paste(miss, collapse = ", "),
         " but no such object is in the registry or in ", TD_DIR, "/. ",
         "Run the script that produces it first, or td_put() it by hand.",
         call. = FALSE)
  invisible(TRUE)
}

# =============================================================================
# 3. THE ANALYSIS FRAME, RESOLVED ONCE
TD_FRAME_FILES <- file.path(c(DIR_DATA, PROJ_ROOT, "."),
                            "hilda_panel_data_W12_W24_slim.rds")

# THE COLUMNS A SHARED FRAME MUST CARRY, checked on every fresh resolve.
# need_cols in each td_frame() call states what THAT script needs.
TD_FRAME_MUST_HAVE <- c("person_id", "wave", "female", "age",
                        "experience_years", "employed",
                        "educ_years", "fulltime", "had_child_this_wave")

# THE ANALYSIS RESTRICTION LIVES HERE, set by TD_SAMPLE_LO, TD_SAMPLE_HI and
# TD_SCREEN.
.td_env <- function(nm, default) {
  v <- trimws(Sys.getenv(nm, ""))
  if (nzchar(v)) v else default
}
TD_SCREEN <- tolower(.td_env("TD_SCREEN", "off"))
if (!TD_SCREEN %in% c("on", "off"))
  stop("TD_SCREEN must be \"on\" or \"off\"; got \"", Sys.getenv("TD_SCREEN"),
       "\".", call. = FALSE)
TD_SCREEN_ON <- identical(TD_SCREEN, "on")
TD_SAMPLE_LO <- suppressWarnings(as.numeric(.td_env("TD_SAMPLE_LO", "10")))
TD_SAMPLE_HI <- suppressWarnings(as.numeric(.td_env("TD_SAMPLE_HI", "35")))
rm(.td_env)
if (is.na(TD_SAMPLE_LO) || is.na(TD_SAMPLE_HI) || TD_SAMPLE_LO > TD_SAMPLE_HI)
  stop("TD_SAMPLE_LO/HI must be numbers with LO <= HI; got ",
       Sys.getenv("TD_SAMPLE_LO", "10"), " and ",
       Sys.getenv("TD_SAMPLE_HI", "35"), call. = FALSE)
# The screen's own rule, applied or not, and the rule in force.
TD_SAMPLE_RULE_SCREEN  <- sprintf("between(age - experience_years, %g, %g)",
                                  TD_SAMPLE_LO, TD_SAMPLE_HI)
TD_SAMPLE_RULE_DEFAULT <- "none"
TD_SAMPLE_RULE <- if (TD_SCREEN_ON) TD_SAMPLE_RULE_SCREEN else "none"
if (TD_SCREEN_ON) {
  cat("\n  *** SCREENED RUN: ", TD_SAMPLE_RULE,
      "\n      This is the sensitivity run. Its estimates are NOT the paper's",
      "\n      main estimates, and clean_session_run.R will not build the paper from it.\n",
      sep = "")
} else if (nzchar(Sys.getenv("TD_SAMPLE_LO")) || nzchar(Sys.getenv("TD_SAMPLE_HI"))) {
  cat("\n  NOTE: TD_SAMPLE_LO or TD_SAMPLE_HI is set, but TD_SCREEN is off, so\n",
      "  no screen applies. Set TD_SCREEN=on to screen at those bounds.\n",
      sep = "")
}
td_seal("TD_SCREEN", "TD_SCREEN_ON", "TD_SAMPLE_LO", "TD_SAMPLE_HI",
        "TD_SAMPLE_RULE", "TD_SAMPLE_RULE_SCREEN", "TD_SAMPLE_RULE_DEFAULT")

# write_breakdown decides whether screen_removals_by_group.csv is written. NA
# keeps the old behaviour: written when the screen is on and removes rows.
# td_frame() passes TRUE, so with the screen off the rows it would remove are
# written once per fresh frame. Other callers, which may pass a subset of the
# frame, cannot overwrite that count.
td_apply_sample_rule <- function(d, write_breakdown = NA) {
  # READ ANY EXISTING STAMP FIRST, because d is reassigned by the subset
  # below and the attribute would go with it.
  .prev_n <- attr(d, "rows_before_screen")
  .prev_p <- attr(d, "persons_before_screen")
  n0 <- nrow(d)
  p0 <- if ("person_id" %in% names(d)) length(unique(d$person_id)) else NA_integer_
  # SCREENING A SCREENED FRAME MUST NOT OVERWRITE THE STAMP. On 9 September
  # a frame went through this twice, the second pass stamped the post-screen
  # count as the pre-screen one, and \ExtractRows went blank in the paper.
  # The earliest stamp is the true pre-screen count, so it wins.
  .stamp <- function(x) {
    attr(x, "td_sample_rule")        <- TD_SAMPLE_RULE
    attr(x, "rows_before_screen")    <- if (!is.null(.prev_n)) .prev_n else n0
    attr(x, "persons_before_screen") <- if (!is.null(.prev_p)) .prev_p else p0
    attr(x, "screen_rule")           <- TD_SAMPLE_RULE
    x
  }
  if (!all(c("age", "experience_years") %in% names(d))) {
    if (!TD_SCREEN_ON) {
      cat("  sample rule: none | ", format(n0, big.mark = ","), " rows kept",
          " (age or experience_years absent, so nothing is counted)\n", sep = "")
      return(.stamp(d))
    }
    cat("  sample rule: SKIPPED, age or experience_years absent from this\n")
    cat("  frame. The narrow training file drops columns; if this is the\n")
    cat("  frame estimates run on, they are NOT on the analysis sample.\n")
    return(d)
  }
  .gap  <- d$age - d$experience_years
  .miss <- is.na(d$age) | is.na(d$experience_years)
  .lo   <- !.miss & .gap <  TD_SAMPLE_LO
  .hi   <- !.miss & .gap >  TD_SAMPLE_HI
  keep  <- if (TD_SCREEN_ON) !.miss & !.lo & !.hi else rep(TRUE, n0)
  # WHICH BOUND BITES, AND FOR WHOM.
  .scr <- NULL
  if (any(.lo | .hi)) {
    .gcol <- intersect(c("grp_life", "group_ever", "grp"), names(d))[1]
    .g <- if (!is.na(.gcol)) as.character(d[[.gcol]]) else
      if ("female" %in% names(d))
        ifelse(d$female == 1, "female", "male") else "all"
    .g[is.na(.g)] <- "unknown"
    .bound <- ifelse(.lo, sprintf("below %g", TD_SAMPLE_LO),
                     ifelse(.hi, sprintf("above %g", TD_SAMPLE_HI), "kept"))
    .drop  <- .bound != "kept"
    .scr <- as.data.frame(table(bound = .bound[.drop], group = .g[.drop]),
                          stringsAsFactors = FALSE)
    names(.scr)[3] <- "person_waves"
    .scr <- .scr[.scr$person_waves > 0, , drop = FALSE]
    .scr$grouping <- if (!is.na(.gcol)) .gcol else "female"
    .tot <- as.data.frame(table(group = .g), stringsAsFactors = FALSE)
    names(.tot)[2] <- "group_person_waves"
    .scr <- merge(.scr, .tot, by = "group", all.x = TRUE)
    .scr$pct_of_group <- round(100 * .scr$person_waves /
                                 .scr$group_person_waves, 2)
    # applied says whether these rows were removed or only counted.
    .scr$applied <- TD_SCREEN_ON
    .scr$rule    <- TD_SAMPLE_RULE_SCREEN
    .scr <- .scr[order(.scr$bound, -.scr$person_waves), , drop = FALSE]
  }
  d <- d[keep, , drop = FALSE]
  if (TD_SCREEN_ON) {
    cat(sprintf("  sample rule: %s | %s -> %s rows (-%s)\n", TD_SAMPLE_RULE,
                format(n0, big.mark = ","), format(nrow(d), big.mark = ","),
                format(n0 - nrow(d), big.mark = ",")))
    cat(sprintf("    below %g: %s | above %g: %s | age or experience NA: %s\n",
                TD_SAMPLE_LO, format(sum(.lo), big.mark = ","), TD_SAMPLE_HI,
                format(sum(.hi), big.mark = ","),
                format(sum(.miss), big.mark = ",")))
  } else {
    cat(sprintf("  sample rule: none | %s rows kept\n",
                format(n0, big.mark = ",")))
    cat(sprintf(paste0("    not applied: %s would remove %s",
                       " (below %g: %s, above %g: %s); age or experience NA,",
                       " kept: %s\n"),
                TD_SAMPLE_RULE_SCREEN, format(sum(.lo | .hi), big.mark = ","),
                TD_SAMPLE_LO, format(sum(.lo), big.mark = ","), TD_SAMPLE_HI,
                format(sum(.hi), big.mark = ","),
                format(sum(.miss), big.mark = ",")))
  }
  .write <- if (is.na(write_breakdown)) TD_SCREEN_ON else isTRUE(write_breakdown)
  if (.write && !is.null(.scr) && nrow(.scr) && exists("DIR_DESIGNS") &&
      dir.exists(DIR_DESIGNS)) {
    print(.scr, row.names = FALSE)
    utils::write.csv(.scr, file.path(DIR_DESIGNS, "screen_removals_by_group.csv"),
                     row.names = FALSE)
    cat("    wrote screen_removals_by_group.csv",
        if (TD_SCREEN_ON) "" else " (rows the screen would remove; none removed)",
        "\n", sep = "")
  }
  d <- .stamp(d)
  # A RULE THAT REMOVES NOTHING, WHEN A SCREEN IS ON, is either a frame
  # already screened or a rule that does not bite, and the stamp is
  # worthless in the first case. With no screen, removing nothing is the
  # point and says nothing about the frame.
  if (TD_SCREEN_ON && n0 == nrow(d) && is.null(.prev_n))
    cat("  *** the rule removed nothing, so this frame was probably screened\n",
        "      before it arrived. rows_before_screen now records the POST-\n",
        "      screen count and \\ExtractRows cannot be written from it.\n",
        "      Rebuild from the panel with no screened frame in the way:\n",
        "        rm(panel); td_forget()\n",
        sep = "")
  d
}

td_frame <- function(need_cols = c("person_id", "wave", "female"),
                     context = "") {
  src <- NULL; d <- NULL; from_registry <- FALSE
  if (td_has("frame")) {
    d <- td_get("frame"); src <- "registry key `frame`"; from_registry <- TRUE
    # STALENESS CHECK: compare the cached frame with the panel on disk.
    .fsrc <- attr(d, "td_panel_file"); .fmt <- attr(d, "td_panel_mtime")
    if (is.null(.fsrc) || is.null(.fmt)) {
      cat("  frame: cached before staleness stamping; age NOT verifiable.\n")
      cat("    Clear it once to start stamping: td_forget()\n")
      cat("    (unlink() alone leaves the copy in memory)\n")
    }
    # The same test for the screen stamp.
    if (is.null(attr(d, "rows_before_screen"))) {
      cat("  frame: cached before the screen stamp, so the PRE-screen count\n")
      cat("    is unavailable and \\ExtractRows cannot be written. Every\n")
      cat("    post-screen count is still correct; only the extract is\n")
      cat("    missing. Clear the cache once to pick it up:\n")
      cat("      td_forget()   # unlink() alone leaves the memory copy\n")
    } else if (file.exists(.fsrc) && file.mtime(.fsrc) > .fmt) {
      cat("\n", strrep("!", 78), "\n", sep = "")
      cat("STALE FRAME. The panel has been rebuilt since this frame was cached.\n")
      cat("  panel:  ", .fsrc, "\n", sep = "")
      cat("  built:  ", format(file.mtime(.fsrc)), "\n", sep = "")
      cat("  cached: ", format(.fmt), "\n", sep = "")
      cat("  Every module below will read the OLD frame and reproduce the old\n")
      cat("  numbers exactly, which is indistinguishable from a fix that did\n")
      cat("  not matter. Clear the cache and re-run:\n")
      cat("    td_forget()   # unlink() alone leaves the memory copy\n")
      cat("  ev.rds too: it is derived from the frame and is stale with it.\n")
      cat(strrep("!", 78), "\n", sep = "")
    }
    # And for the sample rule.
    .srule <- attr(d, "td_sample_rule")
    if (!is.null(.srule) && !identical(.srule, TD_SAMPLE_RULE)) {
      cat("\n", strrep("!", 78), "\n", sep = "")
      cat("FRAME SCREENED UNDER A DIFFERENT RULE.\n")
      cat("  cached: ", .srule, "\n", sep = "")
      cat("  now:    ", TD_SAMPLE_RULE, "\n", sep = "")
      cat("  Returning it would give this run the other sample's estimates\n")
      cat("  with no visible sign. Clear the cache and re-run:\n")
      cat("    td_forget()   # unlink() alone leaves the memory copy\n")
      cat("  Before a RUN_ALL.R pass, whose stages are separate processes,\n")
      cat("  delete handoff/frame.rds and handoff/ev.rds instead.\n")
      cat(strrep("!", 78), "\n", sep = "")
      stop("td_frame: cached frame screened under ", .srule,
           ", current rule is ", TD_SAMPLE_RULE, ". td_forget() first.",
           call. = FALSE)
    }
    if (is.null(.srule))
      cat("  frame: cached before rule stamping, so it cannot be checked\n",
          "    against TD_SAMPLE_RULE. td_forget() once to start stamping.\n",
          sep = "")
    rm(.srule)
    rm(.fsrc, .fmt)
  }
  else if (exists("panel", envir = globalenv()) &&
           is.data.frame(get("panel", envir = globalenv()))) {
    d <- get("panel", envir = globalenv()); src <- "in-memory `panel`"
  } else for (f in TD_FRAME_FILES)
    if (file.exists(f)) { d <- readRDS(f); src <- f; break }
  
  if (is.null(d))
    stop("contract: no analysis frame. Run the loader, or td_put(\"frame\", x).",
         call. = FALSE)
  miss <- setdiff(need_cols, names(d))
  if (length(miss))
    stop("contract: the frame from ", src, " lacks ",
         paste(miss, collapse = ", "), ". A narrower file may be in play: ",
         "training_vars is a second select and has silently dropped columns ",
         "that were present on analysis_sample.", call. = FALSE)
  
  # Applied only on a FRESH resolve. A frame returned by the registry has
  # already been through it, and re-filtering would be silent. This rule
  # happens to be idempotent; the next one may not be.
  if (!from_registry) {
    # Refuse to persist a frame that is missing shared columns. A stop here
    # is recoverable in seconds; a narrow frame in handoff/ is a full run
    # that completes and under-reports.
    miss <- setdiff(TD_FRAME_MUST_HAVE, names(d))
    if (length(miss)) {
      cat("\n", strrep("!", 78), "\n", sep = "")
      cat("FRAME REJECTED: ", src, "\n", sep = "")
      cat("  missing shared columns: ", paste(miss, collapse = ", "), "\n", sep = "")
      cat("  This frame would be PERSISTED to handoff/ and inherited by every\n")
      cat("  later script, which cannot object because it has not run yet.\n")
      cat("  The narrow training extract has no education column: it makes T8\n")
      cat("  resolve schooling as NA and 03 finish in seconds.\n")
      cat(strrep("!", 78), "\n", sep = "")
      stop("td_frame: ", src, " lacks ", paste(miss, collapse = ", "),
           ". Resolve the full panel, or add the columns to the extract.",
           call. = FALSE)
    }
    d <- td_apply_sample_rule(d, write_breakdown = TRUE)
    # Stamp the source and its mtime so the check above can fire next time.
    if (!is.null(src) && file.exists(src)) {
      attr(d, "td_panel_file")  <- normalizePath(src, winslash = "/")
      attr(d, "td_panel_mtime") <- file.mtime(src)
    }
  }
  
  bt <- attr(d, "build_tag")
  cat(sprintf("  frame: %s | %s rows, %s persons | build_tag %s%s\n",
              src, format(nrow(d), big.mark = ","),
              format(dplyr::n_distinct(d$person_id), big.mark = ","),
              if (is.null(bt)) "ABSENT" else bt,
              if (nzchar(context)) paste0(" | ", context) else ""))
  
  # Persist the frame, because each stage runs in its own process.
  if (!td_has("frame")) td_put("frame", d, persist = TRUE)
  d
}

cat("contract loaded: helpers sealed (",
    paste(.TD_SEALED, collapse = ", "), "), registry at ", TD_DIR, "/\n", sep = "")
cat("  root:    ", PROJ_ROOT, "  (from ", PROJ_ROOT_FROM, ")\n", sep = "")
cat("  outputs: ", file.path(PROJ_ROOT, "output"), "\n", sep = "")
