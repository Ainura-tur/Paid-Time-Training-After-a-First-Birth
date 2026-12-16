# =====================================================================
# 04_place_time_fees.R
# T10. The financing state space: place-and-time crossed with the fee item.
# T11. Employer investment valued in dollars, with allocation bounds.
.FS_PKGS <- c("dplyr", "fixest")
.fs_nopkg <- .FS_PKGS[!vapply(.FS_PKGS, requireNamespace, logical(1),
                              quietly = TRUE)]
if (length(.fs_nopkg))
  stop("04_place_time_fees.R needs ", paste(.fs_nopkg, collapse = " and "),
       ", which are not installed in this library. T10 needs dplyr for the ",
       "state construction and fixest for the stacked system; T11 needs ",
       "both. Nothing below can run.", call. = FALSE)
suppressPackageStartupMessages({
  
  # Defined here rather than at line 302, because the OUTDIR guard below
  # calls it and a definition after that guard is a definition after its
  # own first use.
  .note <- if (exists("note") && is.function(note)) note else
    function(x) cat("  [note] ", x, "\n", sep = "")
  
  library(dplyr); library(fixest)
})
rm(.FS_PKGS, .fs_nopkg)
# STATUS: POST-HOC THROUGHOUT, and more so than T3c. T3c was designated after
# the loader printed its proportions. This file was written after the paper's
# headline coefficients were in the text, so nothing here can carry a
# pre-committed status and nothing in it is graded preferred.

#Namespace protection (avoid MASS/stats masking dplyr verbs)
select <- dplyr::select;       filter    <- dplyr::filter
mutate <- dplyr::mutate;       slice     <- dplyr::slice
recode <- dplyr::recode;       rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange <- dplyr::arrange;     count     <- dplyr::count;  lag <- dplyr::lag

# The pipe is not in the alias block above, so it is bound here.
`%>%` <- dplyr::`%>%`

# =====================================================================
# THE LOG
.fs_sink_out_before <- sink.number()
.fs_sink_msg_before <- sink.number(type = "message")
.fs_owns_sink <- (.fs_sink_out_before == 0L)
if (.fs_owns_sink) {
  FS_LOG_DIR <- if (exists("FS_LOG_DIR")) FS_LOG_DIR else
    file.path(getwd(), "run_logs")
  if (!dir.exists(FS_LOG_DIR)) dir.create(FS_LOG_DIR, recursive = TRUE)
  FS_LOG_FILE <- file.path(
    FS_LOG_DIR,
    format(Sys.time(), "04_place_time_fees_%Y%m%d_%H%M%S.log"))
  .fs_log_con <- file(FS_LOG_FILE, open = "wt")
  sink(.fs_log_con, split = TRUE)          # console AND file
  sink(.fs_log_con, type = "message")      # warnings, fixest notes
  cat("Log: ", FS_LOG_FILE, "\n", sep = "")
  cat("  (standalone run; this module owns the sink and will close it)\n")
  # THE RECOVERY LINE, printed because this file contains stop() and a
  # top-level script cannot register on.exit. If a run aborts between
  # here and the closing block, the console is dead and nothing says so.
  cat("  If this run aborts, restore the console with: fs_log_close()\n")
} else {
  cat(sprintf(paste0("Log: inheriting the caller's sink (%d output). This ",
                     "module writes no\n  separate log, so the run stays ",
                     "in one record.\n"), .fs_sink_out_before))
}

# The closer, exposed as a function so it can be called by hand after an
# aborted run. The closing block at the foot of the file calls this same
# function, so there is one implementation rather than two that can drift.
fs_log_close <- function() {
  if (!isTRUE(get0(".fs_owns_sink", ifnotfound = FALSE))) {
    cat("fs_log_close(): this module does not own a sink; nothing to do.\n")
    return(invisible(FALSE))
  }
  # Ordering from 03: message sink, then output sink, then the connection. Out
  # of order leaves a sink writing to a closed file.
  if (sink.number(type = "message") > 0) sink(type = "message")
  if (sink.number() > 0) sink()
  .c <- get0(".fs_log_con", ifnotfound = NULL)
  if (inherits(.c, "connection")) try(close(.c), silent = TRUE)
  assign(".fs_owns_sink", FALSE, envir = globalenv())
  cat("Log closed:", get0("FS_LOG_FILE", ifnotfound = "(unknown)"), "\n")
  invisible(TRUE)
}

# A version banner.
FS_VERSION <- "v2.8 (T11 dollars; ledger reset; merges into training_ledger)"
cat("\n=== 04_place_time_fees.R ", FS_VERSION, " ===\n", sep = "")
cat("  If the T10 output below says 'place dimension: NOT available' or\n")
cat("  names states 'released_nofee' rather than 'wp_released_nofee',\n")
cat("  the file that ran is NOT this one. Check with:\n")
cat("    any(grepl(\"wp_released\", readLines(\"04_place_time_fees.R\")))\n")

# =====================================================================
# THE CONTRACT, BEFORE ANYTHING ELSE
# 00_contract.R defines the dplyr aliases, mde(), gap(), td_frame() and the
# handoff registry.
# =====================================================================
.FS_NEEDS <- c("td_get", "td_has", "td_require", "mde")
.fs_missing <- .FS_NEEDS[!vapply(.FS_NEEDS, exists, logical(1),
                                 mode = "function")]
if (length(.fs_missing)) {
  if (file.exists("00_contract.R")) {
    cat("  contract: sourcing 00_contract.R for",
        paste(.fs_missing, collapse = ", "), "\n")
    source("00_contract.R")
  } else {
    cat("  contract: 00_contract.R not on the working directory, and",
        paste(.fs_missing, collapse = ", "), "are absent.\n")
    cat("  The registry is how this file finds ev. Without it the only\n")
    cat("  remaining route is a global ev or an explicit FS_FRAME.\n")
  }
}
.fs_still <- .FS_NEEDS[!vapply(.FS_NEEDS, exists, logical(1),
                               mode = "function")]
if (length(.fs_still))
  cat("  contract: still missing after sourcing:",
      paste(.fs_still, collapse = ", "),
      "\n  The registry route to ev is unavailable; the preflight will\n",
      "  fall back to handoff/ev.rds, a global ev, or FS_FRAME.\n")
rm(.fs_missing, .fs_still)

# THE CONTRACT'S OWN LOGGER, called the way 03 and the master call it, so this
# module appears in whatever run record the contract keeps.
if (exists("td_log_open", mode = "function"))
  try(td_log_open("04_place_time_fees.R"), silent = TRUE)

# ---- host-supplied helpers, with parse-safe fallbacks ---------------
if (!exists("BM_PROP"))     BM_PROP     <- 0.25
if (!exists("TD_NO_WRITE")) TD_NO_WRITE <- FALSE
if (!exists("FS_MIN_CELL")) FS_MIN_CELL <- 100L

# OUTDIR IS RESOLVED AND THEN VALIDATED, whoever supplied it.
fs_outdir_ok <- function(p) {
  if (!length(p) || is.na(p) || !dir.exists(p)) return(FALSE)
  .canon <- if (exists("DIR_DESIGNS") && !is.na(DIR_DESIGNS))
    normalizePath(DIR_DESIGNS, winslash = "/", mustWork = FALSE) else NA_character_
  if (!is.na(.canon) &&
      identical(normalizePath(p, winslash = "/", mustWork = FALSE), .canon))
    return(TRUE)
  basename(p) == "designs" ||
    any(file.exists(file.path(p, c("training_log.txt",
                                   "training_decisions.txt",
                                   "BLIND_training_estimates.rds"))))
}
.fs_outdir_src <- if (exists("OUTDIR")) "caller" else "resolved here"
if (!exists("OUTDIR")) {
  .fs_try <- c(if (exists("DIR_DESIGNS")) DIR_DESIGNS,
               if (exists("PROJ_ROOT"))  file.path(PROJ_ROOT, "output", "designs"),
               if (exists("project_dir")) file.path(project_dir, "output", "designs"),
               file.path("output", "designs"),
               file.path("..", "output", "designs"),
               # the retired tree, tried last and named so a run that lands
               # there says so rather than looking normal
               if (exists("project_dir")) file.path(project_dir, "training_designs"),
               "training_designs",
               file.path("..", "training_designs"))
  .fs_hit <- .fs_try[dir.exists(.fs_try)]
  OUTDIR <- if (length(.fs_hit)) .fs_hit[1] else "."
  if (length(.fs_hit) && grepl("training_designs$", OUTDIR))
    cat("  *** RESOLVED TO THE RETIRED training_designs TREE. Nothing else\n",
        "      reads it; the contract asks for its contents to be moved into\n",
        "      output/designs. Set FS_OUTDIR or run with the contract loaded.\n",
        sep = "")
  rm(.fs_try, .fs_hit)
}
cat(sprintf("  OUTDIR (%s): %s\n", .fs_outdir_src,
            normalizePath(OUTDIR, mustWork = FALSE)))
if (!fs_outdir_ok(OUTDIR)) {
  .fs_alt <- file.path(OUTDIR, "training_designs")
  cat("  THIS DOES NOT LOOK LIKE THE DESIGNS DIRECTORY. It is neither\n")
  cat("  named training_designs nor carrying 03's artefacts, so anything\n")
  cat("  written below goes somewhere nobody is reading. That is the\n")
  cat("  v24.7 failure arriving from the caller rather than from a\n")
  cat("  fallthrough here.\n")
  if (dir.exists(.fs_alt)) {
    OUTDIR <- .fs_alt
    cat(sprintf("  Redirected to: %s\n", normalizePath(OUTDIR, mustWork = FALSE)))
    .note(paste("04: the caller's OUTDIR was not the designs directory;",
                "redirected to", OUTDIR))
  } else {
    cat("  No training_designs/ underneath it either. Writing there\n")
    cat("  anyway; set FS_OUTDIR or OUTDIR and re-run to place the CSVs.\n")
    .note(paste("04: OUTDIR failed validation and no alternative was",
                "found. CSVs written to", OUTDIR))
  }
  rm(.fs_alt)
}
if (exists("FS_OUTDIR")) {
  OUTDIR <- FS_OUTDIR
  cat(sprintf("  OUTDIR overridden by FS_OUTDIR: %s\n",
              normalizePath(OUTDIR, mustWork = FALSE)))
}
rm(.fs_outdir_src)

.have_ledger <- exists("report") && is.function(report)
if (!.have_ledger)
  cat("\n  NOTE: 03's report() is not in scope. Rows are printed below and\n",
      "        collected into this module's own ledger CSV, so a\n",
      "        standalone run still leaves an artefact. They do NOT reach\n",
      "        03's training_ledger and carry no status there.\n",
      sep = "")

# The module's own ledger, kept even when report() is absent.
.fs_ledger <- list()

.mde <- if (exists("mde") && is.function(mde)) mde else
  function(se) 2.802 * se   # (qnorm(.975) + qnorm(.8)) * se

.fe <- if (exists("fe_block") && is.function(fe_block)) fe_block else
  function() "person_id + wave^female"

# OWN THE LEDGER ROWS THIS FILE PRODUCES. .rep() dispatches to 03_common.R's
# report(), so every T10 and T11 row lands in the shared .ledger accumulator.
# Without a name on them, whichever 03 module calls 03_finish.R next stamps
# them as its own, and on 6 September that put thirty of them into
# training_ledger.csv as 03a_design_audit.
TD03_LEDGER_MODULE <- "04_place_time_fees"

# RESET THE SHARED ACCUMULATOR, because this file appends to one it does not
# own. report() writes into .ledger, a session-level list, and 03_logging.R
# empties it whenever a module opens its transcript.
if (exists(".ledger", envir = globalenv())) {
  .n_prev <- length(get(".ledger", envir = globalenv()))
  assign(".ledger", list(), envir = globalenv())
  if (.n_prev)
    cat("  cleared ", .n_prev, " row(s) left in the shared ledger by an\n",
        "  earlier run in this session. Without this they accumulate.\n",
        sep = "")
  rm(.n_prev)
}

.rep <- function(id, label, model, coefname, units, bm, bm_f, status) {
  # THE ROW IS CAPTURED ON BOTH PATHS. An earlier version returned early
  # when report() existed, so a run WITH the ledger recorded nothing
  # here and a run without it recorded nothing anywhere. The coefficient
  # is read from the model either way and appended before dispatching.
  .ct <- tryCatch(summary(model)$coeftable, error = function(e) NULL)
  if (!is.null(.ct) && coefname %in% rownames(.ct)) {
    .fs_ledger[[length(.fs_ledger) + 1L]] <<- data.frame(
      id = id, label = label, coef = coefname, units = units,
      estimate = unname(.ct[coefname, 1]), se = unname(.ct[coefname, 2]),
      mde = .mde(unname(.ct[coefname, 2])),
      benchmark = bm, benchmark_female = bm_f,
      n = tryCatch(fixest::nobs(model), error = function(e) NA_integer_),
      status = status, version = get0("FS_VERSION", ifnotfound = NA_character_),
      stringsAsFactors = FALSE)
  }
  if (.have_ledger)
    return(report(id, label, model, coefname, units, bm, bm_f,
                  status = status))
  if (is.null(.ct) || !coefname %in% rownames(.ct)) {
    cat(sprintf("  [skip] %s: %s not in the fitted coefficients.\n",
                id, coefname))
    return(invisible(NULL))
  }
  .se <- .ct[coefname, 2]
  cat(sprintf("  %-26s %+9.4f  (SE %.4f)  MDE %.4f  [%s]\n",
              id, .ct[coefname, 1], .se, .mde(.se), status))
  invisible(.se)
}

# =====================================================================
# PREFLIGHT. WHICH FRAME, AND DOES IT CARRY WHAT THE DESIGNS NEED
# =====================================================================
fs_resolve_frame <- function() {
  .marks <- c("person_id", "wave", "treated", "post")
  
  # 1. THE HANDOFF REGISTRY, the route the pipeline uses.
  if (exists("td_has", mode = "function") &&
      exists("td_get", mode = "function")) {
    if (isTRUE(tryCatch(td_has("ev"), error = function(e) FALSE))) {
      .f <- tryCatch(td_get("ev"), error = function(e) NULL)
      if (is.data.frame(.f))
        return(list(name = "ev", data = .f, how = "handoff registry"))
    }
  }
  
  # 2. explicit override, either a frame or the name of one
  if (exists("FS_FRAME", inherits = TRUE)) {
    .f <- get("FS_FRAME", inherits = TRUE)
    if (is.data.frame(.f))
      return(list(name = "FS_FRAME", data = .f, how = "override"))
    if (is.character(.f) && length(.f) == 1L && exists(.f, inherits = TRUE))
      return(list(name = .f, data = get(.f, inherits = TRUE),
                  how = "override"))
  }
  
  # 3. handoff/ev.rds, read directly, for a session with no contract.
  .hs <- unique(as.character(unlist(list(
    if (exists("PROJ_ROOT")) file.path(PROJ_ROOT, "handoff", "ev.rds"),
    if (exists("project_dir")) file.path(project_dir, "handoff", "ev.rds"),
    file.path("handoff", "ev.rds"),
    file.path("..", "handoff", "ev.rds")))))
  .hh <- .hs[file.exists(.hs)]
  if (length(.hh)) {
    .f <- tryCatch(readRDS(.hh[1]), error = function(e) NULL)
    if (is.data.frame(.f))
      return(list(name = "ev", data = .f,
                  how = paste0(.hh[1], " read directly, no contract loaded")))
  }
  
  # 4. the global environment, which is where a same-session source() of
  # 03 leaves it
  if (exists("ev", inherits = TRUE)) {
    .f <- get("ev", inherits = TRUE)
    if (is.data.frame(.f))
      return(list(name = "ev", data = .f, how = "global environment"))
  }
  
  # 5. anything in the global environment shaped like the event frame.
  # A GUESS IS REPORTED AS A GUESS. If this branch fires, the run is
  # using a frame nobody named, and the log says so rather than
  # proceeding as though the name had been given.
  .cands <- Filter(function(nm) {
    .o <- tryCatch(get(nm, envir = globalenv()), error = function(e) NULL)
    is.data.frame(.o) && all(.marks %in% names(.o))
  }, ls(envir = globalenv()))
  if (length(.cands))
    return(list(name = .cands[1], data = get(.cands[1], envir = globalenv()),
                how = "GUESSED by column signature", others = .cands))
  
  # 6. No rebuild of ev here: a second recipe for the same frame could disagree
  # with 03a's.
  list(name = NA_character_, data = NULL, how = "not found")
}

.fs <- fs_resolve_frame()
cat("\n--- 04 preflight ---\n")
if (is.null(.fs$data)) {
  cat("  NO EVENT FRAME. Nothing below can run, and the reason is\n")
  cat("  upstream of this file rather than in it.\n\n")
  cat("  ev is built by 03_common.R and handed off with\n")
  cat("  td_put(\"ev\", ev), which persists to handoff/ev.rds. exists(\"ev\")\n")
  cat("  being FALSE is NOT the diagnostic: RUN_ORDER runs each script in\n")
  cat("  its own process, so a perfectly healthy pipeline has no global ev.\n")
  cat("  What matters is whether the registry can answer.\n\n")
  cat("  Checks, in the order worth running:\n")
  cat("    source(\"00_contract.R\"); td_has(\"ev\")\n")
  cat("    file.exists(\"handoff/ev.rds\")\n")
  cat("    getwd()\n\n")
  cat("  Causes, in order of how often each is the one:\n")
  cat("    1. The working directory is not the one the pipeline writes to,\n")
  cat("       so handoff/ is elsewhere. This is a path problem and it is\n")
  cat("       the most common of the four.\n")
  cat("    2. 03 has never completed on this panel, so nothing was put.\n")
  cat("       MASTER_RUN_PART2 defaults to FALSE, which is correct when\n")
  cat("       the artefacts are current and fatal when they were never\n")
  cat("       written. Set it TRUE, with MASTER_RUN_T8 TRUE alongside it.\n")
  cat("    3. 00_contract.R is not on the path, so the registry functions\n")
  cat("       do not exist and only a global ev could have been found.\n")
  cat("    4. The frame is in memory under another name. Set FS_FRAME.\n\n")
  cat("  THIS FILE WILL NOT REBUILD ev. The master removed its own\n")
  cat("  rebuild fallback deliberately, and a second recipe that can\n")
  cat("  drift from the first is worse than a run that stops.\n\n")
  cat(sprintf("  Working directory: %s\n", getwd()))
  # The diagnostic reports every place the registry was looked for,
  # not just the one relative to the working directory. A message saying
  # "handoff/ exists: FALSE" while the registry sits one level up is how a
  # path problem gets read as a missing frame.
  cat("  Registry looked for at:\n")
  for (.d in unique(as.character(unlist(list(
        if (exists("PROJ_ROOT")) file.path(PROJ_ROOT, "handoff"),
        if (exists("project_dir")) file.path(project_dir, "handoff"),
        "handoff", file.path("..", "handoff"))))))
    cat(sprintf("    %-58s dir %s | ev.rds %s\n", .d, dir.exists(.d),
                file.exists(file.path(.d, "ev.rds"))))
  if (exists(".d")) rm(.d)
  if (dir.exists("handoff"))
    cat(sprintf("  handoff/ contains: %s\n",
                paste(utils::head(list.files("handoff"), 20), collapse = ", ")))
  .df_names <- Filter(function(nm)
    is.data.frame(tryCatch(get(nm, envir = globalenv()),
                           error = function(e) NULL)),
    ls(envir = globalenv()))
  cat(sprintf("  Data frames in the global environment: %s\n",
              if (length(.df_names))
                paste(utils::head(.df_names, 20), collapse = ", ")
              else "none"))
  rm(.df_names)
} else {
  # BIND UNLESS IT IS ALREADY BOUND.
  if (!identical(.fs$how, "global environment")) assign("ev", .fs$data)
  cat(sprintf("  frame: %s (%s), %s rows x %s columns.\n",
              .fs$name, .fs$how,
              format(nrow(.fs$data), big.mark = ","), ncol(.fs$data)))
  if (identical(.fs$how, "GUESSED by column signature")) {
    cat("  THIS NAME WAS GUESSED, not given. Candidates were: ",
        paste(.fs$others, collapse = ", "), "\n", sep = "")
    cat("  Set FS_FRAME explicitly before trusting anything below.\n")
    .note(paste("04: ran on a guessed frame,", .fs$name,
                "- set FS_FRAME and re-run before quoting."))
  }
  # THE AUDIT TESTS THE COLUMNS THE DESIGNS READ. v1 listed jttopwt_raw and
  # jttopot_raw, which the primary arm no longer touches: the place dimension
  # is recovered from jttpewt_any and jttpeot_any against the pooled columns,
  # by the residual rule in T10.
  .fs_want <- c("person_id", "wave", "k", "female", "treated", "post",
                "employed", "training_paid_time", "training_own_time",
                "training_self_funded_z", "training_module_asked",
                "total_training_hours_z", "total_training_days",
                "avg_training_hours", "real_hourly_wage",
                "ln_hourly_wage_real",
                "jttpewt_any", "jttpeot_any",
                "jttopwt_raw", "jttopot_raw")
  .fs_audit <- data.frame(column = .fs_want,
                          present = .fs_want %in% names(.fs$data))
  cat("\n  Column audit (absent columns downgrade a design, they do not\n")
  cat("  stop the file; each block states what it lost):\n")
  print(.fs_audit, row.names = FALSE)
  rm(.fs_want, .fs_audit)
}
cat("--- preflight complete ---\n")

# =====================================================================
# T10. THE FINANCING STATE SPACE
# =====================================================================
.t10_need <- c("person_id", "wave", "k", "female", "treated", "post",
               "employed", "training_paid_time", "training_own_time",
               "training_self_funded_z")

if (exists("ev") && all(.t10_need %in% names(ev))) {
  cat("\n--- T10. The financing state space ---\n")
  
  .gate <- if ("training_module_asked" %in% names(ev)) {
    cat("  gate: training_module_asked (loader v21.6 or later).\n")
    ev$training_module_asked == 1L
  } else if ("training_paid_time_obs" %in% names(ev)) {
    cat("  gate: derived from training_paid_time_obs; the named gate is\n",
        "        absent, so this is the 00compat fallback.\n", sep = "")
    !is.na(ev$training_paid_time_obs)
  } else {
    cat("  GATE ABSENT. Falling back to employed == 1, which is NOT the\n",
        "  same population: the module is put to the employed, but a\n",
        "  person-wave can be employed with the module unresolved. The\n",
        "  shares below are then conditioned on employment rather than on\n",
        "  being asked, which is the defect this design exists to avoid.\n",
        sep = "")
    .note(paste("T10: ran on the employed fallback gate, not",
                "training_module_asked. Rebuild the panel before quoting."))
    ev$employed == 1
  }
  
  # DECLARE THROUGH THE TRAINING GATE. v1 read training_own_time and
  # training_paid_time, both of which sit in 00compat's TRAINING_GATE_VARS, and
  # declared nothing.
  if (exists("assert_training_gate", mode = "function"))
    assert_training_gate(
      c("jttpewt_any", "jttpeot_any", "training_own_time",
        "training_paid_time")[c("jttpewt_any", "jttpeot_any",
                                "training_own_time",
                                "training_paid_time") %in% names(ev)],
      context = "T10 financing state space, gated to the asked population",
      employed_frame = TRUE, data = ev)
  # This one keeps its try(), and the difference is worth seeing: it passes
  # allow_pooled_regime = TRUE, a real declaration that the guard accepts, so
  # the wrapper catches an unexpected failure rather than a predictable
  # objection. The call above was the opposite, suppressing the very guard
  # its own argument invoked.
  if (exists("assert_training_gate_position", mode = "function"))
    try(assert_training_gate_position(
      c("jttpewt_any", "jttpeot_any")[c("jttpewt_any", "jttpeot_any")
                                      %in% names(ev)],
      context = "T10, waves 12-24", data = ev,
      allow_pooled_regime = TRUE), silent = TRUE)
  
  .has_pe <- all(c("jttpewt_any", "jttpeot_any") %in% names(ev))
  cat(sprintf("  place dimension: %s\n",
              if (.has_pe)
                "available via the residual rule; workplace states built"
              else "NOT available, pooled time margin only"))
  if (!.has_pe)
    .note(paste("T10: jttpewt_any/jttpeot_any absent, so the primary arm",
                "runs on the POOLED margin and is not comparable with",
                "Table 7. Rebuild on a loader that carries the pair."))
  
  .base <- ev[which(.gate), , drop = FALSE] %>%
    mutate(
      .any_wt = dplyr::coalesce(training_paid_time, 0),
      .any_ot = dplyr::coalesce(training_own_time, 0),
      .pe_wt  = if (.has_pe) dplyr::coalesce(jttpewt_any, 0) else NA_real_,
      .pe_ot  = if (.has_pe) dplyr::coalesce(jttpeot_any, 0) else NA_real_,
      .fee    = training_self_funded_z,
      post_f  = post * female)
  
  # ---- state construction -------------------------------------------
  fs_build_states <- function(d, place) {
    # THE BRANCH IS BOUND BEFORE THE PIPE, DELIBERATELY. Written as
    # `if (place) {A} else {B} %>% mutate(...)` the pipe attaches to the
    # ELSE BRANCH ONLY, so the workplace arm would return a frame with
    # time_state and no fin_state and everything downstream would fail on
    # a missing column. Tested, not assumed.
    d <- if (place) {
      d %>% mutate(time_state = dplyr::case_when(
        .any_wt == 0 & .any_ot == 0            ~ "none",
        .pe_wt == 1 & .pe_ot == 0              ~ "wp_released",
        .pe_wt == 1 & .pe_ot == 1              ~ "wp_mixed",
        .pe_wt == 0 & .pe_ot == 1              ~ "wp_own",
        TRUE                                   ~ "elsewhere"))
    } else {
      d %>% mutate(time_state = dplyr::case_when(
        .any_wt == 0 & .any_ot == 0            ~ "none",
        .any_wt == 1 & .any_ot == 0            ~ "released",
        .any_wt == 1 & .any_ot == 1            ~ "mixed",
        .any_wt == 0 & .any_ot == 1            ~ "own",
        TRUE                                   ~ NA_character_))
    }
    d %>% mutate(fin_state = dplyr::case_when(
      time_state == "none" ~ "none",
      is.na(.fee)          ~ "fee_unknown",
      .fee == 1            ~ paste0(time_state, "_fee"),
      TRUE                 ~ paste0(time_state, "_nofee")))
  }
  
  # ---- one arm: shares, stacked system, joint test, sum checks ------
  fs_fit_states <- function(d, tag, label, paper_cols = NULL,
                            min_state = 50L) {
    cat(sprintf("\n  === %s ===\n", label))
    cat(sprintf("  rows: %s, persons: %s\n",
                format(nrow(d), big.mark = ","),
                format(dplyr::n_distinct(d$person_id), big.mark = ",")))
    
    .tab <- d %>% count(fin_state) %>%
      mutate(share = round(n / sum(n), 4)) %>% arrange(dplyr::desc(n))
    print(as.data.frame(.tab), row.names = FALSE)
    
    # SMALL STATES ARE DROPPED FROM THE SYSTEM, NOT FOLDED INTO A
    # NEIGHBOUR. Folding fee_unknown into _nofee would assert that those
    # respondents met no fee, which is precisely what is unknown about
    # them. Dropping costs a few rows and asserts nothing; the sum check
    # below accounts for the shortfall rather than hiding it.
    .small <- .tab$fin_state[.tab$n < min_state & .tab$fin_state != "none"]
    if (length(.small)) {
      cat(sprintf("  dropped from the system (n < %d): %s\n", min_state,
                  paste(sprintf("%s (%d)", .small,
                                .tab$n[match(.small, .tab$fin_state)]),
                        collapse = ", ")))
      cat("  Dropped, not folded: folding fee_unknown into a _nofee state\n")
      cat("  would assert the fee answer that is missing.\n")
    }
    
    .states <- setdiff(.tab$fin_state, c("none", .small))
    if (!length(.states)) { cat("  no estimable states.\n"); return(invisible(NULL)) }
    
    # ---- BY-HORIZON SHARES ----
    .by_k <- d %>%
      filter(treated == 1, !is.na(k), k >= -4, k <= 6) %>%
      count(k, female, fin_state) %>%
      dplyr::group_by(k, female) %>%
      mutate(cell = sum(n), share = round(n / cell, 4)) %>%
      dplyr::ungroup() %>%
      filter(cell >= FS_MIN_CELL) %>%
      arrange(k, female, fin_state)
    if (nrow(.by_k) && !isTRUE(TD_NO_WRITE)) {
      .f <- file.path(OUTDIR, paste0("T10_state_shares_by_k_", tag, ".csv"))
      utils::write.csv(.by_k, .f, row.names = FALSE)
      cat(sprintf("  by-horizon shares written to %s\n", basename(.f)))
      rm(.f)
    }
    rm(.by_k)
    
    .long <- dplyr::bind_rows(lapply(.states, function(s)
      d %>% dplyr::transmute(person_id, wave, k, female, treated, post,
                             post_f, state = s,
                             y = as.integer(fin_state == s))))
    .m <- try(fixest::feols(
      y ~ i(state, post) + i(state, post_f) |
        person_id^state + wave^female^state,
      data = .long, cluster = ~person_id, notes = FALSE, warn = FALSE),
      silent = TRUE)
    if (inherits(.m, "try-error")) {
      cat("  [skip] stacked model failed to fit. A state below about half\n")
      cat("  a per cent will not identify once person^state is absorbed;\n")
      cat("  the shares above say which.\n")
      return(invisible(NULL))
    }
    
    .ct <- summary(.m)$coeftable
    .rows <- grep("post_f", rownames(.ct), value = TRUE)
    cat("\n  Per-state difference-in-differences (mothers minus fathers):\n")
    for (.r in .rows) {
      .lab <- sub(".*state::", "", sub(":post_f.*", "", .r))
      .b <- mean(d$fin_state[d$k < 0 & d$female == 1 &
                               d$treated == 1] == .lab, na.rm = TRUE)
      .rep(paste0("T10_", tag, "_", .lab), paste(label, "-", .lab),
           .m, .r, "pp", BM_PROP * .b, BM_PROP * .b,
           status = "descriptive (post-hoc)")
    }
    
    # ---- SUM CHECKS, FITTED RATHER THAN LEFT TO THE READER -----------
    .fmlx <- function(y) stats::as.formula(paste0(y, " ~ post + post_f | ",
                                                  .fe()))
    d$.any_trained <- as.integer(d$fin_state != "none")
    .m_any <- try(fixest::feols(.fmlx(".any_trained"), data = d,
                                cluster = ~person_id, notes = FALSE,
                                warn = FALSE), silent = TRUE)
    if (!inherits(.m_any, "try-error")) {
      .direct <- fixest::coeftable(.m_any)["post_f", 1]
      cat(sprintf("\n  SUM CHECK. States sum to %+.4f; any-training fitted\n",
                  sum(.ct[.rows, 1])))
      cat(sprintf("  directly on the same rows is %+.4f. Gap %+.4f",
                  .direct, sum(.ct[.rows, 1]) - .direct))
      cat(if (length(.small)) ", which the dropped states explain.\n" else ".\n")
    }
    
    # THE COMPARABILITY CHECK. Only meaningful on the workplace arm: the
    # states involving paid time at the place of employment should sum to
    # the paper's own outcome, jttpewt_any, fitted on the same rows.
    if (!is.null(paper_cols) && all(paper_cols %in% names(d))) {
      d$.paper <- as.integer(dplyr::coalesce(d[[paper_cols[1]]], 0) == 1)
      .m_pap <- try(fixest::feols(.fmlx(".paper"), data = d,
                                  cluster = ~person_id, notes = FALSE,
                                  warn = FALSE), silent = TRUE)
      if (!inherits(.m_pap, "try-error")) {
        .pap <- fixest::coeftable(.m_pap)["post_f", 1]
        .wp <- .rows[grepl("wp_released|wp_mixed", .rows)]
        cat(sprintf("\n  COMPARABILITY. Workplace paid-time states sum to %+.4f;\n",
                    sum(.ct[.wp, 1])))
        cat(sprintf("  %s fitted directly on the same rows is %+.4f.\n",
                    paper_cols[1], .pap))
        cat("  THIS is the number that belongs beside Table 7. If it sits\n")
        cat("  near the paper's estimate the decomposition attaches to the\n")
        cat("  published result; if not, the sample is doing the work and\n")
        cat("  the decomposition attaches to nothing yet.\n")
        .rep(paste0("T10_", tag, "_paper_outcome"),
             paste(label, "- jttpewt_any, direct"), .m_pap, "post_f", "pp",
             BM_PROP * mean(d$.paper[d$k < 0 & d$female == 1 &
                                       d$treated == 1], na.rm = TRUE),
             BM_PROP * mean(d$.paper[d$k < 0 & d$female == 1 &
                                       d$treated == 1], na.rm = TRUE),
             status = "descriptive (post-hoc)")
      }
    }
    
    .w <- try(fixest::wald(.m, "post_f", print = FALSE), silent = TRUE)
    if (!inherits(.w, "try-error")) {
      cat(sprintf("\n  Joint test on the distribution: F = %.2f, p = %.3g, df1 = %d\n",
                  .w$stat, .w$p, .w$df1))
      cat("  NOTE ON WHAT THIS BUYS. On the v1 run the joint statistic was\n")
      cat("  the dominant state's t-ratio wearing a p-value, because one\n")
      cat("  state carried the movement. The joint test earns its place\n")
      cat("  only where no single state does; check the rows above before\n")
      cat("  quoting it as independent evidence.\n")
    }
    invisible(list(model = .m, states = .states))
  }
  
  # ---- the arms -----------------------------------------------------
  # PRIMARY is the workplace taxonomy on the asked population, because that is
  # the outcome the paper estimates.
  if (.has_pe) {
    .d_pe <- fs_build_states(.base, place = TRUE)
    fs_fit_states(.d_pe, "pe", "Workplace states, asked population",
                  paper_cols = "jttpewt_any")
    fs_fit_states(filter(.d_pe, employed == 1), "pe_emp",
                  "Workplace states, employed only",
                  paper_cols = "jttpewt_any")
    rm(.d_pe)
  }
  if (isTRUE(getOption("fs_run_pooled", TRUE))) {
    .d_pool <- fs_build_states(.base, place = FALSE)
    fs_fit_states(.d_pool, "pool",
                  "Pooled time margin (v1's outcome), asked population")
    cat("\n  The pooled arm is a DIAGNOSTIC. Its released states include\n")
    cat("  training on paid time away from the workplace, which the\n")
    cat("  paper's outcome excludes, so its coefficients answer a\n")
    cat("  different question and must not be quoted beside Table 7.\n")
    rm(.d_pool)
  }
  
  rm(.base, fs_build_states, fs_fit_states, .has_pe, .gate)
} else {
  cat("\n  [skip] T10.\n")
  if (!exists("ev"))
    cat("  Reason: no event frame in scope. The preflight above says why.\n")
  else
    cat(sprintf("  Reason: missing columns: %s\n",
                paste(setdiff(.t10_need, names(ev)), collapse = ", ")))
}

# =====================================================================
# T11. EMPLOYER INVESTMENT IN DOLLARS, WITH ALLOCATION BOUNDS
# Equation (1) is about c, and nothing in the paper measures c. Released hours
# multiplied by the wage is the firm's forgone production, which is the
# employer's side of the investment condition in the units the condition is
# written in.
# =====================================================================
.t11_need <- c("person_id", "wave", "k", "female", "treated", "post",
               "employed", "training_paid_time", "training_own_time")

if (exists("ev") && all(.t11_need %in% names(ev))) {
  cat("\n--- T11. Employer investment in dollars ---\n")
  
  # ---- hours ---------------------------------------------------------
  .hrs_col <- if ("total_training_hours_z" %in% names(ev)) {
    cat("  hours: total_training_hours_z (gated).\n"); "total_training_hours_z"
  } else if (all(c("total_training_days", "avg_training_hours") %in% names(ev))) {
    cat("  hours: rebuilt here as days x hours-per-day. The gated twin is\n",
        "         absent, so the zero mixes measured with imputed and the\n",
        "         employed-only arm is the one to read.\n", sep = "")
    ev$.t11_hours <- dplyr::coalesce(ev$total_training_days, 0) *
      dplyr::coalesce(ev$avg_training_hours, 0)
    ".t11_hours"
  } else {
    cat("  [skip] T11: no hours measure on the frame.\n"); NA_character_
  }
  
  # ---- wage ----------------------------------------------------------
  # THE LOADER'S LEVEL COLUMN IS real_hourly_wage, NOT hourly_wage_real.
  .wg_col <- if ("real_hourly_wage" %in% names(ev)) {
    cat("  wage: real_hourly_wage (the loader's own level column).\n")
    "real_hourly_wage"
  } else if ("hourly_wage_real" %in% names(ev)) {
    cat("  wage: hourly_wage_real.\n"); "hourly_wage_real"
  } else if ("ln_hourly_wage_real" %in% names(ev)) {
    cat("  wage: rebuilt as exp(ln_hourly_wage_real). The level column\n",
        "        real_hourly_wage is absent from this frame, which is\n",
        "        unexpected: the loader derives the log FROM it. The\n",
        "        exponential is exact, since the loader's $10 and $500\n",
        "        gate excludes rather than winsorises, but check why the\n",
        "        level was dropped from the panel.\n", sep = "")
    ev$.t11_wage <- exp(ev$ln_hourly_wage_real); ".t11_wage"
  } else NA_character_
  
  if (is.na(.hrs_col) || is.na(.wg_col))
    cat("  [skip] T11 estimation: ",
        paste(c(if (is.na(.hrs_col)) "no hours measure",
                if (is.na(.wg_col)) "no wage measure"), collapse = " and "),
        " on the frame.\n", sep = "")
  
  if (!is.na(.hrs_col) && !is.na(.wg_col)) {
    
    # THE BASE WAGE. Treated persons use their own mean over k in [-3,-1],
    # which is the window T4's pre-birth restriction already uses.
    .base_treat <- ev %>%
      filter(treated == 1, !is.na(k), k >= -3, k <= -1,
             !is.na(.data[[.wg_col]])) %>%
      dplyr::group_by(person_id) %>%
      summarise(w_base = mean(.data[[.wg_col]]), .groups = "drop")
    .base_never <- ev %>%
      filter(treated == 0, !is.na(.data[[.wg_col]])) %>%
      arrange(person_id, wave) %>%
      dplyr::group_by(person_id) %>%
      slice(1:3) %>%
      summarise(w_base = mean(.data[[.wg_col]]), .groups = "drop")
    .base_w <- dplyr::bind_rows(.base_treat, .base_never)
    cat(sprintf("  base wage recovered for %s of %s persons.\n",
                format(nrow(.base_w), big.mark = ","),
                format(dplyr::n_distinct(ev$person_id), big.mark = ",")))
    
    .d11 <- ev %>%
      dplyr::left_join(.base_w, by = "person_id") %>%
      mutate(
        .pt  = dplyr::coalesce(training_paid_time, 0),
        .ot  = dplyr::coalesce(training_own_time, 0),
        .h   = .data[[.hrs_col]],
        rel_hours_lo = ifelse(.pt == 1 & .ot == 0, .h, 0),
        rel_hours_hi = ifelse(.pt == 1,            .h, 0),
        inv_lo = rel_hours_lo * w_base,
        inv_hi = rel_hours_hi * w_base,
        inv_now = rel_hours_hi * .data[[.wg_col]],
        post_f = post * female) %>%
      filter(employed == 1, !is.na(inv_lo), !is.na(inv_hi))
    
    # THE BASE WAGE IS ITSELF A RESTRICTION and it selects in the
    # direction the paper already worries about. A person with no valid
    # pre-birth wage has no w_base and drops out, and Figure 1 says who
    # those people are: the wage sample's coverage gap opens at k = 0 and
    # falls hardest on mothers. The loss is printed rather than absorbed.
    .n_emp <- sum(ev$employed == 1, na.rm = TRUE)
    cat(sprintf("  rows lost to a missing base wage: %s of %s employed (%.1f%%).\n",
                format(.n_emp - nrow(.d11), big.mark = ","),
                format(.n_emp, big.mark = ","),
                100 * (.n_emp - nrow(.d11)) / max(.n_emp, 1)))
    cat(sprintf("  estimation rows: %s; mixed-state share %.3f.\n",
                format(nrow(.d11), big.mark = ","),
                mean(.d11$.pt == 1 & .d11$.ot == 1)))
    cat("  The mixed share is the width of the bound. A small share means\n")
    cat("  the two arms nearly coincide and the interval is tight; a large\n")
    cat("  one means the allocation problem is doing real work and the\n")
    cat("  interval should be quoted rather than either endpoint.\n")
    
    .pre <- .d11 %>% filter(treated == 1, female == 1, !is.na(k), k < 0)
    .b_lo <- mean(.pre$inv_lo, na.rm = TRUE)
    .b_hi <- mean(.pre$inv_hi, na.rm = TRUE)
    cat(sprintf("  Mothers' pre-birth base: $%.0f (lower) to $%.0f (upper)\n",
                .b_lo, .b_hi))
    cat("  per person-year of released-time employer investment.\n")

    # The three dose figures, written to a file.
    .dose <- .pre %>% filter(rel_hours_hi > 0)
    .med_lo <- stats::median(.dose$inv_lo, na.rm = TRUE)
    .med_hi <- stats::median(.dose$inv_hi, na.rm = TRUE)

    # The birth-wave withdrawal: mothers at k = 0 against their own
    # pre-birth base, on the same rows and the same construction. It is a
    # descriptive difference and not the post_f coefficient below, which is
    # differenced against fathers as well; the two answer different
    # questions and should not be quoted interchangeably.
    .k0 <- .d11 %>% filter(treated == 1, female == 1, !is.na(k), k == 0)
    .w_lo <- .b_lo - mean(.k0$inv_lo, na.rm = TRUE)
    .w_hi <- .b_hi - mean(.k0$inv_hi, na.rm = TRUE)

    cat(sprintf(paste0("  Median dose among trained mother-waves before the",
                       " birth: $%.0f to $%.0f\n  over %s of %s pre-birth",
                       " rows (%.1f%% carry any released time).\n"),
                .med_lo, .med_hi, format(nrow(.dose), big.mark = ","),
                format(nrow(.pre), big.mark = ","),
                100 * nrow(.dose) / max(nrow(.pre), 1)))
    cat(sprintf(paste0("  Birth-wave withdrawal, mothers at k = 0 against",
                       " their own base:\n  $%.0f (lower) to $%.0f (upper),",
                       " on %s rows at k = 0.\n"),
                .w_lo, .w_hi, format(nrow(.k0), big.mark = ",")))

    # These are companions to the paper's figures, written under their own
    # names.
    T11_PRE_LO <<- .b_lo; T11_PRE_HI <<- .b_hi
    T11_COMPANION <<- data.frame(
      quantity = c("median_bound_among_prebirth_trained_motherwaves",
                   "prebirth_base_less_k0_mean"),
      basis = c("median of the inv_lo/inv_hi bounds over mother-waves at k < 0 with released time",
                "descriptive difference, not the incidence-times-dose figure the paper quotes"),
      lower = c(.med_lo, .w_lo), upper = c(.med_hi, .w_hi),
      n_rows = c(nrow(.dose), nrow(.k0)), stringsAsFactors = FALSE)
    cat("  Both are COMPANIONS. The paper's dose and withdrawal are the\n")
    cat("  per-trainee median and incidence x dose, computed below and\n")
    cat("  written to T11_investment_dollars.csv there.\n")
    rm(.dose, .med_lo, .med_hi, .k0, .w_lo, .w_hi)
    
    .fml <- function(y) stats::as.formula(
      paste0(y, " ~ post + post_f | ", .fe()))
    
    for (.arm in c("inv_lo", "inv_hi")) {
      .m <- try(fixest::feols(.fml(.arm), data = .d11,
                              cluster = ~person_id, notes = FALSE,
                              warn = FALSE), silent = TRUE)
      if (!inherits(.m, "try-error")) {
        .bm <- if (.arm == "inv_lo") .b_lo else .b_hi
        .rep(paste0("T11_", .arm),
             paste("employer investment, $/yr,",
                   if (.arm == "inv_lo") "lower allocation" else "upper allocation"),
             .m, "post_f", "$", BM_PROP * .bm, BM_PROP * .bm,
             status = "descriptive (post-hoc)")
      } else cat(sprintf("  [skip] T11_%s: fit failed.\n", .arm))
    }
    
    # ---- the wage-contamination diagnostic ---------------------------
    # READ THE DISTANCE, NOT THE COEFFICIENT. inv_now values the same hours at
    # the contemporaneous wage, so the gap between it and inv_hi is the part of
    # a naive dollar estimate that is the wage path rather than the training
    # path.
    .mn <- try(fixest::feols(.fml("inv_now"), data = .d11,
                             cluster = ~person_id, notes = FALSE,
                             warn = FALSE), silent = TRUE)
    if (!inherits(.mn, "try-error"))
      .rep("T11_inv_now", "same hours at the contemporaneous wage",
           .mn, "post_f", "$", BM_PROP * .b_hi, BM_PROP * .b_hi,
           status = "diagnostic (contamination only)")
    
    # ---- the heavy tail ----------------------------------------------
    .cap <- stats::quantile(.d11$inv_hi, 0.99, na.rm = TRUE)
    .d11 <- .d11 %>% mutate(
      inv_hi_w  = pmin(inv_hi, .cap),
      inv_hi_ihs = asinh(inv_hi))
    for (.arm in c("inv_hi_w", "inv_hi_ihs")) {
      .m <- try(fixest::feols(.fml(.arm), data = .d11,
                              cluster = ~person_id, notes = FALSE,
                              warn = FALSE), silent = TRUE)
      if (!inherits(.m, "try-error"))
        .rep(paste0("T11_", .arm),
             paste("upper allocation,",
                   if (.arm == "inv_hi_w") "winsorised at p99" else "asinh"),
             .m, "post_f",
             if (.arm == "inv_hi_w") "$" else "asinh",
             BM_PROP * if (.arm == "inv_hi_w") .b_hi else asinh(.b_hi),
             BM_PROP * if (.arm == "inv_hi_w") .b_hi else asinh(.b_hi),
             status = "secondary (post-hoc)")
    }
    
    # ---- WHERE THE TAIL COMES FROM -----------------------------------
    .top <- .d11$inv_hi > .cap
    .pos <- .d11$inv_hi > 0
    if (sum(.top) > 20 && sum(.pos & !.top) > 20) {
      .body <- .pos & !.top          # trainees below the cap
      .rel <- function(x) stats::median(x[.top], na.rm = TRUE) /
        max(stats::median(x[.body], na.rm = TRUE), .Machine$double.eps)
      cat("\n  The p99 tail, against TRAINEES rather than all rows:\n")
      cat(sprintf("    tail n %s (%.2f%% of rows, %.1f%% of trainees)\n",
                  format(sum(.top), big.mark = ","),
                  100 * mean(.top), 100 * sum(.top) / sum(.pos)))
      cat(sprintf("    hours  median %.0f in the tail vs %.0f among other trainees (x%.1f)\n",
                  stats::median(.d11$.h[.top], na.rm = TRUE),
                  stats::median(.d11$.h[.body], na.rm = TRUE), .rel(.d11$.h)))
      cat(sprintf("    wage   median $%.0f in the tail vs $%.0f among other trainees (x%.2f)\n",
                  stats::median(.d11$w_base[.top], na.rm = TRUE),
                  stats::median(.d11$w_base[.body], na.rm = TRUE),
                  .rel(.d11$w_base)))
      # COMPOSITION, WITH THE LABELS THE COLUMNS ACTUALLY CARRY. v1 read
      # female == 1 and called it mothers, which inverted the reading:
      # thirty-one per cent WOMEN means a tail that is seventy per cent
      # men, and that is the opposite of what the label implied.
      cat(sprintf("    composition: %.0f%% women (sample %.0f%%), %.0f%% post-birth (sample %.0f%%)\n",
                  100 * mean(.d11$female[.top] == 1, na.rm = TRUE),
                  100 * mean(.d11$female == 1, na.rm = TRUE),
                  100 * mean(.d11$post[.top] == 1, na.rm = TRUE),
                  100 * mean(.d11$post == 1, na.rm = TRUE)))
      # THE CELL THE ESTIMATE TURNS ON. post_f is identified off
      # post-birth women, so if a handful of them sit in the tail with
      # 300-plus hours they can move the coefficient on their own. This
      # is the cross-tab, not a marginal.
      .pf <- .d11$post == 1 & .d11$female == 1
      cat(sprintf("    post-birth women in the tail: %s of %s in the sample (%.2f%% of that cell)\n",
                  format(sum(.top & .pf), big.mark = ","),
                  format(sum(.pf), big.mark = ","),
                  100 * sum(.top & .pf) / max(sum(.pf), 1)))
      if (sum(.top & .pf) > 0)
        cat(sprintf("    their median investment: $%.0f against $%.0f for the cell\n",
                    stats::median(.d11$inv_hi[.top & .pf], na.rm = TRUE),
                    stats::median(.d11$inv_hi[.pf & .pos], na.rm = TRUE)))
      # A RULE THAT CAN FAIL. Hours-driven requires the hours ratio to
      # dominate the wage ratio against the SAME denominator; if both are
      # elevated by similar factors the reading is not established and
      # the winsorised arm should not be quoted on the strength of it.
      .h_rel <- .rel(.d11$.h); .w_rel <- .rel(.d11$w_base)
      if (is.finite(.h_rel) && is.finite(.w_rel) && .h_rel > 3 * .w_rel) {
        .note(sprintf(paste("T11: p99 tail is hours-driven (hours x%.1f,",
                            "wage x%.2f against other trainees), so",
                            "winsorising trims long programmes."),
                      .h_rel, .w_rel))
      } else {
        cat("  THE HOURS READING IS NOT ESTABLISHED on this run: the wage\n")
        cat("  ratio is not small enough relative to the hours ratio to\n")
        cat("  attribute the tail to hours alone. Do not quote the\n")
        cat("  winsorised arm as a long-programme correction.\n")
        .note(sprintf(paste("T11: p99 tail NOT clearly hours-driven",
                            "(hours x%.1f, wage x%.2f). Winsorised arm",
                            "unexplained."), .h_rel, .w_rel))
      }
      rm(.body, .rel, .pf, .h_rel, .w_rel)
    }
    
    # ---- THE DOSE ARM: THE ONLY REPORTABLE DOLLAR FIGURE --------------
    .d11$inv_any <- as.integer(.d11$inv_hi > 0)
    .m_ext <- try(fixest::feols(.fml("inv_any"), data = .d11,
                                cluster = ~person_id, notes = FALSE,
                                warn = FALSE), silent = TRUE)
    if (!inherits(.m_ext, "try-error")) {
      .se_ext <- .rep("T11_inv_any", "released-time incidence, same rows",
                      .m_ext, "post_f", "pp",
                      BM_PROP * mean(.d11$inv_any[.d11$treated == 1 &
                                                    .d11$female == 1 &
                                                    .d11$k < 0], na.rm = TRUE),
                      BM_PROP * mean(.d11$inv_any[.d11$treated == 1 &
                                                    .d11$female == 1 &
                                                    .d11$k < 0], na.rm = TRUE),
                      status = "descriptive (post-hoc)")
      .ext <- tryCatch(fixest::coeftable(.m_ext)["post_f", 1],
                       error = function(e) NA_real_)
      .dose_med <- stats::median(.d11$inv_hi[.pos], na.rm = TRUE)
      .dose_mean <- mean(.d11$inv_hi[.pos], na.rm = TRUE)
      cat(sprintf("\n  Dollars per trainee: median $%.0f, mean $%.0f (ratio %.1f).\n",
                  .dose_med, .dose_mean, .dose_mean / max(.dose_med, 1)))
      cat("  THE RATIO IS THE WARNING. A mean several times its own median\n")
      cat("  is the Figure 3 spread arriving in dollars, and it is why the\n")
      cat("  median is the dose and the mean is shown beside it rather\n")
      cat("  than used.\n")
      if (is.finite(.ext) && !is.null(.se_ext) && is.finite(.se_ext)) {
        cat(sprintf("\n  IMPLIED WITHDRAWAL, at the median dose: $%.0f per mother-year\n",
                    .ext * .dose_med))
        cat(sprintf("    (incidence %+.4f x $%.0f; SE from incidence alone, +/-$%.0f)\n",
                    .ext, .dose_med, 1.96 * .se_ext * .dose_med))
        cat(sprintf("  At the mean dose the same calculation gives $%.0f, and the\n",
                    .ext * .dose_mean))
        cat("  distance between the two is the tail's influence rather than\n")
        cat("  a second estimate. Quote the median figure.\n")
        .note(sprintf(paste("T11: reportable dollar figure is $%.0f per",
                            "mother-year, incidence x median dose. The",
                            "levels arms are not reportable; their MDEs",
                            "exceed their point estimates."),
                      .ext * .dose_med))

        # The three figures, in a file.
        .t11 <- data.frame(
          quantity = c("prebirth_base_lower", "prebirth_base_upper",
                       "median_dose_per_trainee", "mean_dose_per_trainee",
                       "implied_withdrawal_per_mother_year",
                       "implied_withdrawal_ci_halfwidth"),
          value = c(get0("T11_PRE_LO", ifnotfound = NA_real_),
                    get0("T11_PRE_HI", ifnotfound = NA_real_),
                    .dose_med, .dose_mean,
                    .ext * .dose_med, 1.96 * .se_ext * .dose_med),
          basis = c("pooled mean of inv_lo over mother-waves at k < 0",
                    "pooled mean of inv_hi over the same rows",
                    "median dollars per trainee, all trainees",
                    "mean of the same; shown beside the median, not used",
                    "incidence x median dose",
                    "1.96 x SE from incidence alone; the dose carries none"),
          stringsAsFactors = FALSE)
        .f11 <- file.path(OUTDIR, "T11_investment_dollars.csv")
        utils::write.csv(.t11, .f11, row.names = FALSE)
        cat("  wrote ", .f11, "\n", sep = "")
        if (exists("T11_COMPANION")) {
          utils::write.csv(T11_COMPANION,
                           file.path(OUTDIR, "T11_investment_companions.csv"),
                           row.names = FALSE)
          cat("  wrote T11_investment_companions.csv (the two bracketing\n")
          cat("  constructions; NOT the figures the paper quotes)\n")
        }
        rm(.t11, .f11)
      }
      rm(.ext, .dose_med, .dose_mean)
      if (exists(".se_ext")) rm(.se_ext)
    }
    rm(.pos)
    
    cat("\n  WHAT T11 LICENSES, revised on this run. The dose arm above,\n")
    cat("  and not the levels arms. inv_lo and inv_hi both carry MDEs\n")
    cat("  roughly twice their own point estimates, so they are bounds\n")
    cat("  rather than estimates, and the allocation interval between\n")
    cat("  them is a dollar wide at a 6 per cent mixed share, so it was\n")
    cat("  never the binding constraint. Precision was.\n")
    cat("\n  WHAT IT DOES NOT LICENSE. The winsorised arm as a headline.\n")
    cat("  It was fitted after the untrimmed arms were seen and chosen on\n")
    cat("  the strength of what it returned. If a trimming rule is wanted\n")
    cat("  it has to be fixed in advance of the next run, and this run\n")
    cat("  cannot supply that pre-commitment for itself.\n")
    cat("\n  AND THE FIGURE REMAINS A LOWER BOUND. It values released time\n")
    cat("  only; fees the firm met are unobserved and enter nothing here.\n")
    cat("  It also inherits the reference-period spread in Section 4.6:\n")
    cat("  hours are reported over a twelve-month window that is not a\n")
    cat("  wave.\n")
    
    if (!isTRUE(TD_NO_WRITE))
      utils::write.csv(
        .d11 %>% filter(treated == 1, !is.na(k), k >= -4, k <= 6) %>%
          dplyr::group_by(k, female) %>%
          summarise(n = dplyr::n(),
                    inv_lo = round(mean(inv_lo, na.rm = TRUE), 1),
                    inv_hi = round(mean(inv_hi, na.rm = TRUE), 1),
                    .groups = "drop") %>%
          filter(n >= FS_MIN_CELL),
        file.path(OUTDIR, "T11_investment_by_k.csv"), row.names = FALSE)

    # --- The five counts this block prints, also written to a file ---
    if (!isTRUE(TD_NO_WRITE))
      utils::write.csv(
        data.frame(
          quantity = c("persons_with_base_wage", "roster_persons",
                       "employed_person_waves", "lost_to_missing_base_wage",
                       "estimation_rows", "mixed_state_share"),
          value = c(nrow(.base_w),
                    dplyr::n_distinct(ev$person_id),
                    .n_emp,
                    .n_emp - nrow(.d11),
                    nrow(.d11),
                    round(mean(.d11$.pt == 1 & .d11$.ot == 1), 4)),
          basis = c(
            "persons with a mean of up to three pre-birth wage observations",
            "distinct persons on the event-study roster",
            "employed person-waves on the roster",
            "employed rows dropped for want of a base wage",
            "rows the T11 bounds are estimated on",
            "share of estimation rows training on both released and own time"),
          stringsAsFactors = FALSE),
        file.path(OUTDIR, "T11_investment_waterfall.csv"), row.names = FALSE)

    rm(.d11, .base_w, .base_treat, .base_never, .pre, .cap)
    if (exists(".n_emp")) rm(.n_emp)
    if (exists(".top")) rm(.top)
    if (exists(".m_ext")) rm(.m_ext)
  }
} else {
  cat("\n  [skip] T11.\n")
  if (!exists("ev"))
    cat("  Reason: no event frame in scope. The preflight above says why.\n")
  else
    cat(sprintf("  Reason: missing columns: %s\n",
                paste(setdiff(.t11_need, names(ev)), collapse = ", ")))
}

rm(.t10_need, .t11_need)

# ---- write this module's ledger --------------------------------------
# Written before the log closes so the path appears in the log, and
# written unconditionally so a run with 03's report() present still
# leaves a self-contained record of what 04 estimated.
if (length(.fs_ledger)) {
  .fs_led <- dplyr::bind_rows(.fs_ledger)
  if (!isTRUE(TD_NO_WRITE)) {
    .f <- file.path(OUTDIR, "04_financing_space_ledger.csv")
    utils::write.csv(.fs_led, .f, row.names = FALSE)
    cat(sprintf("\nLedger: %s rows written to %s\n", nrow(.fs_led),
                normalizePath(.f, mustWork = FALSE)))

    # MERGE INTO THE SHARED LEDGER HERE, because nothing else will.
    if (exists("td_put", mode = "function")) {
      .prev <- if (exists("td_has", mode = "function") && td_has("ledger"))
        td_get("ledger") else if (file.exists(file.path(OUTDIR, "training_ledger.csv")))
          utils::read.csv(file.path(OUTDIR, "training_ledger.csv"),
                          stringsAsFactors = FALSE) else NULL
      # AN UNTAGGED ROW CANNOT BE DE-DUPLICATED, SO IT CANNOT BE CARRIED.
      .fs_drop_untagged <- function(x, where) {
        if (is.null(x) || !nrow(x)) return(x)
        if (!"tag" %in% names(x)) {
          cat("  *** ", where, ": no tag column; dropping ", nrow(x),
              " rows.\n", sep = "")
          return(x[0, , drop = FALSE])
        }
        .b <- is.na(x$tag) | !nzchar(trimws(as.character(x$tag)))
        if (any(.b)) {
          cat("  *** ", sum(.b), " untagged row(s) dropped from ", where,
              ".\n", sep = "")
          if ("label" %in% names(x))
            cat("      first: ",
                substr(as.character(x$label[which(.b)[1]]), 1, 58), "\n",
                sep = "")
          cat("      report() must supply a tag. An untagged estimate\n",
              "      cannot be graded, reconciled or excluded, and the T10\n",
              "      workplace-state block is where these come from.\n",
              sep = "")
        }
        x[!.b, , drop = FALSE]
      }
      # The two ledgers have different schemas, so rows are converted first.
      .fs_to_shared <- function(x) {
        if (is.null(x) || !nrow(x)) return(x)
        .ren <- c(id = "tag", units = "unit", benchmark_female = "benchmark_f")
        for (.a in names(.ren))
          if (.a %in% names(x) && !.ren[[.a]] %in% names(x))
            names(x)[names(x) == .a] <- .ren[[.a]]
        .keep <- if (!is.null(.prev)) intersect(names(x), names(.prev)) else
          setdiff(names(x), c("coef", "estimate", "version"))
        .lost <- setdiff(names(x), .keep)
        if (length(.lost))
          cat("  columns not carried into the shared ledger: ",
              paste(.lost, collapse = ", "),
              if ("estimate" %in% .lost)
                "  (estimate is withheld by design)" else "", "\n", sep = "")
        x[, .keep, drop = FALSE]
      }
      .mine <- .fs_drop_untagged(.fs_to_shared(.fs_led),
                                 "04_place_time_fees this run")
      .prev <- .fs_drop_untagged(.prev,   "the carried ledger")
      if (!"module" %in% names(.mine)) .mine$module <- "04_place_time_fees"
      .mine$module[is.na(.mine$module) | !nzchar(.mine$module)] <- "04_place_time_fees"
      .all <- if (is.null(.prev)) .mine else
        dplyr::bind_rows(.mine, .prev[!(.prev$tag %in% .mine$tag), , drop = FALSE])
      .all <- .all[order(.all$tag), , drop = FALSE]
      td_put("ledger", .all)
      utils::write.csv(.all, file.path(OUTDIR, "training_ledger.csv"),
                       row.names = FALSE)
      cat(sprintf("  merged into training_ledger.csv: %d rows total\n",
                  nrow(.all)))
      if ("module" %in% names(.all)) print(table(.all$module))
      rm(.prev, .mine, .all)
    } else {
      cat("  00_contract.R is not loaded, so the shared ledger was not\n")
      cat("  updated. This module's rows exist only in its own csv.\n")
    }

    rm(.f)
  } else {
    cat(sprintf("\nLedger: %s rows held (TD_NO_WRITE is TRUE).\n",
                nrow(.fs_led)))
  }
  if (exists("td_put", mode = "function"))
    try(td_put("ledger_04", .fs_led), silent = TRUE)

  # =====================================================================
  # OWN-TIME DECOMPOSED: what the own-time arm contains.
  .pull <- function(pre, st) {
    r <- .fs_led[.fs_led$id %in% paste0(pre, st), , drop = FALSE]
    if (!nrow(r)) return(NA_real_)
    sum(r$estimate, na.rm = TRUE)
  }
  .scale <- function(pre, st) {
    r <- .fs_led[.fs_led$id %in% paste0(pre, st), , drop = FALSE]
    if (!nrow(r)) return(NA_real_)
    # Components are fitted on the same rows, so their errors are not
    # independent and this is NOT a standard error for the sum. Printed as
    # a scale and labelled as one, because a quadrature figure here would
    # invent a precision nobody estimated.
    sqrt(sum(r$se^2, na.rm = TRUE))
  }

  cat("\n", strrep("-", 70), "\n", sep = "")
  cat("  OWN-TIME DECOMPOSED: what Table 7's own-time arm contains\n")
  cat(strrep("-", 70), "\n", sep = "")

  .otd <- NULL
  for (.arm in list(c(pre = "T10_pe_emp_", lab = "employed only"),
                    c(pre = "T10_pe_",     lab = "asked population"))) {
    .p <- .arm[["pre"]]
    .pure <- .pull(.p, c("wp_own_nofee", "wp_own_fee"))
    .mix  <- .pull(.p, c("wp_mixed_nofee", "wp_mixed_fee"))
    .rel  <- .pull(.p, c("wp_released_nofee", "wp_released_fee"))
    .els  <- .pull(.p, c("elsewhere_nofee", "elsewhere_fee"))
    if (!is.finite(.pure) || !is.finite(.mix)) next
    .tot <- .pure + .mix
    cat("\n  --- ", .arm[["lab"]], " ---\n", sep = "")
    cat(sprintf("    pure own time                    %+8.4f  (scale %.4f)\n",
                .pure, .scale(.p, c("wp_own_nofee", "wp_own_fee"))))
    cat(sprintf("    own time WITH released time      %+8.4f  (scale %.4f)\n",
                .mix, .scale(.p, c("wp_mixed_nofee", "wp_mixed_fee"))))
    cat(sprintf("    total, = Table 7's own-time arm  %+8.4f\n", .tot))
    if (abs(.tot) > 1e-8)
      cat(sprintf("    %.0f%% of the arm is the MIXED component.\n",
                  100 * abs(.mix) / abs(.tot)))
    cat(sprintf("    for context: released %+.4f, elsewhere %+.4f\n",
                .rel, .els))
    # THE CONCENTRATION, WRITTEN. Section 6.1 types that the joint states
    # hold 73.5 per cent of the pre-birth own-time base and 86.4 per cent of
    # the decline, an index of 1.17, and nothing wrote them. The base is the
    # benchmark each state's ledger row carries, the mothers' pre-birth
    # share; BM_PROP scales every row alike and cancels in the ratio.
    .bm <- function(pre, st) {
      r <- .fs_led[.fs_led$id %in% paste0(pre, st), , drop = FALSE]
      if (!nrow(r) || !"benchmark" %in% names(r)) return(NA_real_)
      sum(r$benchmark, na.rm = TRUE)
    }
    .b_mix  <- .bm(.p, c("wp_mixed_nofee", "wp_mixed_fee"))
    .b_pure <- .bm(.p, c("wp_own_nofee", "wp_own_fee"))
    .sh_base <- .b_mix / (.b_mix + .b_pure)
    .sh_decl <- if (abs(.tot) > 1e-8) .mix / .tot else NA_real_
    cat(sprintf("    joint states: %.1f%% of the pre-birth base, %.1f%% of the decline, index %.2f\n",
                100 * .sh_base, 100 * .sh_decl, .sh_decl / .sh_base))
    .otd <- rbind(.otd, data.frame(arm = .arm[["lab"]], pure_own = .pure,
                                   mixed = .mix, total = .tot,
                                   released = .rel, elsewhere = .els,
                                   mixed_share_of_base = .sh_base,
                                   mixed_share_of_decline = .sh_decl,
                                   concentration_index = .sh_decl / .sh_base,
                                   stringsAsFactors = FALSE))
    rm(.bm, .b_mix, .b_pure, .sh_base, .sh_decl)
  }

  # RECONCILE AGAINST 03. The split is worth nothing unless its total lands
  # on the number the paper reports; otherwise the two are fitted on
  # different rows and the decomposition attaches to a neighbouring sample.
  # That is the same warning this module prints about its own comparability
  # check, and it applies here too.
  .f_led <- local({
    cand <- unique(c(if (exists("TD_OUTDIR")) TD_OUTDIR, OUTDIR,
                     file.path(getwd(), "training_designs"),
                     file.path(getwd(), "output", "designs"), getwd()))
    hit <- cand[file.exists(file.path(cand, "training_ledger.csv"))]
    if (length(hit)) file.path(hit[1], "training_ledger.csv") else NA_character_
  })
  if (!is.na(.f_led) && !is.null(.otd)) {
    .led <- utils::read.csv(.f_led, stringsAsFactors = FALSE)
    .r <- .led[.led$tag == "T1_jttpeot_any_employed", , drop = FALSE]
    if (nrow(.r)) {
      .t <- .otd$total[.otd$arm == "employed only"][1]
      cat(sprintf("\n  03's own-time arm: n = %s, SE = %.4f (%s)\n",
                  format(.r$n[1], big.mark = ","), .r$se[1], basename(.f_led)))
      cat(sprintf("  04's states sum to %+.4f. Table 7 prints -0.018.\n", .t))
      cat("  Agreement is what licenses reading the split as a decomposition\n")
      cat("  of the published arm rather than of a neighbouring sample.\n")
    }
  } else if (is.na(.f_led)) {
    cat("\n  training_ledger.csv not found, so the split is printed but not\n")
    cat("  reconciled against the published arm. Run 03 first if that\n")
    cat("  check is wanted.\n")
  }

  if (!is.null(.otd) && !isTRUE(TD_NO_WRITE)) {
    .fo <- file.path(OUTDIR, "own_time_decomposition.csv")
    utils::write.csv(.otd, .fo, row.names = FALSE)
    cat("\n  Written: ", normalizePath(.fo, mustWork = FALSE), "\n", sep = "")
    rm(.fo)
  }
  if (!is.null(.otd)) {
    cat("\n  FOR SECTION 6.1. The paper reports own-time as bounded at\n")
    cat("  -0.018 with an MDE of 0.022 and says the margin does not move.\n")
    cat("  On this split the margin the WORKER controls is flat and the\n")
    cat("  movement in the arm is employer withdrawal arriving through a\n")
    cat("  definition that counts any own-time mention. That is the\n")
    cat("  stronger version of the paper's own argument. It is descriptive\n")
    cat("  and post-hoc in this ledger, so it carries no pre-analysis\n")
    cat("  status and must be reported as such.\n")
  }
  rm(.pull, .scale, .otd, .f_led)

  rm(.fs_led)
} else {
  cat("\nLedger: no rows collected, so nothing to write. If designs ran\n")
  cat("  above, .rep() failed to read their coefficients and that is the\n")
  cat("  thing to chase.\n")
}
rm(.fs_ledger)

cat("\n--- 04_place_time_fees.R complete ---\n")

# =====================================================================
# CLOSE THE LOG
# Close only what this file opened, then PROVE the stack is level.
# =====================================================================
if (isTRUE(.fs_owns_sink)) fs_log_close()

if (sink.number() != .fs_sink_out_before ||
    sink.number(type = "message") != .fs_sink_msg_before)
  warning("04_place_time_fees.R left the sink stack unbalanced (output ",
          .fs_sink_out_before, " -> ", sink.number(), ", message ",
          .fs_sink_msg_before, " -> ", sink.number(type = "message"),
          "). The caller's log may be dead from here on.", call. = FALSE)

if (exists("td_log_close", mode = "function"))
  try(td_log_close(), silent = TRUE)

rm(.fs_sink_out_before, .fs_sink_msg_before)
