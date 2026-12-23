# =============================================================================
# paper_tables.R writes the table fragments and the macro files that the
# manuscript reads, and copies them to the paper's tables folder.
# =============================================================================

suppressPackageStartupMessages(library(dplyr))

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

# =====================================================================
# LOG

.pt2_base <- if (exists(".TD_SINK_BASE", envir = globalenv()))
  get(".TD_SINK_BASE", envir = globalenv()) else 0L
.pt2_acct <- exists(".TD_LOG", envir = globalenv()) &&
  exists("depth", envir = get(".TD_LOG", envir = globalenv()))
if (!isTRUE(get0("PT_KEEP_SINK", ifnotfound = FALSE)) &&
    sink.number() > .pt2_base && !.pt2_acct) {
  cat("  a sink was open at depth ", sink.number(), " and no log in this ",
      "session\n  accounts for it, so a previous run died with it open. ",
      "Unwinding to ", .pt2_base, "\n  and opening this run's own log. ",
      "td_log_rescue() does the same by hand.\n", sep = "")
  # The message sink floors at 2, so a loop on `> 0` would never end.
  while (sink.number(type = "message") > 2L) sink(type = "message")
  while (sink.number() > .pt2_base) sink()
}
.pt2_sink_before <- sink.number()
.pt2_msg_before  <- sink.number(type = "message")
.pt2_owns <- (.pt2_sink_before == 0L)
.pt2_log  <- NA_character_
if (.pt2_owns) {
  .pt2_dir <- if (exists("LOG_DIR")) LOG_DIR else
    file.path(if (exists("PROJ_ROOT")) PROJ_ROOT else getwd(), "run_logs")
  dir.create(.pt2_dir, showWarnings = FALSE, recursive = TRUE)
  .pt2_log <- file.path(.pt2_dir, paste0(
    "paper_tables_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".log"))
  sink(.pt2_log, split = TRUE)
  cat("Log: ", .pt2_log, "\n", sep = "")
  cat("  (standalone run; this file owns the sink and will close it)\n")
  cat("  If a builder aborts, restore the console with: pt_log_close()\n")
} else {
  cat("Log: inheriting a sink already open (", .pt2_sink_before,
      " output). This run is\n  written into whatever is already recording.\n",
      sep = "")
}
pt_log_close <- function() {
  if (!isTRUE(get0(".pt2_owns", ifnotfound = FALSE))) {
    cat("pt_log_close(): this file does not own a sink; nothing to do.\n")
    return(invisible(NULL))
  }
  while (sink.number(type = "message") > .pt2_msg_before) sink(type = "message")
  while (sink.number() > .pt2_sink_before) sink()
  cat("Log written to ", .pt2_log, "\n", sep = "")
  invisible(.pt2_log)
}

# A stop closes this file's log first.
.pt_fail <- function(...) {
  try(pt_log_close(), silent = TRUE)
  stop(..., call. = FALSE)
}

# -----------------------------------------------------------------------------
# Paths. 00_contract.R owns them.
.pt_chr <- function(nm) {
  v <- get0(nm, ifnotfound = NULL)
  if (is.character(v) && length(v) == 1L && nzchar(v)) v else NULL
}
.pt_norm <- function(x) normalizePath(x, winslash = "/", mustWork = FALSE)

# The contract names this script needs before it can run.
.PT_NEEDS    <- c("PROJ_ROOT", "DIR_TABLES", "DIR_DESIGNS")
.PT_NEEDS_FN <- c("td_frame", "td_get")
.pt_missing <- function() c(
  .PT_NEEDS[vapply(.PT_NEEDS, function(n) is.null(.pt_chr(n)), logical(1))],
  .PT_NEEDS_FN[!vapply(.PT_NEEDS_FN, exists, logical(1), mode = "function")])

.miss <- .pt_missing()
if (length(.miss)) {
  .c <- c("00_contract.R", file.path("..", "00_contract.R"))
  .c <- .c[file.exists(.c)]
  if (!length(.c))
    .pt_fail("00_contract.R not found from ", getwd(), ".\n",
             "This run needs it for: ", paste(.miss, collapse = ", "), ".\n",
             "setwd() to the project root and source this file again.")
  cat("Contract: not loaded in this session (missing ",
      paste(.miss, collapse = ", "), ");\n  sourcing ", .pt_norm(.c[1]),
      "\n", sep = "")
  # THE SINK BASE IS THE ONE A CONTRACT LOADED FIRST WOULD HAVE SET. The
  # contract records the sink depth when it first loads, and this file's own
  # log is open by now; left alone, the base would count that log, and a later
  # run in this session could not tell an orphaned sink from its own.
  .pt_had_base <- exists(".TD_SINK_BASE", envir = globalenv())
  tryCatch(source(.c[1]), error = function(e)
    .pt_fail("00_contract.R stopped while loading:\n  ", conditionMessage(e)))
  if (!.pt_had_base && exists(".TD_SINK_BASE", envir = globalenv()))
    assign(".TD_SINK_BASE", .pt2_sink_before, envir = globalenv())
  rm(.c, .pt_had_base)
  .miss <- .pt_missing()
  if (length(.miss))
    .pt_fail("00_contract.R was loaded but does not provide: ",
             paste(.miss, collapse = ", "),
             ".\nA partially-loaded contract fails far from here.")
}
rm(.miss)

# Tables are built in TEXDIR and copied to the folder that the paper reads, so a
# table with a missing number can be held back.
TEXDIR <- if (!is.null(.pt_chr("TEXDIR"))) TEXDIR else
  if (!is.null(.pt_chr("DIR_TABLES"))) DIR_TABLES else
    if (!is.null(.pt_chr("PROJ_ROOT"))) file.path(PROJ_ROOT, "output", "tables") else
      file.path(getwd(), "output", "tables")

# PAPER_TABLES: the tables folder beside the manuscript.
PAPER_TABLES <- if (!is.null(.pt_chr("PAPER_TABLES"))) PAPER_TABLES else {
  .m <- .pt_chr("MANUSCRIPT")
  if (is.null(.m) || !file.exists(.m)) {
    .r <- if (!is.null(.pt_chr("PROJ_ROOT"))) PROJ_ROOT else getwd()
    .h <- list.files(.r, pattern = "^Motherhood_training.*[.]tex$",
                     recursive = TRUE, full.names = TRUE)
    .h <- .h[!grepl("(^|/)(_archive|figs)(/|$)", .h)]
    if (length(.h)) {
      .d <- lengths(strsplit(.h, "/"))
      .h <- .h[order(.d, -as.numeric(file.info(.h)$mtime),
                     -xtfrm(basename(.h)))]
      .m <- .h[1]
      cat("  manuscript, by search: ", .m, "\n", sep = "")
      if (length(.h) > 1L)
        cat("    ", length(.h) - 1L, " other draft(s) matched. Pin MANUSCRIPT",
            " in the contract\n     so every script reads the same",
            " draft.\n", sep = "")
    }
  }
  # Kept for the macro scan at the end of this file.
  if (!is.null(.m) && !is.na(.m) && file.exists(.m))
    PT_MANUSCRIPT <<- .m
  if (!is.null(.m) && !is.na(.m) && file.exists(.m))
    file.path(dirname(.m), "tables")
  else if (!is.null(.pt_chr("PROJ_ROOT"))) file.path(PROJ_ROOT, "tables")
  else file.path(getwd(), "tables")
}
if (exists(".m")) rm(.m)
if (exists(".h")) rm(.h)
if (exists(".d")) rm(.d)
if (exists(".r")) rm(.r)

dir.create(TEXDIR,       showWarnings = FALSE, recursive = TRUE)
dir.create(PAPER_TABLES, showWarnings = FALSE, recursive = TRUE)

if (identical(.pt_norm(TEXDIR), .pt_norm(PAPER_TABLES)))
  .pt_fail("TEXDIR and PAPER_TABLES resolve to the same folder:\n  ", TEXDIR,
       "\nFragments would be built into the folder the manuscript reads and\n",
       "sync_paper()'s \\tofill gate would have nothing to withhold from.")

cat("  TEXDIR (build): ", TEXDIR, "\n",
    "  PAPER_TABLES:   ", PAPER_TABLES, "\n", sep = "")

# The folders searched for each csv file.
PT_CSV_DIRS <- if (exists("PT_CSV_DIRS")) PT_CSV_DIRS else {
  .r <- if (!is.null(.pt_chr("PROJ_ROOT"))) PROJ_ROOT else getwd()
  .d <- if (!is.null(.pt_chr("project_dir"))) project_dir else .r
  unique(c(.pt_chr("OUTDIR"), .pt_chr("PRE_DIR"),
           .pt_chr("DIR_DESIGNS"), .pt_chr("DIR_TABLES"), .pt_chr("DIR_DATA"),
           list.dirs(file.path(.r, "output"), recursive = FALSE),
           if (!identical(.pt_norm(.d), .pt_norm(.r)))
             list.dirs(.d, recursive = FALSE),
           .r))
}
PT_CSV_DIRS <- PT_CSV_DIRS[dir.exists(PT_CSV_DIRS)]
cat("  csv search path (", length(PT_CSV_DIRS), " folders):\n", sep = "")
for (.i in PT_CSV_DIRS) cat("      ", .i, "\n", sep = "")
if (exists(".i")) rm(.i)
if (exists(".r")) rm(.r)
if (exists(".d")) rm(.d)

# -----------------------------------------------------------------------------
# Formatting. \tofill prints a red rule, so a cell the run could not supply is
# visible rather than blank.
# =============================================================================

TOFILL <- "\\tofill"

# UNDEF prints a dash for a cell that is undefined by construction, such as a
# first difference at the earliest horizon; \tofill marks a cell the run failed
# to supply.
UNDEF <- "\\multicolumn{1}{c}{---}"

# A FALLBACK DEFINITION IS NOT A PLACEHOLDER CELL. data_section_numbers.tex
# ends with \providecommand{\X}{\tofill} for every CamelCase control sequence
# the manuscript uses that this run did not write.
.pt_has_tofill <- function(lines) {
  .def <- grepl("\\\\(new|provide|renew)command\\s*\\{\\\\[A-Za-z]+\\}\\s*\\{\\\\tofill\\}",
                lines)
  any(grepl("tofill", lines[!.def], fixed = TRUE))
}

# The clock the fragment audit at the foot compares against. Taken before
# anything is written, so a fragment older than it was left by an earlier
# run whatever its two copies say about each other.
.PT_RUN_START <- Sys.time()

fmt <- function(x, digits = 4, signed = TRUE) {
  if (length(x) != 1 || !is.finite(x)) return(TOFILL)
  s <- formatC(abs(x), format = "f", digits = digits)
  sg <- if (!signed) (if (x < 0) "-" else "") else (if (x < 0) "-" else "+")
  paste0("$", sg, s, "$")
}
fmt_p <- function(x) {
  if (length(x) != 1 || !is.finite(x)) return(TOFILL)
  if (x < 0.001) "$<0.001$" else formatC(x, format = "f", digits = 3)
}
fmt_plain <- function(x, digits = 2) {
  if (length(x) != 1 || !is.finite(x)) return(TOFILL)
  formatC(x, format = "f", digits = digits)
}
row_tex <- function(...) paste0(paste(c(...), collapse = " & "), " \\\\")

# Number formatters.
n_fmt  <- function(x) format(round(x), big.mark = ",", trim = TRUE)
d1     <- function(x) sprintf("%.1f", x)
d2     <- function(x) sprintf("%.2f", x)
d3     <- function(x) sprintf("%.3f", x)
# digits matters: an hourly wage quoted to the dollar reads as a rounded
# guess (\$42), while the same figure to the cent (\$41.90) is a
# measurement. Weekly and annual figures are large enough that cents are
# noise, so the default stays 0 and the wage call passes 2.
dollar <- function(x, digits = 0) paste0(
  "\\$", formatC(round(x, digits), format = "f", digits = digits,
                 big.mark = ",", drop0trailing = FALSE))
# The value alone; the text supplies the word "percent".
pct    <- function(x) sprintf("%.1f", x)

# write_body() writes a fragment to TEXDIR.
.content_tag <- function(x) {
  z <- utf8ToInt(paste(x, collapse = "\n"))
  sprintf("%08x", as.integer(sum(as.numeric(z) * seq_along(z)) %% 2^31))
}

write_body <- function(rows, file, align, header = NULL, midrule = TRUE) {
  out <- c(sprintf("\\begin{tabular}{%s}", align), "\\toprule",
           if (!is.null(header)) header,
           if (!is.null(header) && midrule) "\\midrule",
           rows, "\\bottomrule", "\\end{tabular}")
  path <- file.path(TEXDIR, file)

  # A PLACEHOLDER FRAGMENT DOES NOT OVERWRITE A REAL ONE.
  .bad_rows <- grep("tofill", rows, fixed = TRUE)
  .new_bad  <- .pt_has_tofill(out)
  .all_bad  <- length(rows) > 0L && length(.bad_rows) == length(rows)
  .old_ok   <- file.exists(path) &&
    !.pt_has_tofill(readLines(path, warn = FALSE))

  if (length(.bad_rows) && !.all_bad) {
    cat(sprintf(paste0("  %d of %d body row(s) of %s carry a placeholder. The",
                       " input exists\n      and holds a non-finite value, so",
                       " check those columns rather than\n      re-running the",
                       " upstream stage. Written anyway; sync_paper() will\n",
                       "      withhold it until they are real.\n"),
                length(.bad_rows), length(rows), file))
    for (.r in utils::head(.bad_rows, 3))
      cat("        row ", .r, ": ", substr(rows[.r], 1, 92), "\n", sep = "")
    rm(.r)
  }

  if (.all_bad && .old_ok) {
    cat(sprintf(paste0("  *** NOT WRITTEN: %s would replace real values with",
                       " \\tofill.\n      EVERY row is a placeholder, so the",
                       " input was absent or unreadable\n      rather than",
                       " incomplete. The existing fragment is kept. Run the\n",
                       "      stage that supplies its inputs, then re-run",
                       " this one.\n"), file))
    return(invisible(FALSE))
  }
  # A bare underscore outside math in a fragment stops LaTeX, so it is reported
  # here.
  .chk <- gsub("\\$[^$]*\\$", "", gsub("\\\\_", "", out))
  .bad_us <- grep("_", .chk, fixed = TRUE)
  if (length(.bad_us)) {
    cat("  *** ", length(.bad_us), " line(s) of ", file, " carry a bare\n",
        "      underscore outside math. LaTeX stops at 'Missing $ inserted'.\n",
        "      Escape it in the builder, not in the fragment:\n", sep = "")
    for (.i in head(.bad_us, 4))
      cat("        ", substr(out[.i], 1, 72), "\n", sep = "")
    rm(.i)
  }
  rm(.chk, .bad_us)

  # Two header lines date the table and give a tag of its content, which the check
  # at the foot of this file compares with the paper's copy.
  writeLines(c("% Generated by paper_tables.R. Do not edit by hand.",
               paste0("% ", format(Sys.time(), "%Y-%m-%d %H:%M"),
                      "  build_tag: ", if (exists("bt") && !is.null(bt)) bt else "ABSENT",
                      "  content: ", .content_tag(out)),
               out), path)
  cat(sprintf("  wrote %s (%d rows, content %s)%s\n", path, length(rows),
              .content_tag(out),
              if (.new_bad) "  *** CONTAINS \\tofill, do not sync" else ""))
  invisible(TRUE)
}

# A register, so the run can say at the end where each input came from rather
# than leaving it in a console. Same reason the fragment audit exists.
.pt_csv_seen <- new.env(parent = emptyenv())

# The widened search, done once and kept. Only reached on a miss, where the
# answer "it is here" beats the answer "absent" every time.
.pt_find_wide <- function(name) {
  if (!exists(".wide", envir = .pt_csv_seen)) {
    .r <- if (!is.null(.pt_chr("PROJ_ROOT"))) PROJ_ROOT else getwd()
    cat("      widening the search under ", .r, " ...\n", sep = "")
    assign(".wide", list.files(.r, pattern = "[.]csv$", recursive = TRUE,
                               full.names = TRUE), envir = .pt_csv_seen)
  }
  w <- get(".wide", envir = .pt_csv_seen)
  w[basename(w) == name]
}

read_csv_if <- function(name) {
  hit <- PT_CSV_DIRS[file.exists(file.path(PT_CSV_DIRS, name))]

  if (!length(hit)) {
    cat(sprintf("  [missing] %s is in none of the %d folders above.\n",
                name, length(PT_CSV_DIRS)))
    .e <- .pt_find_wide(name)
    if (length(.e)) {
      cat("      *** IT EXISTS, OUTSIDE THE SEARCH PATH:\n")
      for (.f in .e)
        cat(sprintf("            %s   (%s)\n", .f,
                    format(file.info(.f)$mtime, "%Y-%m-%d %H:%M")))
      cat("      The writer and this reader disagree about which tree they are\n",
          "      in. Point OUTDIR at it or move the file. Do not copy it: a\n",
          "      second copy is the same problem one folder later.\n", sep = "")
    } else {
      cat("      Not anywhere under the project root either, so the stage that\n",
          "      writes it has not run in a session that wrote here.\n", sep = "")
    }
    cat("      Its cells are written as \\tofill, and write_body refuses the\n",
        "      write if a real fragment is already on disk. A fragment that\n",
        "      keeps its old timestamp after this line is that refusal, not a\n",
        "      table nobody generates.\n", sep = "")
    assign(name, NA_character_, envir = .pt_csv_seen)
    return(NULL)
  }

  # Two copies of one file are reported, not resolved silently.
  if (length(hit) > 1) {
    .tags <- vapply(file.path(hit, name), function(q) {
      z <- utf8ToInt(paste(readLines(q, warn = FALSE), collapse = "\n"))
      sprintf("%08x", as.integer(sum(as.numeric(z) * seq_along(z)) %% 2^31))
    }, character(1))
    cat(sprintf("  *** %s exists in %d folders:\n", name, length(hit)))
    for (.j in seq_along(hit))
      cat(sprintf("        %s  %s  %s\n", .tags[.j],
                  format(file.info(file.path(hit[.j], name))$mtime,
                         "%Y-%m-%d %H:%M"), hit[.j]))
    if (length(unique(.tags)) == 1L)
      cat("      Identical bytes, so this is a copy and either will do.\n")
    else
      cat("      THE CONTENTS DIFFER. Taking the first in precedence order.\n",
          "      Pin or delete the other before quoting anything from this\n",
          "      table; a timestamp says when a file was written rather than\n",
          "      whether its numbers changed.\n", sep = "")
  }

  p <- file.path(hit[1], name)
  cat(sprintf("  [read] %s  from %s  (%s)\n", name, hit[1],
              format(file.info(p)$mtime, "%Y-%m-%d %H:%M")))
  assign(name, hit[1], envir = .pt_csv_seen)
  utils::read.csv(p, stringsAsFactors = FALSE)
}

# Which folder supplied each table's numbers, and which tables had none. Called
# at the foot beside the fragment audit.
pt_csv_report <- function() {
  ks <- setdiff(ls(.pt_csv_seen), ".wide")
  if (!length(ks)) return(invisible(NULL))
  cat("\n--- csv inputs, and where each came from ---\n")
  for (k in sort(ks)) {
    v <- get(k, envir = .pt_csv_seen)
    cat(sprintf("  %-40s %s\n", k,
                if (is.na(v)) "NOT FOUND, cells are \\tofill" else v))
  }
  .n <- sum(vapply(ks, function(k) is.na(get(k, envir = .pt_csv_seen)),
                   logical(1)))
  if (.n)
    cat(sprintf("  %d of %d inputs were absent. Every fragment built from them\n",
                .n, length(ks)),
        "  is a placeholder or an older file the refusal preserved.\n", sep = "")
  invisible(!.n)
}

# =============================================================================
# THE PANEL, RESOLVED BEFORE ANYTHING NEEDS IT.
d <- tryCatch(td_frame(context = "paper_tables"), error = function(e)
  .pt_fail("td_frame() failed: ", conditionMessage(e)))
src <- "td_frame()"

bt <- attr(d, "build_tag")
cat("Source: ", src, " | build_tag ", if (is.null(bt)) "ABSENT" else bt,
    " | ", format(nrow(d), big.mark = ","), " rows\n", sep = "")

cat("\n--- appendix tables ---\n")

# =============================================================================
# TWO TABLES BUILT FROM CSV FILES. A builder returns NULL when its input is absent
# or lacks a column; the table is then not written, and the paper prints a red
# line in its place.
.pick <- function(d, ...) {
  cand <- c(...)
  hit <- intersect(cand, names(d))
  if (length(hit)) hit[1] else NA_character_
}

# --- tab_training_coverage: the training questions by wave -------------------
build_training_coverage <- function() {
  d <- read_csv_if("T0_module_coverage_by_wave.csv")
  if (is.null(d)) return(NULL)
  .w  <- .pick(d, "wave")
  .na <- .pick(d, "n_all", "n", "person_waves", "n_persons_waves", "rows_all")
  .ne <- .pick(d, "n_emp", "n_employed", "employed", "rows_emp")
  .aa <- .pick(d, "pct_asked_all", "asked_all", "pct_asked", "asked_pct_all")
  .ae <- .pick(d, "pct_asked_emp", "asked_emp", "asked_pct_emp")
  .re <- .pick(d, "rate_employer", "rate_pewt", "jttpewt", "employer_rate")
  .ro <- .pick(d, "rate_own", "rate_owntime", "rate_peot", "jttpeot", "own_rate")
  .need <- c(wave = .w, n_all = .na, n_emp = .ne, asked_all = .aa,
             asked_emp = .ae, employer = .re, own = .ro)
  if (anyNA(.need)) {
    cat("  *** tab_training_coverage is NOT written. Unmatched column(s): ",
        paste(names(.need)[is.na(.need)], collapse = ", "), "\n",
        "    the csv has: ", paste(names(d), collapse = ", "), "\n", sep = "")
    return(NULL)
  }
  d <- d[order(d[[.w]]), , drop = FALSE]
  vapply(seq_len(nrow(d)), function(i) row_tex(
    d[[.w]][i], n_fmt(d[[.na]][i]), n_fmt(d[[.ne]][i]),
    fmt_plain(d[[.aa]][i], 1), fmt_plain(d[[.ae]][i], 1),
    fmt_plain(d[[.re]][i], 3), fmt_plain(d[[.ro]][i], 3)), "")
}

# --- tab_which_side: which side moves at the birth wave ---
.WS_ROWS <- list(
  list(block = "Workplace items, as estimated throughout",
       outcome = "jttpewt_any",           label = "Paid-time training"),
  list(block = NULL, outcome = "jttpeot_any",           label = "Own-time training"),
  list(block = "All places",
       outcome = "training_paid_time",    label = "Paid-time training"),
  list(block = NULL, outcome = "training_own_time",     label = "Own-time training"),
  list(block = "Dosage",
       outcome = "total_courses_z",       label = "Courses"),
  list(block = NULL, outcome = "total_training_days_z", label = "Training days"))
.ws_num <- function(x) {
  if (length(x) != 1 || !is.finite(x)) return(TOFILL)
  r <- abs(x) * 1000 - floor(abs(x) * 1000)
  fmt(x, if (abs(r - 0.5) < 0.05) 4 else 3)
}
build_which_side <- function() {
  d <- read_csv_if("training_decomposition.csv")
  if (is.null(d)) return(NULL)
  .k  <- .pick(d, "k", "event_time")
  .ar <- .pick(d, "arm", "frame")
  .o  <- .pick(d, "outcome", "out", "series")
  .aw <- .pick(d, "mothers", "att_women", "att_w", "women")
  .sw <- .pick(d, "mothers_se", "se_women", "se_w")
  .am <- .pick(d, "fathers", "att_men", "att_m", "men")
  .sm <- .pick(d, "fathers_se", "se_men", "se_m")
  .g  <- .pick(d, "gap", "difference")
  .tw <- .pick(d, "mothers_t", "t_women")
  .tm <- .pick(d, "fathers_t", "t_men")
  .need <- c(k = .k, arm = .ar, outcome = .o, mothers = .aw, mothers_se = .sw,
             fathers = .am, fathers_se = .sm, gap = .g)
  if (anyNA(.need)) {
    cat("  *** tab_which_side is NOT written. Unmatched column(s): ",
        paste(names(.need)[is.na(.need)], collapse = ", "), "\n",
        "    the csv has: ", paste(names(d), collapse = ", "), "\n", sep = "")
    return(NULL)
  }
  d <- d[is.finite(d[[.k]]) & d[[.k]] == 0 & d[[.ar]] == "employed_only", ,
         drop = FALSE]
  .miss <- setdiff(vapply(.WS_ROWS, `[[`, "", "outcome"), d[[.o]])
  if (!nrow(d) || length(.miss)) {
    cat("  *** tab_which_side: the decomposition csv lacks employed_only, k = 0",
        " row(s) for: ", paste(.miss, collapse = ", "),
        ". It is NOT written.\n", sep = "")
    return(NULL)
  }
  .t_of <- function(r, tc, ec, sc)
    abs(if (!is.na(tc) && is.finite(r[[tc]])) r[[tc]] else r[[ec]] / r[[sc]])
  out <- character(0)
  for (i in seq_along(.WS_ROWS)) {
    s <- .WS_ROWS[[i]]
    if (!is.null(s$block)) out <- c(out, if (i > 1) "\\addlinespace",
      sprintf("\\multicolumn{6}{l}{\\emph{%s}} \\\\", s$block))
    r <- d[d[[.o]] == s$outcome, , drop = FALSE][1, ]
    out <- c(out, row_tex(paste0("\\quad ", s$label),
      .ws_num(r[[.aw]]), fmt_plain(.t_of(r, .tw, .aw, .sw), 2),
      .ws_num(r[[.am]]), fmt_plain(.t_of(r, .tm, .am, .sm), 2),
      .ws_num(r[[.g]])))
  }
  out
}

.body <- build_training_coverage()
if (!is.null(.body))
  write_body(.body, "tab_training_coverage.tex", align = "rrrrrrr", header = c(
    " & \\multicolumn{2}{c}{Person-waves} & \\multicolumn{2}{c}{Asked (\\%)} &",
    " \\multicolumn{2}{c}{Incidence} \\\\",
    "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\\cmidrule(lr){6-7}",
    "Wave & All & Employed & All & Employed & Paid time & Own time \\\\"))
.body <- build_which_side()
if (!is.null(.body))
  write_body(.body, "tab_which_side.tex", align = "lrrrrr", header = c(
    " & \\multicolumn{2}{c}{Mothers} & \\multicolumn{2}{c}{Fathers} & \\\\",
    "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}",
    "Outcome & Estimate & $|t|$ & Estimate & $|t|$ & Difference \\\\"))
rm(.body)

# =============================================================================
# THE RAW TRAINING RATE BY EVENT TIME (tab_t2_profile)
fmt_signed <- function(x, digits = 3) {
  if (length(x) != 1 || !is.finite(x)) return(TOFILL)
  s <- formatC(abs(x), format = "f", digits = digits)
  if (x < 0) paste0("$-$", s) else paste0(" ", s)
}

t2p <- read_csv_if("T2_profile_by_event_time.csv")

build_t2_profile <- function(d) {
  if (is.null(d)) {
    return(vapply(-8:8, function(k)
      row_tex(if (k >= 0) sprintf("$+%d$", k) else sprintf("$%d$", k),
              TOFILL, TOFILL, TOFILL, TOFILL, TOFILL, TOFILL), character(1)))
  }
  # 03a writes gap and d_gap, so they are read and not recomputed here.
  need <- c("k", "n_0", "n_1", "rate_0", "rate_1", "gap", "d_gap")
  if (!all(need %in% names(d))) {
    cat("  [missing] T2_profile_by_event_time.csv lacks",
        paste(setdiff(need, names(d)), collapse = ", "),
        "- writing \\tofill.\n")
    return(build_t2_profile(NULL))
  }
  d <- d[order(d$k), ]
  vapply(seq_len(nrow(d)), function(i) {
    r <- d[i, ]
    row_tex(if (r$k >= 0) sprintf("$+%d$", r$k) else sprintf("$%d$", r$k),
            format(r$n_0, big.mark = ","), fmt_plain(r$rate_0, 3),
            format(r$n_1, big.mark = ","), fmt_plain(r$rate_1, 3),
            fmt_signed(r$gap, 3),
            # The first row's d_gap is NA because lag() has nothing to
            # subtract from, not because a stage failed. UNDEF, not TOFILL.
            if (i == 1L) UNDEF else fmt_signed(r$d_gap, 3))
  }, character(1))
}
write_body(build_t2_profile(t2p), "tab_t2_profile.tex", align = "rrrrrrr",
           # write_body emits a COMPLETE tabular, so the header belongs here
           # rather than in the float.
           header = paste("$k$ & $n$ men & Rate, men & $n$ women &",
                          "Rate, women & Gap & $\\Delta$ gap \\\\"))

# =============================================================================
# THE WAGE GAP AROUND FIRST BIRTH (wagepath_table, the wage path of Online
# Appendix G)
if (!exists("WAGE_K_LO"))  WAGE_K_LO  <- -8L
if (!exists("WAGE_K_HI"))  WAGE_K_HI  <-  10L
if (!exists("WAGE_K_REF")) WAGE_K_REF <-  -1L
cat("  wage window: k = ", WAGE_K_LO, " to ", WAGE_K_HI, ", reference ", WAGE_K_REF,
    if (!exists("WAGE_K_HI")) "   (no contract; this file's own)"
    else "   (from the contract)", "\n", sep = "")

.wp_src <- local({
  # Where to look for the wage-path results, in order.
  .res <- if (exists("DIR_RESULTS")) DIR_RESULTS else
    if (exists("PROJ_ROOT")) file.path(PROJ_ROOT, "output", "results") else
      file.path(dirname(OUTDIR), "results")
  cand <- unique(c(if (exists("WAGEPATH_RDS")) WAGEPATH_RDS,
                   file.path(.res, "cs_event_study_results.rds"),
                   file.path(OUTDIR, "cs_event_study_results.rds"),
                   file.path(project_dir, "cs_event_study_results.rds"),
                   file.path(getwd(), "cs_event_study_results.rds"),
                   file.path(dirname(getwd()), "cs_event_study_results.rds")))
  hit <- cand[file.exists(cand)]
  if (length(hit)) hit[1] else NA_character_
})

if (is.na(.wp_src)) {
  cat("  [missing] cs_event_study_results.rds. wagepath_table.tex is NOT\n",
      "            rewritten; the copy on disk is left as it is. Run\n",
      "            CS_event_study.R and re-run this.\n", sep = "")
} else {
  .r <- readRDS(.wp_src)
  .key <- "gap ln_hourly_wage_real"
  if (!.key %in% names(.r)) {
    cat("  [missing] '", .key, "' in ", basename(.wp_src),
        ". wagepath_table.tex not rewritten.\n", sep = "")
  } else {
    g <- .r[[.key]]
    # The results must reach the first year of the window, or the table loses rows.
    .have <- range(.r[[.key]]$event_time)
    if (.have[1] > WAGE_K_LO)
      cat("  *** wage path starts at k = ", .have[1], ", not ", WAGE_K_LO,
          ". The figures draw from ", WAGE_K_LO, ", so the table will be short",
          " by ", .have[1] - WAGE_K_LO, " horizon(s). Re-run CS_event_study.R",
          " with a wider lead window.\n", sep = "")
    g <- g[g$event_time >= WAGE_K_LO & g$event_time <= WAGE_K_HI &
             g$event_time != WAGE_K_REF, ]
    g <- g[order(g$event_time), ]
    cat(sprintf("  wage path: %d horizons, k = %+d to %+d\n",
                nrow(g), min(g$event_time), max(g$event_time)))
    .body <- sprintf("$%d$ & %s & (%.4f) \\\\", g$event_time,
                     vapply(g$gap, fmt, character(1)), g$se)
    # The wage path is a WHOLE FLOAT, not a fragment: the manuscript has no
    # table environment for it.
    .wp_frag <- c(
      "\\begin{table}[htbp]", "\\centering",
      "\\caption{The Wage Gap Around First Birth}", "\\label{tab:wagepath}",
      "\\begin{threeparttable}", "\\small", "\\begin{tabular}{lcc}", "\\toprule",
      "Years from first birth & Women $-$ men & (SE) \\\\", "\\midrule",
      .body, "\\bottomrule", "\\end{tabular}",
      "\\begin{tablenotes}[flushleft]", "\\small",
      paste("\\item \\textit{Notes}: Sun--Abraham event-study estimates of the",
            "log hourly wage gap between mothers and fathers, HILDA Waves",
            "12--24, wage sample. Standard errors combine the event studies",
            "for women and for men, which are fitted on different people. Year",
            sprintf("$%d$ is the omitted reference.", WAGE_K_REF)),
      "\\end{tablenotes}", "\\end{threeparttable}", "\\end{table}")
    writeLines(c(
      "% Generated by paper_tables.R. Do not edit by hand.",
      paste0("% ", format(Sys.time(), "%Y-%m-%d %H:%M"), "  content: ",
             .content_tag(.wp_frag), "  build_tag: ",
             if (exists("bt") && !is.null(bt)) bt else "ABSENT",
             "  source: cs_event_study_results.rds"),
      .wp_frag),
      file.path(TEXDIR, "wagepath_table.tex"))
    cat("  wrote ", file.path(TEXDIR, "wagepath_table.tex"), "\n", sep = "")
    
    for (.k in c(-8, 6, 10)) {
      .v <- g$gap[g$event_time == .k]
      .s <- g$se[g$event_time == .k]
      if (length(.v))
        cat(sprintf("  wage path: k = %+d is %+.4f (SE %.4f)\n", .k, .v, .s))
    }
    rm(g, .body, .k, .v, .s, .have)
  }
  rm(.r, .key)
}
rm(.wp_src)



# =============================================================================
# THE DATA SECTION'S NUMBERS: macros written to data_section_numbers.tex.
# =============================================================================

OUT <- file.path(TEXDIR, "data_section_numbers.tex")

# event_col(), in 00compat.R, names the column of the birth item.
if (!exists("event_col", mode = "function") && file.exists("00compat.R")) {
  source("00compat.R")
  cat("00compat.R sourced for event_col().\n")
}

# --- helpers ----------------------------------------------------------
# Macro names must be letters only: TeX has no digits in control sequences,
# so a name like \Nw24 fails at compile time with a message that does not
# name the macro.
defs <- new.env(parent = emptyenv())
put <- function(name, value, note = "") {
  if (grepl("[^A-Za-z]", name)) stop("macro name must be letters only: ", name)
  assign(name, list(v = value, note = note), envir = defs)
  cat(sprintf("  %-26s %-16s %s\n", paste0("\\", name), value, note))
}
# The number formatters are defined with the other formatting helpers near
# the top of this file, above the first builder that uses one.

has <- function(...) all(c(...) %in% names(d))

# Hours of training where positive: the median and the 99th percentile.
if (has("total_training_hours_z")) {
  .h <- d$total_training_hours_z
  .h <- .h[is.finite(.h) & .h > 0]
  if (length(.h)) {
    .q <- stats::quantile(.h, c(0.5, 0.99), names = FALSE)
    put("HoursMedian", n_fmt(.q[1]), "training hours, median where positive")
    put("HoursPNinetyNine", n_fmt(.q[2]), "training hours, 99th percentile where positive")
    rm(.q)
  }
  rm(.h)
}

cat("\n--- counts ---\n")
put("PanelRows",    n_fmt(nrow(d)))
put("PanelPersons", n_fmt(n_distinct(d$person_id)))
if ("in_wage_sample" %in% names(d)) {
  w <- filter(d, in_wage_sample == 1)
  put("WageRows",    n_fmt(nrow(w)))
  put("WagePersons", n_fmt(n_distinct(w$person_id)))
}

# =============================================================================
# Counts that the data section quotes, written as macros.
.pick_col <- function(...) {
  .c <- c(...)
  .h <- .c[.c %in% names(d)]
  if (length(.h)) .h[1] else NA_character_
}

# --- left-censored: already a parent when first observed ------------------
# Event time is undefined for them, so the roster excludes them.
.epc <- .pick_col("ever_parent")
if (!is.na(.epc) && has("person_id", "wave")) {
  # Renamed rather than referenced through .data[[ ]] so the summarise below
  # needs no tidy evaluation, and ordered first so ep[1] is the first
  # OBSERVED wave rather than the first row the frame happens to hold.
  .cen <- data.frame(person_id = d$person_id, wave = d$wave,
                     ep = suppressWarnings(as.numeric(d[[.epc]])),
                     stringsAsFactors = FALSE)
  .n_ep_na <- sum(is.na(.cen$ep))
  .cen <- .cen[!is.na(.cen$ep), , drop = FALSE]
  .cen <- .cen[order(.cen$person_id, .cen$wave), , drop = FALSE]
  .per <- .cen %>% group_by(person_id) %>%
    summarise(first_ep = ep[1], ever_ep = max(ep), .groups = "drop")

  .lc <- sum(.per$first_ep == 1)
  .tr <- sum(.per$first_ep == 0 & .per$ever_ep == 1)
  .nt <- sum(.per$first_ep == 0 & .per$ever_ep == 0)

  put("RosterPersons", n_fmt(.tr + .nt),
      "individuals with a defined event time")

  # The shares by sex, on the same split.
  if ("female" %in% names(d)) {
    .sx <- d %>% dplyr::group_by(person_id) %>%
      dplyr::summarise(female = suppressWarnings(max(female, na.rm = TRUE)),
                       .groups = "drop") %>%
      dplyr::filter(is.finite(female))
    .pers <- dplyr::inner_join(.per, .sx, by = "person_id")
    put("LeftCensoredShareMen", d1(100 * mean(.pers$first_ep[.pers$female == 0] == 1)),
        "per cent of men already fathers when first observed")
    put("LeftCensoredShareWomen", d1(100 * mean(.pers$first_ep[.pers$female == 1] == 1)),
        "per cent of women already mothers when first observed")
    rm(.sx, .pers)
  }

  # THE ROSTER'S PERSON-WAVES AND ITS EMPLOYED SUBSET.
  .ros_id <- .per$person_id[.per$first_ep == 0]
  .ros_rows <- sum(d$person_id %in% .ros_id)
  put("RosterRows", n_fmt(.ros_rows), "person-waves on the event-study roster")
  .empc <- .pick_col("employed")
  if (!is.na(.empc)) {
    .e <- suppressWarnings(as.numeric(d[[.empc]]))
    .ros_emp <- sum(d$person_id %in% .ros_id & !is.na(.e) & .e == 1)
    put("RosterEmployed", n_fmt(.ros_emp),
        "of those person-waves, the employed ones")
    cat("    roster rows ", n_fmt(.ros_rows), ", employed ",
        n_fmt(.ros_emp), " (", sprintf("%.1f", 100 * .ros_emp / .ros_rows),
        "%)\n", sep = "")
    rm(.e, .ros_emp)
  } else {
    cat("    no `employed` column, so \\RosterEmployed stays \\tofill.\n")
  }
  rm(.ros_id, .ros_rows, .empc)

  cat("  left-censored ", n_fmt(.lc), " + roster ", n_fmt(.tr + .nt),
      " = ", n_fmt(nrow(.per)), " persons",
      if (identical(nrow(.per), n_distinct(d$person_id))) " (the whole frame)"
      else paste0(" of ", n_fmt(n_distinct(d$person_id)), " on the frame"),
      "\n", sep = "")
  cat("    roster splits ", n_fmt(.tr), " transitioners + ", n_fmt(.nt),
      " never-treated. 03a's event sample is the cross-check.\n", sep = "")

  # A person with ever_parent missing in every wave is in neither group.
  if (.n_ep_na)
    cat("    ", n_fmt(.n_ep_na), " person-wave(s) carry `", .epc,
        "` as NA and are dropped before the split; ",
        n_fmt(n_distinct(d$person_id) - nrow(.per)),
        " person(s) fall out entirely.\n", sep = "")

  rm(.cen, .per, .lc, .tr, .nt, .n_ep_na)
} else {
  cat("  the roster's counts need `ever_parent`, `person_id` and `wave`;\n",
      "  missing ",
      paste(setdiff(c("ever_parent", "person_id", "wave"), names(d)),
            collapse = ", "), ".\n", sep = "")
}
rm(.epc)

# --- the gate item's unasked person-waves ---------------------------------
# The zero that is imputation rather than measurement.
.askc <- .pick_col("training_module_asked", "aim_battery_asked",
                   "noncash_module_asked")
.trc  <- .pick_col("jttpewt_any", "training_paid_time")
if (!is.na(.askc) && has("employed")) {
  .ask <- suppressWarnings(as.numeric(d[[.askc]]))
  .emp <- suppressWarnings(as.numeric(d$employed))
  .na_n <- sum(is.na(.ask))

  .never    <- !is.na(.ask) & .ask == 0
  .ne_never <- sum(.never & !is.na(.emp) & .emp == 0)
  .em_never <- sum(.never & !is.na(.emp) & .emp == 1)
  .ne_asked <- !is.na(.ask) & .ask == 1 & !is.na(.emp) & .emp == 0

  put("NeverAsked", n_fmt(.ne_never),
      "non-employed person-waves never asked the gate item")
  cat("  from `", .askc, "`: not asked ", n_fmt(sum(.never)),
      " of which ", n_fmt(.ne_never), " non-employed and ", n_fmt(.em_never),
      " employed; asked non-employed ", n_fmt(sum(.ne_asked)), "\n", sep = "")

  if (!is.na(.trc) && any(.ne_asked)) {
    .rate <- mean(suppressWarnings(as.numeric(d[[.trc]]))[.ne_asked],
                  na.rm = TRUE)
    put("AskedNonEmpRate", sprintf("%.1f", 100 * .rate),
        "training rate among non-employed person-waves that WERE asked, %")
    cat("    rate ", sprintf("%.4f", .rate), " on ", n_fmt(sum(.ne_asked)),
        " asked non-employed\n", sep = "")
  } else {
    cat("    the rate is not written: ",
        if (is.na(.trc)) "no jttpewt_any or training_paid_time column"
        else "no asked non-employed person-waves", ".\n", sep = "")
  }

  # A flag built as as.integer(!is.na(raw)) should carry no NA at all, so any
  # NA here means the column is not the pure gate the loader describes and
  # the total is not the paper's quantity.
  if (.na_n)
    cat("    *** ", n_fmt(.na_n), " NA in a flag the loader builds as\n",
        "    as.integer(!is.na(raw)), which should produce none. Read the\n",
        "    column before quoting the total.\n", sep = "")
  .other <- length(.ask) - .na_n - sum(.never) -
    sum(!is.na(.ask) & .ask == 1)
  if (.other)
    cat("    *** ", n_fmt(.other), " value(s) are neither 0 nor 1, so this\n",
        "    is not the indicator it is being read as.\n", sep = "")
  if (!identical(.askc, "training_module_asked"))
    cat("    *** fallback column. training_module_asked was absent, and `",
        .askc, "` gates a different battery.\n", sep = "")
  rm(.ask, .emp, .na_n, .never, .ne_never, .em_never, .ne_asked, .other)
  if (exists(".rate")) rm(.rate)
} else {
  cat("  NeverAsked: needs an asked flag and `employed`; missing ",
      paste(c(if (is.na(.askc))
        "training_module_asked / aim_battery_asked / noncash_module_asked",
        if (!has("employed")) "employed"), collapse = ", "),
      ".\n", sep = "")
}
rm(.askc, .trc)

# --- the Sun-Abraham post-period ATT on the training item -----------------
.sa <- read_csv_if("cs_post_period_att.csv")
if (!is.null(.sa) && all(c("sex", "outcome", "att", "se") %in% names(.sa))) {
  # jttpewt_emp is the paper's main outcome, training among the employed.
  # jttpewt_any is the same item on every person-wave, where a person who is out
  # of work and was not asked counts as not trained.
  .sar <- .sa[.sa$sex == "gap" & .sa$outcome == "jttpewt_emp", ]
  .sau <- .sa[.sa$sex == "gap" & .sa$outcome == "jttpewt_any", ]
  if (nrow(.sar) == 1L) {
    put("SATrainingPostATT", fmt(.sar$att[1], digits = 4),
        "Sun-Abraham ATT over k >= 0, women minus men, employed only")
    put("SATrainingPostSE", fmt_plain(.sar$se[1], digits = 4),
        "its standard error, common weights, the two groups' variances added")
    # The same average under the other weights (Online Appendix E.3).
    .cw <- function(s) {
      r <- .sa[.sa$sex == s & .sa$outcome == "jttpewt_emp", , drop = FALSE]
      if (nrow(r)) r$att[1] else NA_real_
    }
    if (is.finite(.cw("gap_separate"))) {
      put("SAWeightSep", fmt(.cw("gap_separate"), digits = 4),
          "the main estimate with each sex on its own weights")
      put("SAWeightAvg", fmt(.cw("gap_average"), digits = 4),
          "the main estimate on the average of the two groups' weights")
      put("SAWeightMin", fmt(.cw("gap_minimum"), digits = 4),
          "the main estimate on the smaller of the two cell counts")
    } else {
      cat("  cs_post_period_att.csv has no gap_separate row, so the common-weight\n",
          "  macros stay \\tofill. Run CS_event_study.R.\n", sep = "")
    }
    rm(.cw)
    
    .pt_registered <- function(key) {
      .d  <- if (exists("PN_DIR")) PN_DIR else
        file.path(if (exists("PROJ_ROOT")) PROJ_ROOT else getwd(), "output", "numbers")
      .fs <- list.files(.d, pattern = "\\.csv$", full.names = TRUE)
      .fs <- .fs[order(basename(.fs) != "MASTER_training_y__ledger.csv")]
      for (.f in .fs) {
        .x <- tryCatch(utils::read.csv(.f, stringsAsFactors = FALSE), error = function(e) NULL)
        if (is.data.frame(.x) && all(c("key", "value") %in% names(.x)) && key %in% .x$key)
          return(suppressWarnings(as.numeric(.x$value[match(key, .x$key)])))
      }
      NA_real_
    }
    .att <- .sar$att[1]
    .bf <- .pt_registered("ledger.base_f")
    if (!is.finite(.bf)) {
      .t0 <- read_csv_if("T0_pre_birth_base_rates.csv")
      if (!is.null(.t0) && all(c("female", "base_pewt") %in% names(.t0)))
        .bf <- .t0$base_pewt[.t0$female == 1][1]
      rm(.t0)
    }
    if (is.finite(.att) && .att < 0) {
      put("SATrainingPostPP", fmt_plain(100 * abs(.att), 1),
          "its magnitude in percentage points")
      if (is.finite(.bf) && .bf > 0) {
        put("SATrainingPostPct", fmt_plain(100 * abs(.att) / .bf, 0),
            sprintf("its magnitude as a percent of women's pre-birth base, %.4f", .bf))
      } else {
        cat("  women's pre-birth base not found (ledger.base_f, T0_pre_birth_base_rates.csv),\n",
            "  so SATrainingPostPct stays \\tofill.\n", sep = "")
      }
    } else {
      cat("  *** the Sun-Abraham average is not negative, so the text's \"falls\" would be\n",
          "      wrong. SATrainingPostPP and SATrainingPostPct stay \\tofill.\n", sep = "")
    }
    rm(.pt_registered, .att, .bf)

    cat("  Sun-Abraham post-period ATT, employed only: ",
        fmt(.sar$att[1], digits = 4), " (SE ",
        fmt_plain(.sar$se[1], digits = 4),
        ")\n", sep = "")
    if (nrow(.sau) == 1L) {
      put("SATrainingPostATTUncond", fmt(.sau$att[1], digits = 4),
          "the same on every person-wave")
      put("SATrainingPostSEUncond", fmt_plain(.sau$se[1], digits = 4),
          "its standard error, common weights, the two groups' variances added")
      cat("  on every person-wave: ", fmt(.sau$att[1], digits = 4), "\n", sep = "")
    }
  } else {
    cat("  cs_post_period_att.csv holds no gap row for jttpewt_emp, so the\n",
        "  main macros stay \\tofill. Run CS_event_study.R.\n", sep = "")
  }
  rm(.sar)
  if (exists(".sau")) rm(.sau)
} else {
  cat("  cs_post_period_att.csv not found, so the main macros stay\n",
      "  \\tofill. Run CS_event_study.R.\n", sep = "")
}
rm(.sa)

# =============================================================================
# --- Numbers from 06_inference.R (inference_summary.csv) ---
.rv <- read_csv_if("inference_summary.csv")
.RV_FMT <- list(
  SATrainingPostN     = function(x) if (is.finite(x)) n_fmt(x) else TOFILL,  # Table 3, n
  DiDSECouple         = function(x) fmt_plain(x, 4),    # beside \pn{ledger.T1_attached.se.d4}
  DddSECouple         = function(x) fmt_plain(x, 4),    # beside \pn{ledger.T3_ddd.se.d4}
  SASECouple          = function(x) fmt_plain(x, 4),    # beside \SATrainingPostSE
  SAArmCorr           = function(x) fmt(x, 3),
  WageWindowSECouple  = function(x) fmt_plain(x, 4),    # beside \pn{wptest...se}
  SADddATT            = function(x) fmt(x, 4),
  SADddSE             = function(x) fmt_plain(x, 4),
  SADddPreP           = function(x) if (is.finite(x) && x < 0.001) "<0.001" else fmt_plain(x, 3),
  StayLeavePropDiff   = function(x) fmt(x, 3),
  StayLeavePropDiffSE = function(x) fmt_plain(x, 3))
# Why a row cannot be printed, or "" if it can. 06 writes the times in UTC.
.rv_why <- function(r) {
  if (!identical(r$status, "ok")) return(sprintf("status \"%s\"", r$status))
  .bt <- if (exists("bt") && !is.null(bt)) as.character(bt) else NA_character_
  if (!is.na(.bt) && !identical(as.character(r$build_tag), .bt))
    return(sprintf("checked on build %s, and this frame is build %s", r$build_tag, .bt))
  .ck <- as.POSIXct(as.character(r$checked), format = "%Y-%m-%d %H:%M:%OS", tz = "UTC")
  if (is.na(.ck)) return("no time of checking")
  if (is.na(r$files)) return("no record of the files it was checked against")
  .f <- strsplit(as.character(r$files), "|", fixed = TRUE)[[1]]
  .f <- .f[nzchar(.f) & !startsWith(.f, "MISSING:")]
  if (!length(.f)) return("no record of the files it was checked against")
  .gone <- .f[!file.exists(.f)]
  if (length(.gone))
    return(sprintf("%s is no longer where 06 read it", paste(basename(.gone), collapse = " and ")))
  .new <- .f[file.mtime(.f) > .ck]
  if (length(.new))
    return(sprintf("checked %s UTC, before %s last changed", substr(r$checked, 1, 19),
                   paste(basename(.new), collapse = " and ")))
  ""
}
if (!is.null(.rv) && all(c("macro", "value", "status", "block", "checked", "build_tag",
                           "files") %in% names(.rv))) {
  .rv_stale <- FALSE
  for (.m in names(.RV_FMT)) {
    .r <- .rv[!is.na(.rv$macro) & .rv$macro == .m, , drop = FALSE]
    .w <- if (nrow(.r) != 1L)
      sprintf("%d row(s) in inference_summary.csv", nrow(.r)) else .rv_why(.r)
    if (nzchar(.w)) {
      cat("  ", .m, ": ", .w, ", so it stays \\tofill\n", sep = "")
      if (nrow(.r) == 1L && (isTRUE(.r$status %in% "ok") || isTRUE(startsWith(.r$status, "stale"))))
        .rv_stale <- TRUE
    } else {
      put(.m, .RV_FMT[[.m]](suppressWarnings(as.numeric(.r$value))), .r$basis)
    }
  }
  if (.rv_stale)
    cat("  *** Rerun 06_inference.R with REV_BOOT_B=0, which reruns every block\n",
        "      but the bootstrap and checks the bootstrap rows again. If those then say\n",
        "      \"stale (inputs changed)\", rerun it with REV_BLOCKS=BOOT as well.\n", sep = "")
  .p <- suppressWarnings(as.numeric(.rv$value[.rv$macro %in% "SADddPreP"]))
  if (length(.p) == 1L && is.finite(.p) && .p < 0.001)
    cat("  *** SADddPreP is below 0.001: the text must write $p < 0.001$, not $p = $.\n")
  rm(.rv_stale, .p)
  if (exists(".m")) rm(.m)
  if (exists(".r")) rm(.r)
  if (exists(".w")) rm(.w)
} else if (!is.null(.rv)) {
  cat("  inference_summary.csv has an older layout, so the couple-robust\n",
      "  macros stay \\tofill. Rerun 06_inference.R.\n", sep = "")
} else {
  cat("  inference_summary.csv not found, so the couple-robust macros\n",
      "  stay \\tofill. Run 06_inference.R.\n", sep = "")
}
rm(.rv, .RV_FMT, .rv_why)


# =============================================================================
# THE MEDIAN HOURLY WAGE IN WAVE 24
# The last wave, because published Australian wages, against which a reader can
# check it, are by year.
cat("\n--- the median wage in wave 24 ---\n")
w24 <- filter(d, wave == max(wave, na.rm = TRUE))
.med <- function(v) if (v %in% names(w24))
  stats::median(w24[[v]][is.finite(w24[[v]]) & w24[[v]] > 0], na.rm = TRUE) else NA_real_
mw <- .med(if ("hourly_wage_clean" %in% names(w24)) "hourly_wage_clean" else "hourly_wage")
if (is.finite(mw)) put("MedWageWTwentyFour", dollar(mw, 2), "median real hourly wage")

# =============================================================================
# THE BIRTH WAVE AGAINST THE BIRTH REPORTED (Section 2.2)
# =============================================================================
cat("\n--- the birth wave against the reported birth ---\n")
# The share of first births for which HILDA's life-event item reports a birth in
# the same wave.
if (has("ever_parent", "person_id", "wave")) {
  tr <- d %>% arrange(person_id, wave) %>% group_by(person_id) %>%
    summarise(female = dplyr::first(female),
              bw = { dd <- diff(ever_parent)
              i <- which(!is.na(dd) & dd > 0)
              if (length(i)) wave[i[1] + 1] else NA_real_ },
              .groups = "drop") %>% filter(!is.na(bw))
  cat(sprintf("\n  First births observed: %s to women, %s to men.\n",
              n_fmt(sum(tr$female == 1, na.rm = TRUE)),
              n_fmt(sum(tr$female == 0, na.rm = TRUE))))
  # event_col() keeps the birth item apart from the pregnancy item, which is
  # reported a wave earlier.
  bcol <- tryCatch(
    if (exists("event_col", mode = "function"))
      event_col("had_birth_this_wave", site = "paper_tables.R", want = "birth") else NA_character_,
    error = function(e) NA_character_)
  if (!is.na(bcol) && bcol %in% names(d)) {
    ev <- d %>% select(person_id, wave, b = dplyr::all_of(bcol)) %>%
      filter(!is.na(b), b == 1)
    put("ValidSameWave",
        pct(100 * mean(paste(tr$person_id, tr$bw) %in% paste(ev$person_id, ev$wave))),
        "first births reported in the same wave, percent")
  } else cat("  no birth item on this panel, so ValidSameWave is not written\n")
}

# =============================================================================
# WHO CONTRIBUTED TO THE COST OF TRAINING (Online Appendix C.2)
# =============================================================================
cat("\n--- contributions to the cost of training ---\n")

# 03b writes the share for childless men, fathers, never-mothers and mothers. The
# share for each sex is their average, weighted by person-waves.
.fcz <- read_csv_if("T3c_fee_level_by_group.csv")
if (!is.null(.fcz) && all(c("grp4", "n", "pct_contributed") %in% names(.fcz))) {
  .fcz_share <- function(g) {
    r <- .fcz[.fcz$grp4 %in% g, , drop = FALSE]
    if (nrow(r) != length(g) || sum(r$n) == 0) return(NA_real_)
    sum(r$n * r$pct_contributed) / sum(r$n)
  }
  .fcz_men <- .fcz_share(c("childless_men", "fathers"))
  .fcz_wom <- .fcz_share(c("never_mothers", "mothers"))
  print(.fcz, row.names = FALSE)
  if (is.finite(.fcz_men))
    put("FeeContribMen", d1(.fcz_men), "percent of employed trainees who contributed, men")
  if (is.finite(.fcz_wom))
    put("FeeContribWomen", d1(.fcz_wom), "the same, women")
  if (!all(is.finite(c(.fcz_men, .fcz_wom))))
    cat("  *** a group is missing from T3c_fee_level_by_group.csv, so at least\n",
        "      one pooled share is not written.\n", sep = "")
  rm(.fcz_share, .fcz_men, .fcz_wom)
} else {
  cat("  T3c_fee_level_by_group.csv is missing or lacks grp4, n and\n",
      "  pct_contributed: the fee-share macros are not written.\n", sep = "")
}
rm(.fcz)

# =============================================================================
# AGES 30 TO 49, from robust_30_49.R (Online Appendix E.6)
# =============================================================================
cat("\n--- the conventional 30-49 window ---\n")
.AGW_ARMS <- c(sa   = "Paid-time training, Sun--Abraham average",
              att  = "Paid-time training, employed or on leave",
              emp  = "Paid-time training, employed only",
              own  = "Own-time training, employed only",
              ddd  = "Triple difference, paid-time less own-time",
              wage = "Wage gap, years 5--10 less years 0--4")
.agw <- read_csv_if("robust_30_49.csv")
.agw_ok <- FALSE
if (!is.null(.agw) && all(c("window", "arm", "source", "estimate", "se", "mde",
                           "p", "n", "published_estimate", "published_se",
                           "reproduces") %in% names(.agw))) {
  .agw_f <- .agw[.agw$window == "20-55" & .agw$source != "count", , drop = FALSE]
  .agw_w <- .agw[.agw$window == "30-49" & .agw$source != "count", , drop = FALSE]
  if (!nrow(.agw_f) || !all(.agw_f$reproduces %in% TRUE)) {
    cat("  *** robust_30_49.csv: the full-window fits did not all reproduce the\n",
        "      published values (", paste(.agw_f$arm[!.agw_f$reproduces %in% TRUE],
                                          collapse = ", "),
        "), so the 30-49 macros\n      are not written. See the ",
        "script's log.\n", sep = "")
  } else if (!all(names(.AGW_ARMS) %in% .agw_w$arm)) {
    cat("  *** robust_30_49.csv lacks the 30-49 row(s) for: ",
        paste(setdiff(names(.AGW_ARMS), .agw_w$arm), collapse = ", "),
        ". Macros not written.\n", sep = "")
  } else .agw_ok <- TRUE
} else if (!is.null(.agw)) {
  cat("  *** robust_30_49.csv lacks the columns this block reads; run the\n",
      "      current robust_30_49.R. Macros not written.\n", sep = "")
}

if (.agw_ok) {
  .agw_get <- function(a, col) .agw_w[.agw_w$arm == a, col][1]
  for (.a in c("sa", "att")) {
    .nm <- switch(.a, sa = "SA", att = "Att")
    .dg <- if (.a == "sa") 4 else 3
    put(paste0("AgeWindow", .nm), fmt(.agw_get(.a, "estimate"), .dg),
        paste("30-49 window,", .AGW_ARMS[[.a]]))
    put(paste0("AgeWindow", .nm, "SE"), fmt_plain(.agw_get(.a, "se"), .dg),
        "its standard error")
  }
  .agw_cnt <- function(win, arm) {
    v <- .agw$estimate[.agw$window == win & .agw$arm == arm]
    if (length(v)) n_fmt(v[1]) else TOFILL
  }
  put("AgeWindowMothers", .agw_cnt("30-49", "mothers_both"),
      "mothers with employed waves on both sides of the birth, 30-49")
  put("AgeWindowFathers", .agw_cnt("30-49", "fathers_both"),
      "fathers with employed waves on both sides of the birth, 30-49")
  put("AgeWindowFullMothers", .agw_cnt("20-55", "mothers_both"),
      "the same, 20-55")
  put("AgeWindowFullFathers", .agw_cnt("20-55", "fathers_both"),
      "the same, 20-55")
  rm(.agw_get, .a, .nm, .dg, .agw_cnt)
}
rm(.agw, .agw_ok, .AGW_ARMS)

# =============================================================================
# Each group's joint test of the Sun-Abraham leads (\SAMothersPreP,
# \SAFathersPreP).
# =============================================================================
.alp <- read_csv_if("05_mechanisms__R1_recovery_test.csv")
.alp_get <- function(s) {
  if (is.null(.alp) || !all(c("key", "value") %in% names(.alp))) return(NA_real_)
  v <- .alp$value[.alp$key == paste0("R1rec.all.E2.2pp4.5pp8.leads_p_", s)]
  if (length(v)) suppressWarnings(as.numeric(v[1])) else NA_real_
}
for (.s in c("women", "men")) {
  .nm <- if (.s == "women") "SAMothersPreP" else "SAFathersPreP"
  .v  <- .alp_get(.s)
  if (!is.finite(.v)) {
    cat("  *** \\", .nm, " not written: 05_mechanisms__R1_recovery_test.csv lacks\n",
        "      R1rec.all.E2.2pp4.5pp8.leads_p_", .s, ". Rerun 05 with RR_BLOCKS = R1,R16.\n", sep = "")
    next
  }
  put(.nm, if (.v < 0.001) "<0.001" else fmt_plain(.v, 3),
      paste0(if (.s == "women") "mothers' leads against never-mothers" else
               "fathers' leads against childless men", ", joint p, k = -8 to -2 (05 R1, all, E2)"))
}
rm(.alp, .alp_get, .s, .nm, .v)
if (exists(".agw_f")) rm(.agw_f)
if (exists(".agw_w")) rm(.agw_w)
# =============================================================================
# WRITE data_section_numbers.tex
# =============================================================================
nm <- sort(ls(defs))
con <- file(OUT, "w")
writeLines(c(
  "% Generated by paper_tables.R. Do not edit by hand.",
  paste0("% ", format(Sys.time(), "%Y-%m-%d %H:%M"), "  source: ", src,
         "  build_tag: ", if (is.null(bt)) "ABSENT" else bt),
  "%",
  "% Every value here is recomputed from the panel. If a number in the",
  "% paper disagrees with one of these, the paper is stale, not this file.",
  ""), con)
for (n in nm) {
  x <- get(n, envir = defs)
  writeLines(sprintf("\\newcommand{\\%s}{%s}%s", n, x$v,
                     if (nzchar(x$note)) paste0("  % ", x$note) else ""), con)
}

# Every macro that the manuscript uses must be defined, or LaTeX stops. One that
# this run did not write is defined as \tofill, which prints a red rule.
.man <- get0("MANUSCRIPT", ifnotfound = NA_character_)
if (is.na(.man)) .man <- get0("PT_MANUSCRIPT", ifnotfound = NA_character_)
if (is.na(.man)) {
  .c <- list.files(if (exists("PROJ_ROOT")) PROJ_ROOT else dirname(dirname(OUT)),
                   pattern = "^Motherhood.*[.]tex$",
                   full.names = TRUE, recursive = TRUE)
  .c <- .c[!grepl("(^|/)(_archive|figs)(/|$)", .c)]
  .man <- if (length(.c)) .c[which.max(file.mtime(.c))] else NA_character_
}
if (!is.na(.man) && file.exists(.man)) {
  .tx <- paste(readLines(.man, warn = FALSE), collapse = "\n")

  # CamelCase, no argument: the shape of a generated macro. It also catches
  # LaTeX's own, \Delta and \FloatBarrier among them, and that is deliberate.
  # \providecommand is a NO-OP on anything already defined, so emitting one
  # for a false positive costs a line and changes nothing, while missing a
  # true one halts the build. Emit broadly; report narrowly.
  .use <- unique(gsub("^\\\\", "", regmatches(.tx,
    gregexpr("\\\\[A-Z][A-Za-z]{3,}(?![A-Za-z])", .tx, perl = TRUE))[[1]]))
  .defd <- unique(gsub(".*\\{\\\\([A-Za-z]+)\\}.*", "\\1", regmatches(.tx,
    gregexpr("\\\\(?:new|provide|renew)command\\{\\\\[A-Za-z]+\\}", .tx,
             perl = TRUE))[[1]]))
  # \SyntheticData is a switch and not a number: a draft that finds it defined
  # prints the notice for synthetic data. Only synthetic_mark.R may define it.
  .gap <- setdiff(.use, c(nm, .defd, "SyntheticData"))

  if (length(.gap)) {
    writeLines(c("",
      "% Used by the manuscript, not written by this run, not defined in its",
      "% preamble. \\providecommand is a no-op where the name is LaTeX's own,",
      "% so this list is deliberately wider than the set that is really ours.",
      "% Anything that renders as a red rule is a value a script owes you."), con)
    for (.mn in .gap)
      writeLines(sprintf("\\providecommand{\\%s}{\\tofill}", .mn), con)

    # THE REPORT IS NARROWER THAN THE EMISSION. A run that lists \Delta as a
    # missing macro teaches the reader to skim this block, so the ones named
    # here are those that look like the code's own.
    .tex_own <- c("AddToHook", "AtBeginDocument", "AtEndDocument", "Delta",
                  "DeclareHookRule", "ExplSyntaxOn", "ExplSyntaxOff", "Gamma",
                  "Omega", "FloatBarrier", "RaggedRight", "WriteBookmarks",
                  "LaTeX", "TeX", "Roman", "Alph", "Huge", "Large",
                  # defined by the LaTeX kernel or the document class
                  "MakeUppercase", "DeclareRobustCommand", "IfFileExists",
                  "Keywords", "Lambda", "PackageError",
                  "PackageWarningNoLine", "NewDocumentCommand",
                  # defined by the two-date package, in paired_four.tex
                  "PairedStateTable", "PairedAnyJoint", "PairedWorkSummary")
    .ours <- setdiff(.gap, .tex_own)
    if (length(.ours)) {
      cat("\n  *** THE MANUSCRIPT ASKS FOR ", length(.ours),
          " MACRO(S) THIS RUN DID NOT WRITE:\n      ",
          paste(.ours, collapse = ", "), "\n", sep = "")
      cat("      Each prints as a red rule. Find the message above that says why it\n",
          "      was not written.\n", sep = "")
    } else {
      cat("\n  every generated macro the manuscript uses was written.\n")
    }
    rm(.tex_own, .ours)
  } else {
    cat("\n  every macro the manuscript uses is written or defined.\n")
  }
  rm(.tx, .use, .defd, .gap)
} else {
  cat("\n  manuscript not located, so the macro coverage check did not run.\n")
}
if (is.na(.man) || !file.exists(.man)) {
  cat("\n  *** THE MACRO SCAN DID NOT RUN. No manuscript was resolved, so\n",
      "      nothing checked that every macro the paper uses was written and\n",
      "      no \\providecommand fallbacks were emitted. The next compile will\n",
      "      halt on the first missing one. Bind MANUSCRIPT in 00_contract.R.\n",
      sep = "")
}
if (exists(".c")) rm(.c)
rm(.man)
close(con)
cat("\nWrote ", OUT, ": ", length(nm), " macros.\n", sep = "")

cat("--- done. every generated table is written ---\n\n")

# ---------------------------------------------------------------------
# THE FRAGMENTS ARE BUILT INTO TEXDIR AND COPIED TO THE PAPER.
pt_sync_paper <- function(from = TEXDIR, to = PAPER_TABLES) {
  dir.create(to, showWarnings = FALSE, recursive = TRUE)
  .fr <- list.files(from, pattern = "[.]tex$")
  if (!length(.fr)) {
    cat("  sync: nothing to copy from ", from, "\n", sep = ""); return(invisible(FALSE))
  }
  .copied <- .same <- .held <- character(0)
  for (.f in .fr) {
    .src <- file.path(from, .f); .dst <- file.path(to, .f)
    if (.pt_has_tofill(readLines(.src, warn = FALSE))) {
      .held <- c(.held, .f); next
    }
    if (file.exists(.dst) && identical(readLines(.dst, warn = FALSE),
                                       readLines(.src, warn = FALSE))) {
      .same <- c(.same, .f); next
    }
    if (isTRUE(file.copy(.src, .dst, overwrite = TRUE))) .copied <- c(.copied, .f)
    else .held <- c(.held, paste0(.f, "  (COPY FAILED)"))
  }
  cat(sprintf("  sync to %s\n    %d copied, %d already current, %d withheld\n",
              to, length(.copied), length(.same), length(.held)))
  for (.f in .copied) cat("      -> ", .f, "\n", sep = "")
  if (length(.held)) {
    cat("    withheld, carries \\tofill:\n")
    for (.f in .held) cat("        ", .f, "\n", sep = "")
    cat("      The paper keeps its previous copy of each. Fix the input and\n",
        "      re-run rather than copying one across by hand: a placeholder on\n",
        "      the page is worse than a missing table, because it compiles.\n",
        sep = "")
  }
  invisible(!length(.held))
}
# The \pn macro file is written before the sync, so the sync carries it to the
# paper.
if (!exists("pn_write_tex", mode = "function")) {
  .pn_src <- file.path(get0("PROJ_ROOT", ifnotfound = getwd()), "paper_numbers.R")
  if (file.exists(.pn_src)) source(.pn_src)
  rm(.pn_src)
}
if (exists("pn_write_tex", mode = "function")) {
  pn_write_tex(TEXDIR)
} else {
  cat("\n  *** paper_numbers.R was not found beside this file, so\n",
      "      paper_numbers.tex was NOT rebuilt and the paper keeps its old\n",
      "      \\pn{} values. The audit below will say NOT REBUILT.\n", sep = "")
}
if (exists("sync_paper", mode = "function")) sync_paper("tables") else pt_sync_paper()

# ---------------------------------------------------------------------
# Did every table arrive in the paper's folder, and is it from this run? A table
# held back for a missing number leaves the previous copy in place, and the paper
# would compile with it.
# ---------------------------------------------------------------------
.stamp <- function(f) {
  if (!file.exists(f)) return(NA_character_)
  h <- tryCatch(readLines(f, n = 2, warn = FALSE), error = function(e) character(0))
  # Match on the content field where there is one, since build_tag names the
  # loader and the timestamp names the write. Content names the numbers, which
  # is what "is the paper reading this build" actually asks.
  h <- grep("content:|build_tag", h, value = TRUE)
  if (length(h)) trimws(sub("^%\\s*", "", h[1])) else "no stamp"
}
# PAPER_TABLES is this file's own resolved destination, so the audit asks
# about the folder the sync just wrote to rather than re-deriving it. A
# PAPER_TEX that disagrees is reported, not silently preferred.
.paper_tex <- PAPER_TABLES
if (exists("PAPER_TEX") && !identical(.pt_norm(PAPER_TEX), .pt_norm(PAPER_TABLES)))
  cat("\n  *** PAPER_TEX and PAPER_TABLES disagree:\n      ", PAPER_TEX,
      "\n      ", PAPER_TABLES, "\n      Auditing the second, which is where",
      " the sync wrote.\n", sep = "")
if (!is.na(.paper_tex) && dir.exists(.paper_tex) && dir.exists(TEXDIR)) {
  .frags <- list.files(TEXDIR, pattern = "[.]tex$")
  # The audit compares each fragment with this run as well as with the paper's
  # copy.
  .hash <- function(x) {
    if (is.na(x)) return(NA_character_)
    m <- regmatches(x, regexpr("content: [0-9a-f]+", x))
    if (length(m)) sub("content: ", "", m) else sub("^[0-9-]+ [0-9:]+\\s*", "", x)
  }
  # Fragments written by other stages: PH_ by 05_mechanisms.R and ch_ by
  # 07_channels.R.
  .external   <- function(f) grepl("^(PH|ch)_", f)
  .same_bytes <- function(f) {
    p <- c(file.path(TEXDIR, f), file.path(.paper_tex, f))
    all(file.exists(p)) &&
      identical(unname(tools::md5sum(p[1])), unname(tools::md5sum(p[2])))
  }
  .cmp <- do.call(rbind, lapply(.frags, function(f) {
    a <- .stamp(file.path(TEXDIR, f)); b <- .stamp(file.path(.paper_tex, f))
    .fresh <- isTRUE(file.info(file.path(TEXDIR, f))$mtime >= .PT_RUN_START - 1)
    data.frame(fragment = f, built = a, in_paper = b,
               state = if (is.na(b)) "MISSING" else
                 if (.external(f)) (if (.same_bytes(f)) "external" else "STALE") else
                 if (!identical(.hash(a), .hash(b))) "STALE" else
                   if (!.fresh) "NOT REBUILT" else "ok",
               stringsAsFactors = FALSE)
  }))
  .bad <- .cmp[!.cmp$state %in% c("ok", "external"), , drop = FALSE]
  # Look for a third copy of the fragments elsewhere under the project root.
  .others <- setdiff(
    unique(dirname(list.files(dirname(TEXDIR), pattern = "[.]tex$",
                              full.names = TRUE, recursive = TRUE))),
    c(TEXDIR, .paper_tex))
  .others <- .others[vapply(.others, function(d)
    length(intersect(list.files(d, pattern = "[.]tex$"), .frags)) >= 3,
    logical(1))]
  if (length(.others)) {
    cat("\n  *** OTHER DIRECTORIES HOLD THESE SAME FRAGMENTS:\n")
    for (.d in .others) {
      .f <- intersect(list.files(.d, pattern = "[.]tex$"), .frags)
      .m <- max(file.info(file.path(.d, .f))$mtime)
      cat(sprintf("        %s  (%d of %d, newest %s)\n", .d, length(.f),
                  length(.frags), format(.m, "%Y-%m-%d %H:%M")))
    }
    cat("      Only TEXDIR and the paper's tables/ are compared above, so a\n")
    cat("      copy in a third place is invisible to this audit and to the\n")
    cat("      compile. Pick one destination and retire the rest.\n")
    rm(.d, .f, .m)
  }
  rm(.others)

  .is_ext <- .external(.cmp$fragment)
  cat(sprintf("\n  fragment audit: %d of %d in the paper match this build",
              sum(.cmp$state == "ok"), sum(!.is_ext)))
  if (any(.is_ext))
    cat(sprintf("; %d of %d written by 05_mechanisms.R or 07_channels.R match their page copies",
                sum(.cmp$state == "external"), sum(.is_ext)))
  cat(".\n")
  rm(.is_ext, .external, .same_bytes)
  if (nrow(.bad)) {
    print(.bad, row.names = FALSE)
    cat("  *** A NOT REBUILT row means that fragment's builder did not\n",
        "      run this session. The file on disk is a previous build, and\n",
        "      the two folders agreeing about it proves only that they\n",
        "      agree. Look above for the builder's own message: write_body\n",
        "      refuses to replace real values with \\tofill, so a skipped\n",
        "      fit leaves the old fragment in place and says so once.\n", sep = "")
    cat("  *** A STALE row means the manuscript is compiling against an\n",
        "      older build of that fragment. Check whether the new one\n",
        "      carries \\tofill, which is why sync_paper withheld it, and\n",
        "      fix the gap rather than copying the fragment across by\n",
        "      hand: a placeholder in the paper is worse than a missing\n",
        "      table, because it compiles.\n", sep = "")
  }
  rm(.frags, .cmp, .bad)
} else {
  cat("\n  fragment audit skipped: the paper's tables folder did not\n",
      "  resolve, so whether the manuscript is reading this build is\n",
      "  unchecked.\n", sep = "")
}

# =====================================================================
# LABEL MANIFEST: every table, its fragment, where its label lives, and
# how often the manuscript refers to it
# =====================================================================
.ml_tex <- if (exists("MANUSCRIPT")) MANUSCRIPT else
  if (exists("PAPER_TEX") && !is.na(PAPER_TEX))
    head(list.files(dirname(PAPER_TEX), pattern = "[.]tex$",
                    full.names = TRUE), 1) else NA_character_

if (!is.na(.ml_tex) && file.exists(.ml_tex) && dir.exists(TEXDIR)) {
  .src  <- paste(readLines(.ml_tex, warn = FALSE), collapse = "\n")
  # Comments out, or a label the author parked in a note counts as live.
  .src  <- gsub("(?<!\\\\)%.*", "", .src, perl = TRUE)
  # ONE LEVEL OF \input FOLLOWED, FOR SECTION FILES.
  for (.k in unique(unlist(regmatches(.src, gregexpr(
         "(?<=\\\\input\\{tables/)[^}]+", .src, perl = TRUE))))) {
    .kf <- file.path(TEXDIR, paste0(sub("[.]tex$", "", .k), ".tex"))
    if (!file.exists(.kf)) next
    .kt <- gsub("(?<!\\\\)%.*", "", paste(readLines(.kf, warn = FALSE),
                                          collapse = "\n"), perl = TRUE)
    if (grepl("\\input{tables/", .kt, fixed = TRUE)) .src <- paste(.src, .kt, sep = "\n")
  }
  for (.v in c(".k", ".kf", ".kt")) if (exists(.v)) rm(list = .v)
  rm(.v)
  .lab1 <- function(x) regmatches(x, gregexpr("\\\\label\\{tab:[^}]+\\}", x))[[1]]
  .nm   <- function(x) gsub("^\\\\label\\{|\\}$", "", x)

  .rows <- do.call(rbind, lapply(list.files(TEXDIR, pattern = "[.]tex$"), function(f) {
    stem <- sub("[.]tex$", "", f)
    frag <- paste(readLines(file.path(TEXDIR, f), warn = FALSE), collapse = "\n")
    # \safeinput{tables/...}{fallback} counts as an input.
    inp  <- grepl(paste0("\\\\(safe)?input\\{tables/", stem, "(\\.tex)?\\}"), .src)
    fl   <- .nm(.lab1(frag))
    # The manuscript's label for a body-only fragment is the one in the
    # float that inputs it: take the last label before the \input.
    ml <- NA_character_
    i  <- regexpr(paste0("\\\\(safe)?input\\{tables/", stem, "(\\.tex)?\\}"), .src)
    if (i > 0) {
      before <- substr(.src, 1, i)
      ll <- .nm(.lab1(before)); if (length(ll)) ml <- tail(ll, 1)
    }
    lab  <- if (length(fl)) fl[1] else ml
    refs <- if (is.na(lab)) NA_integer_ else
      length(gregexpr(paste0("\\\\(?:ref|autoref|Cref|cref)\\{",
                             gsub("([:])", "\\\\\\1", lab), "\\}"),
                      .src, perl = TRUE)[[1]][
        gregexpr(paste0("\\\\(?:ref|autoref|Cref|cref)\\{",
                        gsub("([:])", "\\\\\\1", lab), "\\}"),
                 .src, perl = TRUE)[[1]] > 0])
    data.frame(fragment = stem, inputted = inp,
               owner = if (length(fl)) "fragment" else if (!is.na(ml)) "manuscript" else "NONE",
               label = if (is.na(lab)) "-" else lab,
               n_label_in_frag = length(fl),
               refs = if (is.na(refs)) 0L else refs,
               stringsAsFactors = FALSE)
  }))
  .rows <- .rows[order(-.rows$refs, .rows$fragment), ]
  cat("\n--- Table label manifest ---\n")
  print(.rows, row.names = FALSE)

  .bad <- .rows$n_label_in_frag > 1
  if (any(.bad))
    cat("  *** ", sum(.bad), " fragment(s) carry more than one table label.\n",
        "      LaTeX takes the last one and \\ref resolves to a row nobody\n",
        "      chose. Fix the builder.\n", sep = "")
  # the two macro files hold no table, so they need no label
  .none <- .rows$owner == "NONE" & .rows$inputted &
    !.rows$fragment %in% c("data_section_numbers", "paper_numbers")
  if (any(.none))
    cat("  *** inputted with no label anywhere: ",
        paste(.rows$fragment[.none], collapse = ", "), "\n",
        "      \\ref to it cannot resolve and the table cannot be cited.\n", sep = "")
  .orphan <- !.rows$inputted
  if (any(.orphan))
    cat("  built but never \\input by the manuscript: ",
        paste(.rows$fragment[.orphan], collapse = ", "), "\n", sep = "")
  .unused <- .rows$inputted & .rows$refs <= 1L
  if (any(.unused))
    cat("  cited once or not at all, so carrying no argument: ",
        paste(.rows$fragment[.unused], collapse = ", "), "\n",
        "      Not an error. A table the text never reads a number off is a\n",
        "      table the appendix can hold.\n", sep = "")
  rm(.src, .lab1, .nm, .rows, .bad, .none, .orphan, .unused)
} else {
  cat("\n  label manifest skipped: the manuscript .tex did not resolve.\n",
      "  Set MANUSCRIPT to its full path to enable it.\n", sep = "")
}
rm(.ml_tex)

rm(.stamp, .paper_tex, .PT_RUN_START)

# ---------------------------------------------------------------------
# Report where each input came from, and whether the paper's fragments match
# this run.
# ---------------------------------------------------------------------
pt_csv_report()

pt_gate_check <- function(texdir = TEXDIR, paper = PAPER_TABLES) {
  .in_p <- list.files(paper,  pattern = "[.]tex$")
  .in_b <- list.files(texdir, pattern = "[.]tex$")
  if (!length(.in_p)) {
    cat("\n  *** the paper's tables folder is empty. Nothing has synced.\n")
    return(invisible(FALSE))
  }
  .bad <- character(0)
  .tag <- function(q) {
    z <- utf8ToInt(paste(readLines(q, warn = FALSE), collapse = "\n"))
    sprintf("%08x", as.integer(sum(as.numeric(z) * seq_along(z)) %% 2^31))
  }
  .ph <- Filter(function(f)
    .pt_has_tofill(readLines(file.path(paper, f), warn = FALSE)), .in_p)
  if (length(.ph)) {
    cat(sprintf("\n  *** %d fragment(s) ON THE PAGE carry \\tofill:\n", length(.ph)))
    for (f in .ph) cat("        ", f, "\n", sep = "")
    cat("      These reached the manuscript around the gate, by hand or from a\n",
        "      run where the build folder and this one were the same.\n", sep = "")
    .bad <- c(.bad, .ph)
  }
  .stale <- Filter(function(f)
    !identical(.tag(file.path(paper, f)), .tag(file.path(texdir, f))),
    intersect(.in_p, .in_b))
  if (length(.stale)) {
    cat(sprintf("\n  *** %d fragment(s) differ from the build:\n", length(.stale)))
    for (f in .stale)
      cat(sprintf("        %s   build %s   page %s\n", f,
                  .tag(file.path(texdir, f)), .tag(file.path(paper, f))))
    cat("      Withheld by the gate, or synced from an older run. The page is\n",
        "      compiling against numbers this build did not produce.\n", sep = "")
    .bad <- c(.bad, .stale)
  }
  .orph <- setdiff(.in_p, .in_b)
  if (length(.orph)) {
    cat(sprintf("\n  *** %d fragment(s) on the page have no generator:\n",
                length(.orph)))
    for (f in .orph) cat("        ", f, "\n", sep = "")
    cat("      Nothing in the build folder writes these. Typed, or left by a\n",
        "      deleted script.\n", sep = "")
    .bad <- c(.bad, .orph)
  }
  if (!length(.bad))
    cat(sprintf("\n  gate ok: %d fragment(s), none with \\tofill, all matching the build.\n",
                length(.in_p)))
  invisible(!length(.bad))
}
pt_gate_check()

# CLOSE ONLY WHAT WAS OPENED.
pt_log_close()
rm(.pt2_owns, .pt2_sink_before, .pt2_msg_before, .pt2_log)
if (exists(".pt2_dir")) rm(.pt2_dir)

