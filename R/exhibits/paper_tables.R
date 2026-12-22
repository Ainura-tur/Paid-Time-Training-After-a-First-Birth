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
  # The message sink floors at 2, so `> 0` here spins forever. The contract
  # found that the hard way in td_log_rescue().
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

# A DELIBERATE STOP MUST NOT LEAVE THE SINK OPEN. pt_log_open() takes the
# console at line 97 and the contract guard aborts well after it, so a refusal
# left sink.number() at 1.
.pt_fail <- function(...) {
  try(pt_log_close(), silent = TRUE)
  stop(..., call. = FALSE)
}

# -----------------------------------------------------------------------------
# Paths. Same resolution as 02 and 03, so the three agree on where output goes.
.pt_chr <- function(nm) {
  v <- get0(nm, ifnotfound = NULL)
  if (is.character(v) && length(v) == 1L && nzchar(v)) v else NULL
}
.pt_norm <- function(x) normalizePath(x, winslash = "/", mustWork = FALSE)

# The contract names this script needs before it can run.
.PT_NEEDS    <- c("PROJ_ROOT", "DIR_TABLES", "DIR_DESIGNS")
.PT_NEEDS_FN <- c("td_frame", "td_apply_sample_rule")
.pt_missing <- function() c(
  .PT_NEEDS[vapply(.PT_NEEDS, function(n) is.null(.pt_chr(n)), logical(1))],
  .PT_NEEDS_FN[!vapply(.PT_NEEDS_FN, exists, logical(1), mode = "function")])

.miss <- .pt_missing()
if (length(.miss)) {
  # Found the way 03 finds it, relative to getwd(), with the parent tried too
  # so a run from a subdirectory is not a stop.
  .c <- c("00_contract.R", file.path("..", "00_contract.R"))
  .c <- .c[file.exists(.c)]
  if (!length(.c))
    .pt_fail("00_contract.R not found from ", getwd(), ".\n",
             "This run needs it for: ", paste(.miss, collapse = ", "), ".\n",
             "Without it the frame is the raw panel, not the analysis sample,\n",
             "and every count in the paper would be the extract's.\n",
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

# Reached only when there is no contract. With one, both are already bound.
# STOP, DO NOT GUESS. This fell back to a retired OneDrive project, so a run
# without the contract read and wrote a tree nobody uses any more.
if (!exists("project_dir"))
  stop("project_dir is unset. Source 00_contract.R first; there is no ",
       "fallback folder.", call. = FALSE)
if (!exists("OUTDIR")) OUTDIR <- file.path(project_dir, "fte_experience")

# THE BUILD FOLDER IS NOT THE FOLDER THE MANUSCRIPT READS. v31 was right that a
# destination resolved from getwd() makes "which build is on the page"
# unanswerable, and it pinned TEXDIR to PROJ_ROOT/tables.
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
      # Name last, so two drafts written in the same second still order the
      # same way on every machine. v5 sorts after v4; nothing here depends
      # on that, but a resolver that returns a different file on a tie is
      # the kind of thing that is discovered months later.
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

# A STOP, NOT A WARNING, and only where it matters: the equality is harmless
# without a sync to disable. Every guard downstream of it is a no-op and the
# failure is silent, because a self-copy succeeds on every file and the
# artefact report says "rebuilt", which is true and useless.
if (identical(.pt_norm(TEXDIR), .pt_norm(PAPER_TABLES)))
  .pt_fail("TEXDIR and PAPER_TABLES resolve to the same folder:\n  ", TEXDIR,
       "\nFragments would be built into the folder the manuscript reads and\n",
       "sync_paper()'s \\tofill gate would have nothing to withhold from.")

cat("  TEXDIR (build): ", TEXDIR, "\n",
    "  PAPER_TABLES:   ", PAPER_TABLES, "\n", sep = "")

# THE INPUTS RESOLVE LIKE THE OUTPUTS NOW DO, and nothing is guessed.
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
# THE UNIT IS THE PROSE'S, NOT THE MACRO'S. pct() appended "\\%", so its five
# macros printed as "77.7%" in a paper that writes "percent" everywhere
# else. The value is now the number alone and the .tex supplies the word.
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

  # The fragments written here carried no stamp at all, so the arrival audit
  # at the foot of this file could see one fragment out of ten. Two lines,
  # matching the descriptive table's header, and every fragment becomes
  # checkable against the copy the paper is reading.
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

  # TWO COPIES IS A FINDING, NOT A TIE TO BREAK QUIETLY. Taking the first in
  # precedence order without saying so is how one file in two folders became a
  # week of work on the output side.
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
.d0 <- tryCatch(td_frame(context = "paper_tables"), error = function(e)
  .pt_fail("td_frame() failed: ", conditionMessage(e)))
d <- .d0; src <- "td_frame()"
if (exists("panel") && is.data.frame(panel)) {
  .stamped <- !is.null(attr(panel, "rows_before_screen"))
  if (.stamped && nrow(panel) == nrow(.d0)) {
    d <- panel; src <- "in-memory `panel`, the analysis sample"
  } else if (nrow(panel) != nrow(.d0)) {
    cat(sprintf(paste0("  an in-memory `panel` of %s rows is not the analysis",
                       " sample (td_frame() has %s), so it is ignored.\n"),
                format(nrow(panel), big.mark = ","),
                format(nrow(.d0), big.mark = ",")))
  } else {
    cat("  an in-memory `panel` has the analysis sample's size but no screen\n",
        "  stamp, so it is ignored in favour of td_frame().\n", sep = "")
  }
  rm(.stamped)
}
rm(.d0)

# AN UNSTAMPED FRAME IS SCREENED HERE, WHATEVER ROUTE IT ARRIVED BY. v35 routed
# the panel through td_frame() only when no `panel` was in the session, which
# left the case that actually happens: a panel put there by something that did
# not screen it.
if (is.null(attr(d, "rows_before_screen"))) {
  if (exists("td_apply_sample_rule", mode = "function")) {
    cat("  the frame carries no screen stamp, so it has not been through\n",
        "  td_apply_sample_rule(). Applying it here:\n", sep = "")
    d <- td_apply_sample_rule(d)
    src <- paste0(src, ", screened here")
  } else {
    # A STOP, NOT A WARNING. The guard near the top makes this
    # unreachable; if it is ever reached, the counts would be the extract's.
    .pt_fail("the frame carries no screen stamp and td_apply_sample_rule() is\n",
             "not defined, so nothing can apply the rule. Every count below\n",
             "would be the extract's. Source 00_contract.R and run this again.")
  }
}

bt <- attr(d, "build_tag")
cat("Source: ", src, " | build_tag ", if (is.null(bt)) "ABSENT" else bt,
    " | ", format(nrow(d), big.mark = ","), " rows\n", sep = "")

.pre0 <- attr(d, "rows_before_screen")
cat("  screen: ", if (is.null(.pre0)) "NOT APPLIED" else
      paste0(format(.pre0, big.mark = ","), " -> ",
             format(nrow(d), big.mark = ","), " rows"),
    "   (\\ExtractRows ", if (is.null(.pre0) || .pre0 < nrow(d) ||
                              (.pre0 == nrow(d) &&
                               !identical(attr(d, "screen_rule"), "none")))
      "cannot be written" else "will be written", ")\n", sep = "")
rm(.pre0)

cat("\n--- appendix tables ---\n")

# CARRIED TABLES: typed fallbacks for tab_training_coverage and tab_which_side.
# The builders below replace them whenever their inputs are present.
CARRIED_TABLES <- list(
  tab_training_coverage = c(
    "\\begin{tabular}{rrrrrrr}",
    "\\toprule",
    " & \\multicolumn{2}{c}{Person-waves} & \\multicolumn{2}{c}{Asked (\\%)} &",
    " \\multicolumn{2}{c}{Incidence} \\\\",
    "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\\cmidrule(lr){6-7}",
    "Wave & All & Employed & All & Employed & Paid time & Own time \\\\",
    "\\midrule",
    "12 & 4,068 & 3,427 & 92.0 & 100 & 0.232 & 0.058 \\\\",
    "13 & 4,347 & 3,602 & 91.4 & 100 & 0.228 & 0.053 \\\\",
    "14 & 4,555 & 3,800 & 90.6 & 100 & 0.223 & 0.051 \\\\",
    "15 & 4,778 & 3,983 & 90.7 & 100 & 0.218 & 0.051 \\\\",
    "16 & 4,976 & 4,091 & 90.6 & 100 & 0.222 & 0.048 \\\\",
    "17 & 5,128 & 4,309 & 91.0 & 100 & 0.225 & 0.055 \\\\",
    "18 & 5,272 & 4,467 & 91.4 & 100 & 0.223 & 0.051 \\\\",
    "19 & 5,497 & 4,625 & 91.5 & 100 & 0.230 & 0.056 \\\\",
    "20 & 5,577 & 4,563 & 90.5 & 100 & 0.207 & 0.041 \\\\",
    "21 & 5,545 & 4,699 & 91.0 & 100 & 0.215 & 0.040 \\\\",
    "22 & 5,388 & 4,694 & 92.2 & 100 & 0.212 & 0.036 \\\\",
    "23 & 5,517 & 4,798 & 92.5 & 100 & 0.228 & 0.045 \\\\",
    "24 & 6,071 & 5,251 & 92.1 & 100 & 0.239 & 0.046 \\\\",
    "\\bottomrule",
    "\\end{tabular}"),
  tab_which_side = c(
    "\\begin{tabular}{lrrrrr}",
    "\\toprule",
    " & \\multicolumn{2}{c}{Mothers} & \\multicolumn{2}{c}{Fathers} & \\\\",
    "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}",
    "Outcome & Estimate & $|t|$ & Estimate & $|t|$ & Difference \\\\",
    "\\midrule",
    "\\multicolumn{6}{l}{\\emph{Workplace items, as estimated throughout}} \\\\",
    "\\quad Paid-time training & $-0.104$ & 6.13 & $+0.009$ & 0.63 & $-0.113$ \\\\",
    "\\quad Own-time training          & $-0.022$ & 2.40 & $+0.001$ & 0.16 & $-0.023$ \\\\",
    "\\addlinespace",
    "\\multicolumn{6}{l}{\\emph{All places}} \\\\",
    "\\quad Paid-time training         & $-0.127$ & 7.19 & $-0.005$ & 0.35 & $-0.122$ \\\\",
    "\\quad Own-time training          & $-0.0505$ & 3.95 & $-0.003$ & 0.35 & $-0.047$ \\\\",
    "\\addlinespace",
    "\\multicolumn{6}{l}{\\emph{Dosage}} \\\\",
    # v21.49, 5 October run: all six rows re-typed from MASTER's block 8.2b
    # (training_decomposition.csv, employed_only, k = 0). Mothers' own-time
    # training in all places prints as -0.0505 at four decimals, which is the
    # rounding boundary at three, so it is quoted to four, as v35.3 does for
    # Table 1. Fathers' courses changed sign, from +0.050 to -0.036.
    "\\quad Courses                    & $-0.803$ & 5.82 & $-0.036$ & 0.37 & $-0.767$ \\\\",
    "\\quad Training days              & $-1.447$ & 4.20 & $-0.911$ & 2.18 & $-0.536$ \\\\",
    "\\bottomrule",
    "\\end{tabular}"))

# =============================================================================
# BUILDERS FOR THE TWO CARRIED TABLES. Each returns NULL when it cannot match
# its input's columns, and the carried version is written instead.
.pick <- function(d, ...) {
  cand <- c(...)
  hit <- intersect(cand, names(d))
  if (length(hit)) hit[1] else NA_character_
}

# --- Table 1, module coverage by wave ---------------------------------------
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
    cat("  tab_training_coverage: no builder run. Unmatched column(s): ",
        paste(names(.need)[is.na(.need)], collapse = ", "), "\n",
        "    the csv has: ", paste(names(d), collapse = ", "), "\n",
        "    Map those names in .pick() above and the carried block retires.\n",
        sep = "")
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
    cat("  *** tab_which_side: no builder run. Unmatched column(s): ",
        paste(names(.need)[is.na(.need)], collapse = ", "), "\n",
        "    the csv has: ", paste(names(d), collapse = ", "), "\n",
        "    The carried table, typed on 5 October, is written instead.\n",
        sep = "")
    return(NULL)
  }
  d <- d[is.finite(d[[.k]]) & d[[.k]] == 0 & d[[.ar]] == "employed_only", ,
         drop = FALSE]
  .miss <- setdiff(vapply(.WS_ROWS, `[[`, "", "outcome"), d[[.o]])
  if (!nrow(d) || length(.miss)) {
    cat("  *** tab_which_side: the decomposition csv lacks employed_only, k = 0",
        " row(s) for: ", paste(.miss, collapse = ", "),
        ". The carried table is written instead.\n", sep = "")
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
  .gs <- .pick(d, "gap_separate")
  if (!is.na(.gs)) {
    .dd <- d[[.g]] - d[[.gs]]
    cat(sprintf(paste0("  tab_which_side: built from training_decomposition.csv,",
                       " employed_only, k = 0. Common less separate weights on",
                       " the difference: %+.4f to %+.4f.\n"),
                min(.dd, na.rm = TRUE), max(.dd, na.rm = TRUE)))
  }
  out
}

# BUILT WINS, CARRIED IS THE FALLBACK. A table that has a builder and a
# carried block must not write both: the carried loop below skips any name
# a builder has already produced, and says which.
.BUILT_NOW <- character(0)
for (.bn in c("tab_training_coverage", "tab_which_side")) {
  .body <- switch(.bn,
                  tab_training_coverage = build_training_coverage(),
                  tab_which_side        = build_which_side())
  if (is.null(.body)) next
  .hdr <- if (identical(.bn, "tab_training_coverage"))
    c(" & \\multicolumn{2}{c}{Person-waves} & \\multicolumn{2}{c}{Asked (\\%)} &",
      " \\multicolumn{2}{c}{Incidence} \\\\",
      "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\\cmidrule(lr){6-7}",
      "Wave & All & Employed & All & Employed & Paid time & Own time \\\\")
  else
    # the carried table's own header.
    c(" & \\multicolumn{2}{c}{Mothers} & \\multicolumn{2}{c}{Fathers} & \\\\",
      "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}",
      "Outcome & Estimate & $|t|$ & Estimate & $|t|$ & Difference \\\\")
  .al <- if (identical(.bn, "tab_training_coverage")) "rrrrrrr" else "lrrrrr"
  if (isTRUE(write_body(.body, paste0(.bn, ".tex"), align = .al, header = .hdr)))
    .BUILT_NOW <- c(.BUILT_NOW, .bn)
  rm(.hdr, .al)
}
rm(.bn, .body)
if (length(.BUILT_NOW))
  cat("  built from artefacts rather than carried: ",
      paste(.BUILT_NOW, collapse = ", "), "\n", sep = "")

for (.cn in setdiff(names(CARRIED_TABLES), .BUILT_NOW)) {
  .p <- file.path(TEXDIR, paste0(.cn, ".tex"))
  .b <- CARRIED_TABLES[[.cn]]
  writeLines(c(
    "% Written by paper_tables.R from CARRIED_TABLES. Do not edit by hand.",
    paste0("% ", format(Sys.time(), "%Y-%m-%d %H:%M"), "  content: ",
           .content_tag(.b), "  build_tag: ",
           if (exists("bt") && !is.null(bt)) bt else "ABSENT"),
    "% CARRIED: these values came from the manuscript and no artefact is read",
    "% to produce them. They are reproducible, in that this file writes them",
    "% every run, and they are NOT current, in that a re-run cannot change",
    "% them. Write a builder against the artefact named in the log.",
    .b), .p)
  cat("  carried: wrote ", .p, " (", length(.b), " lines, content ",
      .content_tag(.b), ")\n", sep = "")
}
rm(.cn, .p, .b)
# =============================================================================
# 5. THE RAW TRAINING RATE BY EVENT TIME (tab_t2_profile)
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
  # 03a pivots to wide before writing, so gap and d_gap already exist and are
  # not recomputed here. Recomputing them would give a second definition of a
  # published column, which is the thing the ledger convention exists to stop.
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
# 6. THE WAGE GAP AROUND FIRST BIRTH
# WHOLE FLOAT, NOT A BODY.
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

.wp_hits <- local({
  .res <- if (exists("DIR_RESULTS")) DIR_RESULTS else
    if (exists("PROJ_ROOT")) file.path(PROJ_ROOT, "output", "results") else
      file.path(dirname(OUTDIR), "results")
  h <- unique(c(file.path(.res, "cs_event_study_results.rds"),
                file.path(project_dir, "cs_event_study_results.rds"),
                file.path(getwd(), "cs_event_study_results.rds")))
  h[file.exists(h)]
})
if (length(.wp_hits) > 1) {
  # TWO COPIES IS THE TRANSITION, and it resolves itself once the routed
  # writer has run. Named rather than tolerated: the two disagree the day
  # one of them stops being rewritten, and that day looks like nothing.
  cat("  *** cs_event_study_results.rds exists in more than one place:\n")
  for (.h in .wp_hits)
    cat(sprintf("        %s  (%s)\n", .h,
                format(file.info(.h)$mtime, "%Y-%m-%d %H:%M")))
  cat("      Taking the first. CS_event_study.R now routes to output/results\n")
  cat("      and clears the old path, so a second copy means it has not run\n")
  cat("      since that change.\n")
  rm(.h)
}
rm(.wp_hits)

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
    # THE SOURCE MUST REACH K_LO. If cs_event_study_results.rds stops short
    # the table silently loses rows and the figures draw horizons the
    # appendix does not report, which is the failure this window change was
    # made to fix. Filtering cannot detect that on its own, so it is said.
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
    # Math mode on both numeric columns. The hand-typed table had bare
    # numbers, so every negative horizon and every negative estimate
    # rendered with a hyphen where a minus sign belongs.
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
    
    # The three horizons the text quotes in prose. If any of them moves the
    # text moves with it, so they are printed rather than left to be
    # discovered. k = -8 is here because it is the largest pre-birth value in
    # the series and Section 7.2 names it when it defends the lead cut.
    .why <- c("-8" = "  (the largest lead, quoted in the window paragraph)",
              "6"  = "  (where divergence begins)",
              "10" = "  (the twelve per cent at ten years)")
    for (.k in c(-8, 6, 10)) {
      .v <- g$gap[g$event_time == .k]
      .s <- g$se[g$event_time == .k]
      if (length(.v))
        cat(sprintf("  wage path: k = %+d is %+.4f (SE %.4f)%s\n",
                    .k, .v, .s, .why[[as.character(.k)]]))
    }
    rm(g, .body, .k, .v, .s, .why, .have)
  }
  rm(.r, .key)
}
rm(.wp_src)



# =============================================================================
# THE DATA SECTION'S NUMBERS: macros written to data_section_numbers.tex.
# =============================================================================

OUT <- file.path(TEXDIR, "data_section_numbers.tex")

# event_col() lives in 00compat.R and the validation block needs it. Sourced
# only if absent, because re-sourcing inside a master workspace would reset
# declarations made there. Without this the validation shares silently do
# not generate and the .tex keeps two literals nothing is checking.
if (!exists("event_col", mode = "function") && file.exists("00compat.R")) {
  source("00compat.R")
  cat("00compat.R sourced for event_col().\n")
}

# --- panel ------------------------------------------------------------
# The panel is resolved near the top of this file, above the first table that
# needs it. `d`, `src` and `bt` are already bound here.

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

# --- WHICH group_ever IS THIS? ----------------------------------------
if ("group_ever" %in% names(d) && "person_id" %in% names(d)) {
  .ge_sw <- tapply(as.character(d$group_ever), d$person_id,
                   function(x) length(unique(x[!is.na(x)])))
  .ge_n  <- sum(.ge_sw > 1, na.rm = TRUE)
  cat(sprintf(paste0("\n  group_ever regime: %s. It changes value within ",
                     "%s of %s persons.\n"),
              if (.ge_n > 0) "WAVE-VARYING (loader)" else "PERSON-LEVEL (master)",
              format(.ge_n, big.mark = ","), format(length(.ge_sw), big.mark = ",")))
  if (.ge_n > 0) {
    cat("  The never-mothers arm therefore contains every mother-to-be's\n")
    cat("  pre-birth waves and the mothers arm only her post-birth ones, so\n")
    cat("  a mothers-against-never-mothers contrast is partly a before-and-\n")
    cat("  after of the same women. Comparisons BETWEEN the two childless\n")
    cat("  arms are unaffected, since both are contaminated the same way.\n")
  } else {
    cat("  The arms partition persons, so a person appears in exactly one.\n")
    cat("  Note this is the master's definition, which counts a parent via\n")
    cat("  total_children_ever_had as well as ever_parent and is therefore\n")
    cat("  BROADER than max(ever_parent) alone.\n")
  }
  rm(.ge_sw, .ge_n)
}

# --- groups -----------------------------------------------------------
if ("group_ever_life" %in% names(d)) {
  d$group_ever <- d$group_ever_life
  cat("  using group_ever_life: the arms partition persons regardless of\n",
      "  how this script was invoked.\n", sep = "")
}
if (!"group_ever" %in% names(d))
  # Built lifetime, not wave-varying: a fallback that reintroduces the
  # contamination is worse than no fallback, because it looks like data.
  d <- d %>% group_by(person_id) %>%
    mutate(.ep_life = as.integer(max(dplyr::coalesce(ever_parent, 0L),
                                     na.rm = TRUE))) %>%
    ungroup() %>%
    mutate(group_ever = case_when(
      female == 1 & .ep_life == 1 ~ "mothers_ever",
      female == 1 & .ep_life == 0 ~ "never_mothers",
      female == 0 & .ep_life == 1 ~ "fathers_ever",
      TRUE                        ~ "childless_men_ever")) %>%
    select(-.ep_life)
GRP <- c(childless_men_ever = "ChildlessMen", fathers_ever = "Fathers",
         never_mothers = "NeverMothers", mothers_ever = "Mothers")

# =============================================================================
# group_ever is wave-level: it derives from ever_parent, which reads 0 before a
# first birth.
if (all(c("person_id", "female", "ever_parent") %in% names(d))) {
  .pg <- d %>%
    dplyr::group_by(person_id) %>%
    dplyr::summarise(.f = max(female, na.rm = TRUE),
                     .e = max(dplyr::coalesce(ever_parent, 0L), na.rm = TRUE),
                     .groups = "drop") %>%
    dplyr::mutate(group_inpanel = dplyr::case_when(
      .f == 0 & .e == 0 ~ "childless_men_ever",
      .f == 0 & .e == 1 ~ "fathers_ever",
      .f == 1 & .e == 0 ~ "never_mothers",
      TRUE              ~ "mothers_ever")) %>%
    dplyr::select(person_id, group_inpanel)
  d <- dplyr::left_join(d, .pg, by = "person_id")
  .sw <- d %>% dplyr::group_by(person_id) %>%
    dplyr::summarise(nv = dplyr::n_distinct(group_ever), .groups = "drop")
  cat(sprintf(paste0("\n  grouping: %s of %s persons (%.1f%%) change ",
                     "group_ever within the panel.\n  Those are the in-panel ",
                     "first births; they sit in two columns of Table 1.\n"),
              format(sum(.sw$nv > 1), big.mark = ","),
              format(nrow(.sw), big.mark = ","),
              100 * mean(.sw$nv > 1)))
  # If 00compat_cohort_patch.R has been applied, use its assertion rather
  # than trusting the construction above. One line, and it is the line that
  # would have caught the original defect.
  if (exists("assert_person_level", mode = "function"))
    assert_person_level(d, "group_inpanel", context = "Data_section_numbers")
  rm(.pg, .sw)
} else {
  d$group_inpanel <- NA_character_
  cat("\n  person_id/female/ever_parent absent: no person-level grouping.\n")
}

# =============================================================================
# 1. HEADLINE COUNTS
# Years out of the labour force, by group.
if (has("years_not_in_lf", "group_inpanel")) {
  .olf <- tapply(d$years_not_in_lf, d$group_inpanel, mean, na.rm = TRUE)
  .map <- c(mothers_ever = "YearsOlfMothers", never_mothers = "YearsOlfNeverMothers",
            fathers_ever = "YearsOlfFathers", childless_men_ever = "YearsOlfChildlessMen")
  for (.g in intersect(names(.map), names(.olf)))
    if (is.finite(.olf[[.g]]))
      put(.map[[.g]], d2(.olf[[.g]]), paste("mean years out of the labour force,", .g))
  rm(.olf, .map)
}

# THE TRAINING-HOURS DISTRIBUTION, WRITTEN. Online Appendix B.4 types a
# median of 24 hours, p90 90, p99 400 and 2.56 per cent of the mass between
# 240 and 2,000, from an hours figure that was replaced; nothing computes
# them now. Among person-waves with positive hours on this frame.
if (has("total_training_hours_z")) {
  .h <- d$total_training_hours_z
  .h <- .h[is.finite(.h) & .h > 0]
  if (length(.h)) {
    .q <- stats::quantile(.h, c(0.5, 0.9, 0.99), names = FALSE)
    put("HoursMedian", n_fmt(.q[1]), "training hours, median where positive")
    put("HoursPNinety", n_fmt(.q[2]), "training hours, 90th percentile where positive")
    put("HoursPNinetyNine", n_fmt(.q[3]), "training hours, 99th percentile where positive")
    put("HoursTailShare", d1(100 * mean(.h >= 240 & .h <= 2000)),
        "per cent of positive hours between 240 and 2,000")
    rm(.q)
  }
  rm(.h)
}

cat("\n--- headline counts ---\n")
put("PanelRows",    n_fmt(nrow(d)))
put("PanelPersons", n_fmt(n_distinct(d$person_id)))
if ("in_wage_sample" %in% names(d)) {
  w <- filter(d, in_wage_sample == 1)
  put("WageRows",    n_fmt(nrow(w)))
  put("WagePersons", n_fmt(n_distinct(w$person_id)))
}

# The other two frames' counts.
.reg <- function(key) {
  if (!exists("td_has", mode = "function") ||
      !exists("td_get", mode = "function")) return(NULL)
  if (!isTRUE(tryCatch(td_has(key), error = function(e) FALSE))) return(NULL)
  o <- tryCatch(td_get(key), error = function(e) NULL)
  if (is.data.frame(o)) o else NULL
}

.pre <- attr(d, "rows_before_screen")
if (is.null(.pre)) {
  .r <- attr(d, "restrictions")
  if (is.data.frame(.r) && "n_before" %in% names(.r)) .pre <- max(.r$n_before)
}
# PERSONS TOO, and the fallback message names the stamp.
.pre_p <- attr(d, "persons_before_screen")
# NO SCREEN BY DEFAULT.
.sr <- attr(d, "screen_rule")
.no_screen <- identical(.sr, "none")
if (is.numeric(.pre) && length(.pre) == 1 &&
    (.pre > nrow(d) || (.no_screen && .pre == nrow(d)))) {
  put("ExtractRows", n_fmt(.pre),
      if (.no_screen) "the extract, which is the analysis sample (no screen)"
      else "panel before the age-experience screen")
  if (is.numeric(.pre_p) && length(.pre_p) == 1)
    put("ExtractPersons", n_fmt(.pre_p),
        if (.no_screen) "persons in the extract" else "persons before the screen")
  if (.no_screen) {
    .sd_lo <- get0("TD_SAMPLE_LO", ifnotfound = 10)
    .sd_hi <- get0("TD_SAMPLE_HI", ifnotfound = 35)
    if (all(c("age", "experience_years") %in% names(d))) {
      .sd_gap <- suppressWarnings(as.numeric(d$age) -
                                    as.numeric(d$experience_years))
      put("ScreenDropped",
          n_fmt(sum(!is.na(.sd_gap) & (.sd_gap < .sd_lo | .sd_gap > .sd_hi))),
          sprintf(paste0("would be removed by between(age - experience_years,",
                         " %g, %g); not applied"), .sd_lo, .sd_hi))
      rm(.sd_gap)
    }
    rm(.sd_lo, .sd_hi)
  } else {
    put("ScreenDropped", n_fmt(.pre - nrow(d)),
        if (is.null(.sr)) "removed by the screen" else paste("removed by", .sr))
  }
} else {
  cat("  ExtractRows: the pre-screen count is not on this frame. It is\n",
      "  stamped by td_apply_sample_rule() in 00_contract.R, so a frame\n",
      "  that lacks it was not resolved through td_frame() -- most often a\n",
      "  bare readRDS of the panel, which is also unscreened, in which case\n",
      "  PanelRows is the EXTRACT and Section 4 will print one number twice.\n",
      sep = "")
}
rm(.pre_p, .sr, .no_screen)
rm(.pre)

# =============================================================================
# Counts that the data section quotes, written as macros.
.pick_col <- function(...) {
  .c <- c(...)
  .h <- .c[.c %in% names(d)]
  if (length(.h)) .h[1] else NA_character_
}

# --- the conventional 30 to 49 restriction, as a counterfactual -----------
# Section 4 argues the narrower window truncates the horizons the design
# depends on, and prices that argument in rows and persons. Both numbers are
# this frame filtered on age, so neither should be typed.
.agec <- .pick_col("age")
if (!is.na(.agec)) {
  .aw <- d[is.finite(d[[.agec]]) & d[[.agec]] >= 30 & d[[.agec]] <= 49, ,
           drop = FALSE]
  put("AgeWindowRows",    n_fmt(nrow(.aw)),
      "the 30-49 restriction, person-waves retained")
  put("AgeWindowPersons", n_fmt(n_distinct(.aw$person_id)),
      "the 30-49 restriction, individuals retained")
  rm(.aw)
} else {
  cat("  AgeWindowRows: no `age` column on this frame, so the 30-49\n",
      "  counterfactual stays typed in Section 4.\n", sep = "")
}
rm(.agec)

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

  put("LeftCensored", n_fmt(.lc),
      "already parents when first observed; event time undefined")
  put("RosterPersons", n_fmt(.tr + .nt),
      "individuals with a defined event time")

  # THE SHARES BY SEX, WRITTEN RATHER THAN TYPED. Section 4 gives the
  # left-censored as 44.2 per cent of men and 49.6 per cent of women, figures
  # the loader documents in comments and no script writes. Same per-person
  # split as above, so the shares and LeftCensored cannot disagree.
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

  # A PERSON WITH ever_parent MISSING IN EVERY WAVE IS IN NEITHER CELL, so
  # the two macros would not sum to the frame's persons and the identity
  # Section 4 asserts would fail for a reason the page cannot show. Named
  # here rather than absorbed into whichever cell is larger.
  if (.n_ep_na)
    cat("    ", n_fmt(.n_ep_na), " person-wave(s) carry `", .epc,
        "` as NA and are dropped before the split; ",
        n_fmt(n_distinct(d$person_id) - nrow(.per)),
        " person(s) fall out entirely.\n", sep = "")

  rm(.cen, .per, .lc, .tr, .nt, .n_ep_na)
} else {
  cat("  LeftCensored: needs `ever_parent`, `person_id` and `wave`;\n",
      "  missing ",
      paste(setdiff(c("ever_parent", "person_id", "wave"), names(d)),
            collapse = ", "),
      ". Section 4's 9,011 and 10,650 stay typed.\n", sep = "")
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

  # THE OTHER TWO THIRDS OF THE TRIPLE. The paper states a rate among the
  # asked non-employed and an understatement that is the product of the two.
  # Typed separately they can drift apart, and the manuscript's own comment
  # records that happening once already: the superseded 17,514 / 7.9 / 1,390.
  # Computed here the product cannot disagree with its factors.
  if (!is.na(.trc) && any(.ne_asked)) {
    .rate <- mean(suppressWarnings(as.numeric(d[[.trc]]))[.ne_asked],
                  na.rm = TRUE)
    put("AskedNonEmpRate", sprintf("%.1f", 100 * .rate),
        "training rate among non-employed person-waves that WERE asked, %")
    put("ImputationUnderstates", n_fmt(round(.ne_never * .rate)),
        "person-waves the imputed zero understates the non-employed by")
    cat("    rate ", sprintf("%.4f", .rate), " on ", n_fmt(sum(.ne_asked)),
        " asked non-employed; ", n_fmt(.ne_never), " x ",
        sprintf("%.4f", .rate), " = ", n_fmt(round(.ne_never * .rate)),
        "\n", sep = "")
  } else {
    cat("    the rate and the understatement stay typed: ",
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
      ".\n  Section 4.4's 14,466 / 8.0 / 1,159 stay typed.\n", sep = "")
}
rm(.askc, .trc)

# --- the noncash question's asked population ------------------------------
.ncc <- .pick_col("noncash_module_asked")
if (!is.na(.ncc)) {
  .nc <- suppressWarnings(as.numeric(d[[.ncc]]))
  .nc_asked <- sum(!is.na(.nc) & .nc == 1)
  put("NoncashAsked", n_fmt(.nc_asked),
      "person-waves the noncash benefits question was put to")
  cat("  from `", .ncc, "`: asked ", n_fmt(.nc_asked), " of ",
      n_fmt(length(.nc)), " (", sprintf("%.1f", 100 * .nc_asked / length(.nc)),
      "%); not asked ", n_fmt(length(.nc) - .nc_asked), "\n", sep = "")
  if (sum(is.na(.nc)))
    cat("    *** ", n_fmt(sum(is.na(.nc))), " NA in a flag built as\n",
        "    as.integer(!is.na(raw)), which should produce none.\n", sep = "")
  rm(.nc, .nc_asked)
} else {
  cat("  NoncashAsked: no `noncash_module_asked` column, so Section 4's\n",
      "  100,344 stays typed. Do NOT substitute training_module_asked:\n",
      "  it gates a different battery and would be silently wrong.\n", sep = "")
}
rm(.ncc)

# --- the Sun-Abraham post-period ATT on the training item -----------------
.sa <- read_csv_if("cs_post_period_att.csv")
if (!is.null(.sa) && all(c("sex", "outcome", "att", "se") %in% names(.sa))) {
  # EACH ATT AGAINST ITS OWN FRAME. jttpewt_any is fitted on every person-wave,
  # and the panel codes a never-asked non-employed wave as zero, so that arm
  # mixes a measured no with an imputed one and belongs beside T1_uncond at
  # -0.120. jttpewt_emp is NA off the employed rows and belongs beside the
  # employed-only arm at -0.1163, which is Table 1's headline and the estimate
  # Section 7.2 compares.
  .sar <- .sa[.sa$sex == "gap" & .sa$outcome == "jttpewt_emp", ]
  .sau <- .sa[.sa$sex == "gap" & .sa$outcome == "jttpewt_any", ]
  if (nrow(.sar) == 1L) {
    put("SATrainingPostATT", fmt(.sar$att[1], digits = 4),
        "Sun-Abraham ATT over k >= 0, women minus men, employed-only arm")
    put("SATrainingPostSE", fmt_plain(.sar$se[1], digits = 4),
        "its standard error, common weights, the two arms' variances added")
    # THE WEIGHTING SCHEMES BESIDE THE HEADLINE, from the rows
    # CS_event_study.R writes next to the gap row. Online Appendix
    # sec:oa_weights quotes all six, and the methods text quotes the
    # composition term.
    .cw <- function(s) {
      r <- .sa[.sa$sex == s & .sa$outcome == "jttpewt_emp", , drop = FALSE]
      if (nrow(r)) r$att[1] else NA_real_
    }
    if (is.finite(.cw("gap_separate"))) {
      put("SAWeightSep", fmt(.cw("gap_separate"), digits = 4),
          "the headline with each arm on its own weights, the estimator before the revision")
      put("SAWeightAvg", fmt(.cw("gap_average"), digits = 4),
          "the headline on the average of the two arms' weights")
      put("SAWeightMin", fmt(.cw("gap_minimum"), digits = 4),
          "the headline on the smaller of the two cell counts")
      put("SAWeightComp", fmt(.cw("gap_composition"), digits = 4),
          "separate less pooled: the part of the old estimate due to cohort composition")
      put("SASupportDropF", fmt_plain(100 * .cw("support_dropped_women"), 1),
          "percent of mothers' post-birth weight outside common support")
      put("SASupportDropM", fmt_plain(100 * .cw("support_dropped_men"), 1),
          "percent of fathers' post-birth weight outside common support")
    } else {
      cat("  cs_post_period_att.csv has no gap_separate row, so the common-weight\n",
          "  macros stay \\tofill. Run the patched CS_event_study.R.\n", sep = "")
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
    .att <- .sar$att[1]; .ase <- .sar$se[1]
    put("SATrainingPostMDE",
        fmt_plain(if (exists("mde", mode = "function")) mde(.ase) else 2.8016 * .ase, 3),
        "its MDE, 80 percent power at a two-sided 5 percent level")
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
    rm(.pt_registered, .att, .ase, .bf)
    
    
    cat("  Sun-Abraham post-period ATT, employed only: ",
        fmt(.sar$att[1], digits = 4), " (SE ",
        fmt_plain(.sar$se[1], digits = 4),
        ") against Table 1's static -0.1163.\n", sep = "")
    if (nrow(.sau) == 1L) {
      put("SATrainingPostATTUncond", fmt(.sau$att[1], digits = 4),
          "the same on the unconditional frame, to read against T1_uncond")
      put("SATrainingPostSEUncond", fmt_plain(.sau$se[1], digits = 4),
          "its standard error, common weights, the two arms' variances added")
      cat("  unconditional frame: ", fmt(.sau$att[1], digits = 4),
          " against the static -0.120.\n", sep = "")
    }
    cat("    They weight the post-birth horizons differently. Under\n",
        "    homogeneous effects they coincide, and their difference is the\n",
        "    weighting, which is what the objection is about.\n", sep = "")

    # --- THE STATIC COMPARATORS AND THE TWO DERIVED QUANTITIES --------
    .sealp <- file.path(get0("DIR_DESIGNS", ifnotfound = ""),
                        "BLIND_training_estimates.rds")
    .seal <- if (file.exists(.sealp))
      tryCatch(readRDS(.sealp), error = function(e) NULL) else NULL
    .sest <- function(tg) {
      if (is.null(.seal) || !tg %in% names(.seal)) return(NA_real_)
      m <- .seal[[tg]]
      if (!is.matrix(m)) return(NA_real_)
      .c <- grep("^Estimate", colnames(m))
      if (!length(.c)) return(NA_real_)
      unname(m[1, .c[1]])
    }
    .st_emp <- .sest("T1_jttpewt_any_employed")
    .st_unc <- .sest("T1_jttpewt_any_uncond")
    if (is.finite(.st_emp)) {
      put("StaticTrainingATT", fmt(.st_emp, digits = 4),
          "static post_f, employed-only arm, from the sealed estimates")
      .df <- abs(.sar$att[1] - .st_emp)
      put("SAStaticDiff", fmt_plain(.df, digits = 3),
          "Sun-Abraham less static, employed-only, absolute")
      put("SAStaticDiffInSE", fmt_plain(.df / .sar$se[1], digits = 2),
          "that difference in Sun-Abraham standard errors")
      cat("  static employed-only ", fmt(.st_emp, digits = 4), "; difference ",
          fmt_plain(.df, digits = 3), " = ",
          fmt_plain(.df / .sar$se[1], digits = 2), " SE.\n", sep = "")
      rm(.df)
    } else {
      cat("  T1_jttpewt_any_employed is not in the sealed estimates, so\n",
          "  StaticTrainingATT and the two derived macros stay \\tofill.\n",
          sep = "")
    }
    if (is.finite(.st_unc))
      put("StaticTrainingATTUncond", fmt(.st_unc, digits = 3),
          "static post_f, unconditional arm, from the sealed estimates")
    rm(.sealp, .seal, .sest, .st_emp, .st_unc)

# --- couple clustering: the two sex arms are not independent ---
.r8 <- read_csv_if("couple_clustering_summary.csv")
if (!is.null(.r8) && all(c("quantity", "value") %in% names(.r8))) {
  .r8v <- function(q) {
    v <- .r8$value[.r8$quantity == q]
    if (length(v) == 1L) suppressWarnings(as.numeric(v)) else NA_real_
  }
  .ov <- .r8v("overlap_share"); .rc <- .r8v("resid_corr")
  .br <- .r8v("boot_se_ratio_post")
  if (is.finite(.ov))
    put("CoupleOverlapShare", fmt_plain(.ov, digits = 1),
        "per cent of estimation person-waves in clusters holding both sexes")
  if (is.finite(.rc))
    put("PartnerResidCorr", fmt(.rc, digits = 3),
        "within-couple correlation of partners' wage residuals")
  if (is.finite(.br))
    put("BootSERatio", fmt_plain(.br, digits = 3),
        "median bootstrap SE over analytic SE, post-birth horizons")
  cat("  referee 8: overlap ", fmt_plain(.ov, digits = 1), "%, correlation ",
      fmt(.rc, digits = 3), ", SE ratio ", fmt_plain(.br, digits = 3),
      "\n", sep = "")
  if (is.finite(.rc) && .rc < 0)
    cat("    *** THE CORRELATION IS NEGATIVE. The summed variance then\n",
        "        UNDERSTATES the gap's standard error and the paper's\n",
        "        significance claims need re-reading, not restating.\n",
        sep = "")
  rm(.r8v, .ov, .rc, .br)
} else {
  cat("  couple_clustering_summary.csv not found, so the three point-8 macros stay\n",
      "  \\tofill. Run couple_clustering.R.\n", sep = "")
}
rm(.r8)
  } else {
    cat("  cs_post_period_att.csv holds no gap row for jttpewt_emp, so the\n",
        "  Sun-Abraham comparison stays unmade. CS_event_study.R builds that\n",
        "  column from jttpewt_any and `employed`; check both are on its frame.\n",
        sep = "")
  }
  rm(.sar)
  if (exists(".sau")) rm(.sau)
} else {
  cat("  cs_post_period_att.csv not found. Section 7.2's comparison of the\n",
      "  static estimate against the Sun-Abraham post-period average cannot\n",
      "  be made, and the macro report below will list both macros.\n", sep = "")
}
rm(.sa)

# =============================================================================
# --- Numbers from 06_inference.R (inference_summary.csv) ---
.rv <- read_csv_if("inference_summary.csv")
.RV_FMT <- list(
  SATrainingPostN     = function(x) if (is.finite(x)) n_fmt(x) else TOFILL,  # Table 2, n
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
    cat("  *** SADddPreP is below 0.001: write $p < 0.001$ in Section 7.1, not $p = $.\n")
  rm(.rv_stale, .p)
  if (exists(".m")) rm(.m)
  if (exists(".r")) rm(.r)
  if (exists(".w")) rm(.w)
} else if (!is.null(.rv)) {
  cat("  inference_summary.csv has an older layout, so the revision's inference\n",
      "  macros stay \\tofill. Rerun 06_inference.R.\n", sep = "")
} else {
  cat("  inference_summary.csv not found, so the revision's inference macros\n",
      "  stay \\tofill. Run 06_inference.R.\n", sep = "")
}
rm(.rv, .RV_FMT, .rv_why)


# --- 02's outputs: the experience gap credit by sex ---
.gc <- read_csv_if("B_gap_credit_by_sex.csv")
if (!is.null(.gc) && all(c("female", "mean_credit") %in% names(.gc)) &&
    nrow(.gc) == 2L) {
  .m <- .gc$mean_credit[.gc$female == 0][1]
  .w <- .gc$mean_credit[.gc$female == 1][1]
  put("GapCreditMen",   fmt_plain(.m, digits = 4), "mean FTE gap credit, men")
  put("GapCreditWomen", fmt_plain(.w, digits = 4), "mean FTE gap credit, women")
  put("GapCredit",      fmt(.w - .m, digits = 4),
      "women less men, the difference 02 reports")
  cat("  gap credit: men ", fmt_plain(.m, digits = 4), ", women ",
      fmt_plain(.w, digits = 4), ", difference ", fmt(.w - .m, digits = 4),
      "\n", sep = "")
  rm(.m, .w)
} else {
  cat("  B_gap_credit_by_sex.csv absent or not two rows; the gap credit\n",
      "  stays checkable only by string-matching 02's log.\n", sep = "")
}
rm(.gc)

# The interruption headline (E_interruption_headline.csv).
.ih <- read_csv_if("E_interruption_headline.csv")
if (!is.null(.ih) && "female" %in% names(.ih) && nrow(.ih) == 2L) {
  .g <- function(col, fem) if (col %in% names(.ih))
    .ih[[col]][.ih$female == fem][1] else NA_real_
  .pairs <- list(
    c("SpellShareMothers",  "pct_any_spell",        "1",
      "share of mothers with any non-employment spell, %"),
    c("SpellShareFathers",  "pct_any_spell",        "0",
      "share of fathers with any non-employment spell, %"),
    c("NonEmpWavesMothers", "mean_nonemp",          "1",
      "mean waves non-employed, mothers"),
    c("NonEmpWavesFathers", "mean_nonemp",          "0",
      "mean waves non-employed, fathers"),
    c("FTAtReturnMothers",  "pct_ft_at_first_emp",  "1",
      "share full time at first re-employment, mothers, %"),
    c("FTAtReturnFathers",  "pct_ft_at_first_emp",  "0",
      "share full time at first re-employment, fathers, %"))
  for (.p in .pairs) {
    .v <- .g(.p[2], as.integer(.p[3]))
    if (!is.na(.v)) put(.p[1], fmt_plain(.v, digits = 1), .p[4])
  }
  cat("  interruption geometry: any spell ",
      fmt_plain(.g("pct_any_spell", 1), digits = 1), "% of mothers against ",
      fmt_plain(.g("pct_any_spell", 0), digits = 1), "% of fathers\n", sep = "")
  rm(.g, .pairs)
  if (exists(".p")) rm(.p)
  if (exists(".v")) rm(.v)
} else {
  cat("  E_interruption_headline.csv absent or not two rows.\n")
}
rm(.ih)

# =============================================================================
# 2. WAVE-24 MEDIANS
# Reported for the LAST wave rather than pooled, because they are quoted in the
# paper as a plausibility check against published Australian distributions and
# those are published by year.
cat("\n--- wave 24 medians ---\n")
w24 <- filter(d, wave == max(wave, na.rm = TRUE))
.med <- function(v) if (v %in% names(w24))
  stats::median(w24[[v]][is.finite(w24[[v]]) & w24[[v]] > 0], na.rm = TRUE) else NA_real_
mw <- .med(if ("hourly_wage_clean" %in% names(w24)) "hourly_wage_clean" else "hourly_wage")
if (is.finite(mw)) put("MedWageWTwentyFour", dollar(mw, 2), "median real hourly wage")
me <- .med("weekly_earnings")
if (is.finite(me)) put("MedWeeklyWTwentyFour", dollar(me))
# real_annual_income, not annual_earnings: the panel has no column of that
# name. annual_income is coalesce(fy_wages_inc_ss, fy_wages) and
# real_annual_income deflates it to Wave 24 dollars, which is what the
# sentence around this figure claims.
ma <- .med(if ("real_annual_income" %in% names(w24)) "real_annual_income"
           else "annual_income")
if (is.finite(ma)) put("MedAnnualWTwentyFour", dollar(ma),
                       "median real annual income")

# =============================================================================
# 3. THE INTERRUPTION TABLE
# Every cell of Table~\ref{tab:interruption}.
cat("\n--- interruption table ---\n")
.ivars <- c("years_not_in_lf", "years_unemployed", "years_since_education")
if (has(.ivars)) {
  it <- d %>%
    filter(!is.na(group_ever)) %>%
    group_by(group_ever) %>%
    summarise(
      n      = dplyr::n(),
      unemp  = mean(years_unemployed,      na.rm = TRUE),
      olf    = mean(years_not_in_lf,       na.rm = TRUE),
      since  = mean(years_since_education, na.rm = TRUE),
      share  = stats::median(years_not_in_lf / years_since_education, na.rm = TRUE),
      anyolf = 100 * mean(years_not_in_lf > 0, na.rm = TRUE),
      .groups = "drop")
  for (i in seq_len(nrow(it))) {
    g <- GRP[[it$group_ever[i]]]
    if (is.null(g)) next
    put(paste0("Ncw", g),        n_fmt(it$n[i]))
    put(paste0("Unemp", g),      d2(it$unemp[i]))
    put(paste0("Olf", g),        d2(it$olf[i]))
    put(paste0("Since", g),      d2(it$since[i]))
    put(paste0("OlfShare", g),   d3(it$share[i]))
    put(paste0("AnyOlf", g),     d1(it$anyolf[i]))
  }
  
  # ---- the same table on the person-level grouping -----------------------
  # Written under a P suffix, printed beside the wave-level version, and NOT
  # substituted for it. A number already in the manuscript should change
  # because someone decided it should, not because a script was re-run.
  if (!all(is.na(d$group_inpanel))) {
    itp <- d %>%
      dplyr::filter(!is.na(group_inpanel)) %>%
      dplyr::group_by(group_inpanel) %>%
      dplyr::summarise(
        n      = dplyr::n(),
        unemp  = mean(years_unemployed,      na.rm = TRUE),
        olf    = mean(years_not_in_lf,       na.rm = TRUE),
        since  = mean(years_since_education, na.rm = TRUE),
        share  = stats::median(years_not_in_lf / years_since_education, na.rm = TRUE),
        anyolf = 100 * mean(years_not_in_lf > 0, na.rm = TRUE),
        .groups = "drop")
    for (i in seq_len(nrow(itp))) {
      g <- GRP[[itp$group_inpanel[i]]]
      if (is.null(g)) next
      put(paste0("Ncw", g, "P"),      n_fmt(itp$n[i]))
      put(paste0("Unemp", g, "P"),    d2(itp$unemp[i]))
      put(paste0("Olf", g, "P"),      d2(itp$olf[i]))
      put(paste0("Since", g, "P"),    d2(itp$since[i]))
      put(paste0("OlfShare", g, "P"), d3(itp$share[i]))
      put(paste0("AnyOlf", g, "P"),   d1(itp$anyolf[i]))
    }
    .cmp <- merge(
      it  %>% dplyr::rename(grp = group_ever)   %>% dplyr::select(grp, n, olf, since),
      itp %>% dplyr::rename(grp = group_inpanel) %>% dplyr::select(grp, n, olf, since),
      by = "grp", suffixes = c("_wave", "_person"))
    cat("\n  Table 1 on both groupings (n, mean OLF years, mean years since",
        "education):\n")
    print(as.data.frame(.cmp), row.names = FALSE, digits = 4)
    cat("  Wave-level columns are the CURRENT manuscript values. The person\n")
    cat("  columns are what Table 1 would report if the arms were persons.\n")
    .dsince <- with(.cmp, since_person[grp == "never_mothers"] -
                      since_wave[grp == "never_mothers"])
    if (length(.dsince) && is.finite(.dsince))
      cat(sprintf(paste0("  Never-mothers gain %+.2f years of career length ",
                         "under the person-level\n  grouping, which is the ",
                         "size of the contamination in that cell.\n"), .dsince))
    rm(itp, .cmp, .dsince)
  }
} else cat("  interruption columns absent; skipped\n")

# Annual increments, reported by SEX rather than by parenthood because they are
# computed on consecutive wave pairs and the parenthood status can change
# between them.
INCREMENT_MIN <- 0.50

if (has("years_not_in_lf", "years_unemployed", "person_id", "wave")) {
  inc <- d %>% arrange(person_id, wave) %>% group_by(person_id) %>%
    mutate(d_olf   = years_not_in_lf   - dplyr::lag(years_not_in_lf),
           d_unemp = years_unemployed  - dplyr::lag(years_unemployed),
           gap     = wave - dplyr::lag(wave)) %>%
    ungroup() %>% filter(gap == 1)
  
  cat("\n  Increment threshold sensitivity (% with any increase):\n")
  sens <- do.call(rbind, lapply(c(0.01, 0.10, 0.25, 0.50, 0.90), function(th)
    inc %>% group_by(female) %>%
      summarise(threshold = th,
                olf   = 100 * mean(d_olf   > th, na.rm = TRUE),
                unemp = 100 * mean(d_unemp > th, na.rm = TRUE),
                .groups = "drop")))
  print(as.data.frame(sens), row.names = FALSE, digits = 3)
  cat(sprintf("  Using %.2f. A cut below about 0.25 counts rounding as\n",
              INCREMENT_MIN))
  cat("  behaviour: the stock is an annual recall in years.\n")
  cat("\n  The draft table carried 6.7 / 17.0 (OLF) and 4.0 / 3.4\n")
  cat("  (unemployment). If NO row above reproduces those, the difference\n")
  cat("  is not the threshold: check whether the older figures came from\n")
  cat("  the analysis sample rather than the broad one, or from a\n")
  cat("  different increment definition. Do NOT tune INCREMENT_MIN to hit\n")
  cat("  them; pick the defensible cut and report what it gives.\n")
  
  ii <- inc %>% group_by(female) %>%
    summarise(olf   = 100 * mean(d_olf   > INCREMENT_MIN, na.rm = TRUE),
              unemp = 100 * mean(d_unemp > INCREMENT_MIN, na.rm = TRUE),
              .groups = "drop")
  for (i in seq_len(nrow(ii))) {
    sx <- if (ii$female[i] == 1) "Women" else "Men"
    put(paste0("IncOlf", sx),   d1(ii$olf[i]),
        sprintf("annual OLF increment > %.2f yr, %%", INCREMENT_MIN))
    put(paste0("IncUnemp", sx), d1(ii$unemp[i]),
        sprintf("annual unemployment increment > %.2f yr, %%", INCREMENT_MIN))
  }
}

# -----------------------------------------------------------------------------
# Zero increments in the experience history around the birth.
ZERO_INC_LO <- -0.01
ZERO_INC_HI <-  0.10
cat("\n--- zero increments around the birth (Online Appendix A.2) ---\n")
.epz <- .pick_col("ever_parent")
.emz <- .pick_col("employed")
.mtz <- .pick_col("nlf_reason_maternity")
.dpz <- "d_paid" %in% names(d)
if (!is.na(.epz) && !is.na(.emz) && has("person_id", "wave", "female") &&
    (.dpz || has("experience_years"))) {
  # ALL CONTIGUOUS PAIRS FIRST, THEN A DEFINITION. The macros use the one A.2
  # states; the diagnostic below applies three others to the same pairs.
  .zb <- data.frame(person_id = d$person_id, wave = d$wave, female = d$female,
                    ep = d[[.epz]], emp = d[[.emz]],
                    mat = if (!is.na(.mtz)) d[[.mtz]] else NA_real_,
                    stk = if (.dpz) NA_real_ else d$experience_years,
                    dpaid = if (.dpz) d$d_paid else NA_real_)
  .zb <- .zb %>%
    dplyr::arrange(person_id, wave) %>%
    dplyr::group_by(person_id) %>%
    dplyr::mutate(first = ep[1],
                  bw    = if (any(ep %in% 1)) min(wave[ep %in% 1]) else NA_real_,
                  k     = wave - bw,
                  gapw  = wave - dplyr::lag(wave),
                  emp0  = dplyr::lag(emp),
                  mat0  = dplyr::lag(mat),
                  inc   = if (.dpz) dpaid else stk - dplyr::lag(stk)) %>%
    dplyr::ungroup() %>%
    dplyr::filter(first %in% 0, !is.na(bw), gapw %in% 1, is.finite(inc))
  .zi <- .zb[.zb$emp %in% 1 & .zb$emp0 %in% 1, , drop = FALSE]
  .nozi <- function(x) x > ZERO_INC_LO & x <= ZERO_INC_HI
  .tab <- .zi %>% dplyr::filter(k >= -5, k <= 3) %>%
    dplyr::group_by(female, k) %>%
    dplyr::summarise(n = dplyr::n(), no_inc = sum(.nozi(inc)),
                     pct = 100 * mean(.nozi(inc)),
                     pct_exact_zero = 100 * mean(abs(inc) < 0.01),
                     .groups = "drop")
  cat(sprintf("  increment: %s; employed at both of two contiguous waves;\n",
              if (.dpz) "d_paid from the frame" else "change in experience_years"))
  cat(sprintf("  no increment: above %.2f and at most %.2f years (02fte's ~0 bucket)\n",
              ZERO_INC_LO, ZERO_INC_HI))
  print(as.data.frame(dplyr::mutate(.tab, pct = round(pct, 2),
                                    pct_exact_zero = round(pct_exact_zero, 2))),
        row.names = FALSE)
  .shz <- function(f, kk) {
    r <- .tab$pct[.tab$female == f & .tab$k == kk]
    if (length(r) == 1) r else NA_real_
  }
  .pre2 <- c(.shz(0, -2), .shz(0, -1), .shz(1, -2), .shz(1, -1))
  if (all(is.finite(.pre2))) {
    put("ZeroIncPreMin", d1(min(.pre2)),
        "no-increment share, lowest of k = -2 and -1 by sex, per cent")
    put("ZeroIncPreMax", d1(max(.pre2)),
        "no-increment share, highest of k = -2 and -1 by sex, per cent")
  }
  .b0m <- .shz(0, 0); .b0w <- .shz(1, 0); .a1w <- .shz(1, 1)
  if (is.finite(.b0m)) put("ZeroIncBirthMen", d1(.b0m),
                           "no-increment share at the birth wave, men, per cent")
  if (is.finite(.b0w)) put("ZeroIncBirthWomen", d1(.b0w),
                           "no-increment share at the birth wave, women, per cent")
  if (is.finite(.a1w)) put("ZeroIncYearAfterWomen", d1(.a1w),
                           "no-increment share a year after the birth, women, per cent")

  # "NINE TIMES MOTHERS' OWN PRE-BIRTH BASELINE" and "0.5 TO 0.6 PER CENT" do
  # not fit one baseline: 4.0 / 9 is 0.44. The baseline over every pre-birth
  # wave may be the one meant, so both are printed and the macro uses it.
  .bsw <- function(ks) {
    z <- .zi$inc[.zi$female == 1 & .zi$k %in% ks]
    if (length(z)) 100 * mean(.nozi(z)) else NA_real_
  }
  .ball <- .bsw(-99:-1); .btwo <- .bsw(c(-2, -1))
  cat(sprintf("  mothers' pre-birth baseline: %.2f%% over every pre-birth wave, %.2f%% over k = -2 and -1\n",
              .ball, .btwo))
  if (is.finite(.b0w) && is.finite(.ball) && .ball > 0) {
    cat(sprintf("  birth-wave share over those baselines: %.1f and %.1f\n",
                .b0w / .ball, .b0w / .btwo))
    put("ZeroIncBirthRatio", sprintf("%.0f", .b0w / .ball),
        "women's birth-wave share over their share in every pre-birth wave")
  }

  if (is.finite(.b0m) && is.finite(.b0w)) {
    .g0 <- .b0w - .b0m
    put("ZeroIncBirthGap", d1(.g0),
        "women less men at the birth wave, percentage points")
    put("ZeroIncArtifactLow", d3(.g0 / 100 * 0.5),
        "years: the differential times half a year")
    put("ZeroIncArtifactHigh", d3(.g0 / 100 * 1.0),
        "years: the differential times a year")
    # THE GAP IT IS A SHARE OF, READ WHERE THE WAGE PATH READS IT. The same
    # search as .wp_src above, which is removed after the wage path table.
    .csz <- local({
      .res <- if (exists("DIR_RESULTS")) DIR_RESULTS else
        if (exists("PROJ_ROOT")) file.path(PROJ_ROOT, "output", "results") else
          file.path(dirname(OUTDIR), "results")
      cand <- unique(c(if (exists("WAGEPATH_RDS")) WAGEPATH_RDS,
                       file.path(.res, "cs_event_study_results.rds"),
                       file.path(OUTDIR, "cs_event_study_results.rds"),
                       file.path(project_dir, "cs_event_study_results.rds"),
                       file.path(getwd(), "cs_event_study_results.rds")))
      hit <- cand[file.exists(cand)]
      if (length(hit)) hit[1] else NA_character_
    })
    # local(): tryCatch evaluates in this frame, and .r is the wage path's name.
    .egz <- if (!is.na(.csz)) tryCatch(local({
      g <- readRDS(.csz)[["gap experience_years"]]
      if (is.data.frame(g) && all(c("event_time", "gap") %in% names(g)))
        g$gap[g$event_time == 0] else NULL
    }), error = function(e) NULL) else NULL
    if (length(.egz) == 1 && is.finite(.egz) && .egz != 0) {
      cat(sprintf("  [read] cs_event_study_results.rds  from %s\n", dirname(.csz)))
      put("ExpGapBirth", d3(abs(.egz)),
          "experience gap at k = 0, women less men, years, absolute")
      put("ZeroIncArtifactShareLow",
          sprintf("%.0f", 100 * (.g0 / 100 * 0.5) / abs(.egz)),
          "per cent of that gap, at half a year per affected mother")
      put("ZeroIncArtifactShareHigh",
          sprintf("%.0f", 100 * (.g0 / 100 * 1.0) / abs(.egz)),
          "per cent of that gap, at a year per affected mother")
    } else {
      cat("  [missing] 'gap experience_years' at k = 0 in cs_event_study_results.rds;\n",
          "            ExpGapBirth and the two shares of it are not written.\n", sep = "")
    }
    rm(.g0, .csz, .egz)
  }

  .mnz <- function(v) if (all(is.na(v))) NA_real_ else min(v, na.rm = TRUE)
  .mxz <- function(v) if (all(is.na(v))) NA_real_ else max(v, na.rm = TRUE)
  .zvar <- function(sel, lab) {
    z  <- .zb[sel, , drop = FALSE]
    sh <- function(f, kk) {
      x <- z$inc[z$female == f & z$k == kk]
      if (length(x)) 100 * mean(.nozi(x)) else NA_real_
    }
    nn  <- function(f, kk) sum(z$female == f & z$k == kk)
    xb  <- z$inc[z$female == 1 & z$k < 0]
    bsl <- if (length(xb)) 100 * mean(.nozi(xb)) else NA_real_
    pre <- c(sh(0, -2), sh(0, -1), sh(1, -2), sh(1, -1))
    data.frame(definition = lab,
               pre_lo = round(.mnz(pre), 1), pre_hi = round(.mxz(pre), 1),
               men_k0 = round(sh(0, 0), 1), women_k0 = round(sh(1, 0), 1),
               women_k1 = round(sh(1, 1), 1),
               ratio = round(sh(1, 0) / bsl, 1),
               gap_k0 = round(sh(1, 0) - sh(0, 0), 1),
               n_men_k0 = nn(0, 0), n_women_k0 = nn(1, 0),
               stringsAsFactors = FALSE)
  }
  .inL  <- function(e, m) e %in% 1 | m %in% 1
  .vars <- list(.zvar(.zb$emp %in% 1 & .zb$emp0 %in% 1,
                      "employed at both (A.2; the macros)"))
  if (!is.na(.mtz))
    .vars[[length(.vars) + 1]] <-
      .zvar(.inL(.zb$emp, .zb$mat) & .inL(.zb$emp0, .zb$mat0),
            "employed or on maternity leave at both")
  .vars[[length(.vars) + 1]] <- .zvar(.zb$emp0 %in% 1,
                                      "employed at the earlier interview only")
  .vars[[length(.vars) + 1]] <- .zvar(rep(TRUE, nrow(.zb)),
                                      "no employment condition")
  cat("\n  Where the typed figures came from. A.2 typed 0.5 to 0.6 before the\n",
      "  birth, 0.3 (men) and 4.0 (women) at it, 1.0 a year later, nine times\n",
      "  the baseline and a differential of 3.7. The same quantities on four\n",
      "  definitions, for diagnosis only; the macros stay on the first:\n", sep = "")
  print(do.call(rbind, .vars), row.names = FALSE)
  if (is.na(.mtz))
    cat("  nlf_reason_maternity is not on the frame, so the leave definition was not run.\n")
  rm(.mnz, .mxz, .zvar, .inL, .vars)
  rm(.zb, .zi, .nozi, .tab, .shz, .pre2, .b0m, .b0w, .a1w, .bsw, .ball, .btwo)
} else {
  cat("  [missing] ever_parent, employed, person_id, wave, female, or an\n",
      "            increment: the A.2 zero-increment macros are not written.\n", sep = "")
}
rm(.epz, .emz, .mtz, .dpz)

# =============================================================================
# 4. THE SPECIALISATION REGRESSOR
# The mean WITHIN-COUPLE standard deviation, which is the quantity the text
# claims: it says there is variation over time inside a couple, not that
# couples differ from each other.
cat("\n--- specialisation ---\n")
if (has("partner_id", "hours_worked_clean", "female")) {
  cp <- d %>%
    filter(!is.na(partner_id), nzchar(as.character(partner_id)),
           is.finite(hours_worked_clean)) %>%
    mutate(cid = ifelse(as.character(person_id) < as.character(partner_id),
                        paste0(person_id, "_", partner_id),
                        paste0(partner_id, "_", person_id))) %>%
    group_by(cid, wave) %>%
    summarise(hf = sum(hours_worked_clean[female == 1]),
              hm = sum(hours_worked_clean[female == 0]),
              n  = dplyr::n(), .groups = "drop") %>%
    filter(n == 2, hf + hm > 0) %>%
    mutate(S = hf / (hf + hm))
  wsd <- cp %>% group_by(cid) %>% filter(dplyr::n() >= 2) %>%
    summarise(sd = stats::sd(S), .groups = "drop")
  if (nrow(wsd)) put("SctWithinSD", d3(mean(wsd$sd, na.rm = TRUE)),
                     paste0("mean within-couple SD, ", n_fmt(nrow(wsd)), " couples"))
} else cat("  couple columns absent; skipped\n")

# =============================================================================
# 5. THE MOTHERHOOD DEFINITION
# =============================================================================
cat("\n--- motherhood definition ---\n")
# Transition counts, and the validation share against the life-event item.
if (has("ever_parent", "person_id", "wave")) {
  tr <- d %>% arrange(person_id, wave) %>% group_by(person_id) %>%
    summarise(female = dplyr::first(female),
              bw = { dd <- diff(ever_parent)
              i <- which(!is.na(dd) & dd > 0)
              if (length(i)) wave[i[1] + 1] else NA_real_ },
              .groups = "drop") %>% filter(!is.na(bw))
  # NOT EMITTED AS MACROS, and the disagreement is why. This file computes
  # transitions on the whole panel; the master computes them on the analysis
  # sample after the age-experience filter, and gets 1,422 and 1,282 against
  # 1,423 and 1,287 here.
  cat(sprintf("\n  Transitions on the FULL panel: %s motherhood, %s fatherhood.\n",
              n_fmt(sum(tr$female == 1, na.rm = TRUE)),
              n_fmt(sum(tr$female == 0, na.rm = TRUE))))
  cat("  Cross-check only. Quote the MASTER's figures, which are computed\n")
  cat("  on the analysis sample the event study actually uses.\n")
  
  # Validation. event_col() is the right way to reach the birth item; the
  # 00compat guard exists because leprg (pregnancy) fires a wave EARLY and
  # would inflate the two-wave share while deflating the one-wave one.
  bcol <- tryCatch(
    if (exists("event_col", mode = "function"))
      event_col("had_birth_this_wave", site = "make_data_section_numbers.R",
                want = "birth") else NA_character_,
    error = function(e) NA_character_)
  if (!is.na(bcol) && bcol %in% names(d)) {
    ev <- d %>% select(person_id, wave, b = dplyr::all_of(bcol)) %>%
      filter(!is.na(b), b == 1)
    hit <- tr %>% rowwise() %>%
      mutate(same = any(ev$person_id == person_id & ev$wave == bw),
             prev = any(ev$person_id == person_id & ev$wave == bw - 1)) %>%
      ungroup()
    .v_same <- 100 * mean(hit$same)
    .v_two  <- 100 * mean(hit$same | hit$prev)

    # Two sources compute these counts: this file and headline_figures.csv.
    .hf <- read_csv_if("headline_figures.csv")
    .owned <- NULL
    # The writer, pre_analysis_diagnostics.R ITEM 12, emits a wide table:
    # one row per window and sample, with the shares as columns. Take the
    # birth-item columns from the 20-55 rows; they repeat across samples.
    if (!is.null(.hf) &&
        all(c("window", "pct_birth_same", "pct_birth_window") %in% names(.hf))) {
      .w <- .hf[.hf$window == "20-55", , drop = FALSE]
      if (nrow(.w)) {
        .owned <- c(same = as.numeric(.w$pct_birth_same[1]),
                    two  = as.numeric(.w$pct_birth_window[1]))
        .kn <- c("pct_birth_same (20-55)", "pct_birth_window (20-55)")
        cat("  headline_figures columns used: ",
            paste(.kn, collapse = ", "), "\n", sep = "")
      }
      rm(.w)
    }
    .kn <- c(NA_character_, NA_character_)
    if (is.null(.owned) && !is.null(.hf)) {
      .kc <- intersect(c("key", "name", "item", "figure"), names(.hf))[1]
      .vc <- intersect(c("value", "val", "x"), names(.hf))[1]
      if (!is.na(.kc) && !is.na(.vc)) {
        .k <- as.character(.hf[[.kc]])
        .ok <- grepl("valid", .k, ignore.case = TRUE) &
          !grepl("preg|leprg", .k, ignore.case = TRUE)
        .pick <- function(pat) {
          i <- which(.ok & grepl(pat, .k, ignore.case = TRUE))
          if (!length(i)) return(c(NA_real_, NA_character_))
          c(suppressWarnings(as.numeric(.hf[[.vc]][i[1]])), .k[i[1]])
        }
        .a <- .pick("same"); .b <- .pick("two|wide|window")
        .owned <- c(same = as.numeric(.a[1]), two = as.numeric(.b[1]))
        .kn <- c(.a[2], .b[2])
        cat("  headline_figures keys used: ",
            paste(ifelse(is.na(.kn), "none", .kn), collapse = ", "), "\n", sep = "")
        rm(.k, .ok, .pick, .a, .b)
      }
      rm(.kc, .vc)
    }
    if (!is.null(.owned) && all(is.finite(.owned))) {
      .gap <- max(abs(c(.v_same - .owned[["same"]], .v_two - .owned[["two"]])))
      cat(sprintf(paste0("  validation: here %.1f/%.1f, headline_figures ",
                         "%.1f/%.1f, largest gap %.1f points\n"),
                  .v_same, .v_two, .owned[["same"]], .owned[["two"]], .gap))
      # EQUAL GAPS MEAN ONE DENOMINATOR, AND THIS FILE'S VALUES WIN.
      .same_denom <- .gap > 0.5 &&
        abs((.owned[["same"]] - .v_same) - (.owned[["two"]] - .v_two)) < 0.2 &&
        .owned[["same"]] > .v_same
      if (.same_denom) {
        cat(sprintf(paste0("  *** ONE DENOMINATOR, NOT TWO ANSWERS. Both shares",
                           " differ by %.1f points,\n      which is the",
                           " signature of a denominator change rather than a",
                           "\n      different item or a stale build. The",
                           " diagnostic conditions on the\n      life-event",
                           " item being observed; this file does not, and the",
                           "\n      paper's claim is about ALL transitions.",
                           " KEEPING this file's\n      %.1f/%.1f. Report the",
                           " diagnostic's %.1f/%.1f beside them with its\n",
                           "      own denominator named.\n"),
                    .owned[["same"]] - .v_same, .v_same, .v_two,
                    .owned[["same"]], .owned[["two"]]))
      } else {
        if (.gap > 0.5) {
          cat("  *** THESE DISAGREE. The diagnostic is authoritative and its\n",
              "      values are emitted. Before accepting them, check which\n",
              "      item each side resolved: a gap near 13 points on the\n",
              "      same-wave share with the two-wave share ABOVE it is the\n",
              "      pregnancy item, not a stale build.\n", sep = "")
        }
        .v_same <- .owned[["same"]]; .v_two <- .owned[["two"]]
        cat("  emitting the diagnostic's values, from keys above.\n")
      }
      rm(.same_denom)
    } else {
      cat("  validation: headline_figures.csv unavailable or missing the\n",
          "  two keys, so the values below are this file's own and are\n",
          "  NOT cross-checked against the diagnostic that owns them.\n",
          sep = "")
    }
    put("ValidTwoWave", pct(.v_two),
        "transition coincides with a reported birth, two-wave window")
    put("ValidSameWave", pct(.v_same), "same wave only")
    put("ValidWindowGain", pct(.v_two - .v_same),
        "what widening the window buys on the birth item; footnote 5")
    rm(.v_same, .v_two, .hf, .owned, .kn)
  } else cat("  birth event column unavailable; validation skipped\n")
}

# Contamination: women who look childless on a current-children definition but
# are ever-parents on the absorbing one.
.PRE_LEVELS <- c("never_mothers", "pre_mothers", "post_mothers")
if ("group_3way_women" %in% names(d) && "female" %in% names(d)) {
  .w <- d %>% filter(female == 1, !is.na(group_3way_women))
  .look_childless <- .w$group_3way_women %in% .PRE_LEVELS
  if (sum(.look_childless))
    put("ContaminationTwentyFifty",
        pct(100 * mean(.w$group_3way_women[.look_childless] == "post_mothers")),
        "post-mothers among women who look childless, 20-55")
  if ("age" %in% names(.w)) {
    .wn <- .w %>% filter(age >= 30, age <= 49)
    .lc <- .wn$group_3way_women %in% .PRE_LEVELS
    if (sum(.lc) > 100)
      put("ContaminationThirtyFortyNine",
          pct(100 * mean(.wn$group_3way_women[.lc] == "post_mothers")),
          "same, ages 30-49")
  }
  cat(sprintf("  denominator: %s women's person-waves that look childless",
              n_fmt(sum(.look_childless))))
  cat(sprintf(" (%s post)\n",
              n_fmt(sum(.w$group_3way_women[.look_childless] == "post_mothers"))))
  rm(.w, .look_childless)
}
rm(.PRE_LEVELS)

# =============================================================================
# 6. FRAMES AND PRE-MOTHER COUNTS
# The broad and wage frames, and the PreMother macros.

cat("\n--- descriptive table ---\n")

# Which women's split the panel carries.

.use4L <- "group_4way_women_life" %in% names(d)
.use3  <- "group_3way_women" %in% names(d)
if (!.use4L && .use3)
  cat("  group_4way_women_life absent; Table 1 falls back to the\n",
      "  wave-varying three-way split. Its never-mother column will\n",
      "  contain future mothers' pre-birth waves and Section 4.7 reads\n",
      "  that column.\n", sep = "")

.broad <- d %>% filter(!is.na(group_ever))
.wagef <- if ("in_wage_sample" %in% names(.broad))
  .broad %>% filter(in_wage_sample == 1) else .broad
cat(sprintf("  broad frame: %s person-waves, %s persons\n",
            n_fmt(nrow(.broad)), n_fmt(dplyr::n_distinct(.broad$person_id))))
cat(sprintf("  wage frame : %s person-waves, %s persons\n",
            n_fmt(nrow(.wagef)), n_fmt(dplyr::n_distinct(.wagef$person_id))))

# WHERE THE POST-MOTHERS GO, TIER BY TIER. This is the number that decides
# whether the companion belongs on the broad frame or on employment alone,
# and it should be read off a run rather than assumed.
if (.use3) {
  .pm_b <- sum(.broad$group_3way_women == "post_mothers", na.rm = TRUE)
  .pm_w <- sum(.wagef$group_3way_women == "post_mothers", na.rm = TRUE)
  .pm_e <- if ("employed" %in% names(.broad))
    sum(.broad$group_3way_women == "post_mothers" & .broad$employed == 1,
        na.rm = TRUE) else NA_integer_
  cat(sprintf("  post-mother person-waves: %s broad", n_fmt(.pm_b)))
  if (!is.na(.pm_e)) cat(sprintf(", %s employed", n_fmt(.pm_e)))
  cat(sprintf(", %s in the wage sample\n", n_fmt(.pm_w)))
  cat("  If the employed count is close to the broad one, the companion\n")
  cat("  could sit on employment instead and keep one denominator.\n")
  rm(.pm_b, .pm_w, .pm_e)
}

# The two splits, crosstabbed rather than inferred.
if (.use4L && .use3) {
  .xw <- .broad[.broad$female == 1, , drop = FALSE]

  # THE PRE-BIRTH WAVES IN THE LOADER'S NEVER-MOTHER LEVEL, WRITTEN. Online
  # Appendix C.3 types 6,245 person-waves across 1,423 women, a count taken
  # on the 4 September panel; the figure log of 24 September implies 6,242.
  # They are the off-diagonal cell of the crosstab printed below.
  .pre <- .xw[.xw$group_4way_women_life %in% "pre_mothers", , drop = FALSE]
  # COUNT THE POOLED LEVEL, WHATEVER RAN FIRST.
  .nm_loader <- sum(.xw$group_3way_women %in% c("never_mothers", "pre_mothers"))
  put("PreMotherWaves", n_fmt(nrow(.pre)),
      "future mothers' pre-birth waves in the never-mother level, broad frame")
  put("PreMotherPersons", n_fmt(dplyr::n_distinct(.pre$person_id)),
      "women contributing those waves")
  if (.nm_loader > 0)
    put("PreMotherShareOfNever", d1(100 * nrow(.pre) / .nm_loader),
        "per cent of the loader's never-mother level")
  rm(.pre, .nm_loader)
  cat("\n  Women on the broad frame: wave-varying split (rows) against the\n")
  cat("  lifetime split (columns).\n")
  print(table(wave_varying = as.character(.xw$group_3way_women),
              lifetime     = as.character(.xw$group_4way_women_life),
              useNA = "ifany"))
  cat("  The two post-mother categories are the same condition. The only\n")
  cat("  cell that should move is never/pre.\n")
  rm(.xw)
}

# =============================================================================
# FEE CONTRIBUTIONS AND THE A5 CONSTANTS, as macros.
# =============================================================================
cat("\n--- fee contributions and the A5 constants ---\n")

# THE SHARES BY SEX ARE WEIGHTED AVERAGES OF 03b's FOUR GROUPS. T3c writes n
# and pct_contributed for childless men, fathers, never-mothers and mothers.
# A share over person-waves pools exactly when weighted by n, so the sex and
# overall shares need no rerun of 03b. The file rounds each share to two
# decimals, so the pooled figures are good to about 0.01 points.
.fcz <- read_csv_if("T3c_fee_level_by_group.csv")
if (!is.null(.fcz) && all(c("grp4", "n", "pct_contributed") %in% names(.fcz))) {
  .fcz_share <- function(g) {
    r <- .fcz[.fcz$grp4 %in% g, , drop = FALSE]
    if (nrow(r) != length(g) || sum(r$n) == 0) return(NA_real_)
    sum(r$n * r$pct_contributed) / sum(r$n)
  }
  .fcz_all <- .fcz_share(c("childless_men", "fathers", "never_mothers", "mothers"))
  .fcz_men <- .fcz_share(c("childless_men", "fathers"))
  .fcz_wom <- .fcz_share(c("never_mothers", "mothers"))
  print(.fcz, row.names = FALSE)
  if (is.finite(.fcz_all))
    put("FeeContribAll", d1(.fcz_all),
        "per cent of employed trainees who contributed, 03b event sample")
  if (is.finite(.fcz_men))
    put("FeeContribMen", d1(.fcz_men), "the same, men")
  if (is.finite(.fcz_wom))
    put("FeeContribWomen", d1(.fcz_wom), "the same, women")
  if (!all(is.finite(c(.fcz_all, .fcz_men, .fcz_wom))))
    cat("  *** a group is missing from T3c_fee_level_by_group.csv, so at least\n",
        "      one pooled share is not written.\n", sep = "")
  rm(.fcz_share, .fcz_all, .fcz_men, .fcz_wom)
} else {
  cat("  T3c_fee_level_by_group.csv is missing or lacks grp4, n and\n",
      "  pct_contributed: the fee-share macros are not written.\n", sep = "")
}
rm(.fcz)

# THE A5 CONSTANTS ARE MASTER's b1, IN THE TABLE'S UNITS.
.a5z <- read_csv_if("A5_crosspartial_coefs.csv")
if (!is.null(.a5z) && all(c("sex", "centre", "b1") %in% names(.a5z)) &&
    all(c("men", "women") %in% .a5z$sex)) {
  .bmz <- .a5z$b1[.a5z$sex == "men"][1]
  .bwz <- .a5z$b1[.a5z$sex == "women"][1]
  .sgz <- function(x) sprintf("$%+.4f$", x)
  put("LinConstMen", .sgz(100 * .bmz),
      "A5 cross-partial at men's own mean experience, percentage points")
  put("LinConstWomen", .sgz(100 * .bwz),
      "A5 cross-partial at women's own mean experience, percentage points")
  put("LinConstDiff", .sgz(100 * (.bwz - .bmz)),
      "women less men, percentage points")
  put("ExpMeanMen", d1(.a5z$centre[.a5z$sex == "men"][1]),
      "men's mean experience, years, the A5 centre")
  put("ExpMeanWomen", d1(.a5z$centre[.a5z$sex == "women"][1]),
      "women's mean experience, years, the A5 centre")
  rm(.bmz, .bwz, .sgz)
} else {
  cat("  A5_crosspartial_coefs.csv is missing or lacks sex, centre and b1:\n",
      "  the A5 macros are not written.\n", sep = "")
}
rm(.a5z)

# =============================================================================
# THE CONVENTIONAL 30-49 WINDOW, FROM robust_30_49.R, as macros.
# =============================================================================
cat("\n--- the conventional 30-49 window ---\n")
# "paid-time", as the paper says.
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
  for (.a in c("sa", "att", "emp", "own", "ddd", "wage")) {
    .nm <- switch(.a, sa = "SA", att = "Att", emp = "Emp", own = "Own", ddd = "Ddd", wage = "Wage")
    .dg <- if (.a %in% c("own", "sa")) 4 else 3
    put(paste0("AgeWindow", .nm), fmt(.agw_get(.a, "estimate"), .dg),
        paste("30-49 window,", .AGW_ARMS[[.a]]))
    put(paste0("AgeWindow", .nm, "SE"), fmt_plain(.agw_get(.a, "se"), .dg),
        "its standard error")
  }
  put("AgeWindowWageP", fmt_p(.agw_get("wage", "p")),
      "30-49 window, p-value of the wage contrast")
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
# Each arm's joint test of the Sun-Abraham leads (\SAMothersPreP,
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
        "      R1rec.all.E2.2pp4.5pp8.leads_p_", .s, ". Rerun 05 with RR_BLOCKS = R1,R16\n",
        "      after apply_05_arm_leads.R. The red rule stays.\n", sep = "")
    next
  }
  put(.nm, if (.v < 0.001) "<0.001" else fmt_plain(.v, 3),
      paste0(if (.s == "women") "mothers' leads against never-mothers" else
               "fathers' leads against childless men", ", joint p, k = -8 to -2 (05 R1, all, E2)"))
  if (.s == "women")
    cat(sprintf("      mothers' p is %.5f, %s 0.05%s\n", .v, if (.v < 0.05) "below" else "at or above",
                if (.v >= 0.05) ": soften 'shows a pre-birth trend' (Section 7.3) and its three echoes" else ""))
}
rm(.alp, .alp_get, .s, .nm, .v)
if (exists(".agw_f")) rm(.agw_f)
if (exists(".agw_w")) rm(.agw_w)
# =============================================================================
# THE EXPERIENCE SCREEN, WITH AND WITHOUT, from screen_audit.R, as macros.
# =============================================================================
cat("\n--- the experience screen, with and without ---\n")
.scr <- read_csv_if("screen_audit_sa.csv")
.scr_cols <- c("outcome", "label", "weights", "with_screen", "with_se",
               "without_screen", "without_se", "change", "change_in_se",
               "reproduced", "rule_in_force")
.scr_ok <- FALSE
if (!is.null(.scr) && !all(.scr_cols %in% names(.scr))) {
  cat("  *** screen_audit_sa.csv lacks: ",
      paste(setdiff(.scr_cols, names(.scr)), collapse = ", "),
      ". Run the current screen_audit.R. Macros not written.\n", sep = "")
} else if (!is.null(.scr)) {
  .scr <- .scr[.scr$weights == "common", , drop = FALSE]
  .scr_rule <- unique(as.character(.scr$rule_in_force))
  .scr_head <- .scr[.scr$outcome == "jttpewt_emp", , drop = FALSE]
  .cs <- read_csv_if("cs_post_period_att.csv")
  .cs_head <- NA_real_
  if (!is.null(.cs) && all(c("sex", "outcome", "att") %in% names(.cs))) {
    .h <- .cs$att[.cs$sex == "gap" & .cs$outcome == "jttpewt_emp"]
    if (length(.h) == 1L) .cs_head <- .h[1]
  }
  if (nrow(.scr) != 6L) {
    cat("  *** screen_audit_sa.csv has ", nrow(.scr), " common-weight row(s),",
        " not six. Macros not written.\n", sep = "")
  } else if (any(tolower(.scr_rule) == "screen")) {
    cat("  *** screen_audit_sa.csv was written under the screen (rule_in_force",
        " = screen),\n      the sensitivity run. It cannot describe the paper,",
        " so the\n      macros are \\tofill until screen_audit.R runs",
        " under the paper's rule.\n", sep = "")
  } else if (!all(.scr$reproduced %in% TRUE)) {
    cat("  *** screen_audit_sa.csv: ", sum(!.scr$reproduced %in% TRUE),
        " row(s) did not reproduce the published value. Macros not",
        " written.\n", sep = "")
  } else if (!nrow(.scr_head) || !is.finite(.cs_head) ||
             abs(.scr_head$without_screen[1] - .cs_head) > 5e-5) {
    cat(sprintf(paste0("  *** the headline without the screen is %s in screen_audit_sa.csv",
                       " and %s in\n      cs_post_period_att.csv. They are not one run.",
                       " Macros not written.\n"),
                if (nrow(.scr_head)) sprintf("%.5f", .scr_head$without_screen[1]) else "absent",
                if (is.finite(.cs_head)) sprintf("%.5f", .cs_head) else "absent"))
  } else .scr_ok <- TRUE
  rm(.scr_rule, .scr_head, .cs, .cs_head)
  if (exists(".h")) rm(.h)
}

if (.scr_ok) {
  .sh <- .scr[.scr$outcome == "jttpewt_emp", ][1, ]
  put("ScreenSAWith", fmt(.sh$with_screen, 4),
      "headline Sun-Abraham average with the screen, common weights")
  put("ScreenSAWithSE", fmt_plain(.sh$with_se, 4), "its standard error")
  put("ScreenSAShiftSE", fmt_plain(abs(.sh$change_in_se), 2),
      "the headline's change without the screen, in its SE with it")
  .mx <- which.max(abs(.scr$change_in_se))
  put("ScreenSAMaxShiftSE", fmt_plain(abs(.scr$change_in_se[.mx]), 2),
      paste0("largest change of the six averages, in SE (", .scr$outcome[.mx], ")"))
  rm(.sh, .mx)
}
rm(.scr, .scr_cols, .scr_ok)


# =============================================================================
# 6. WHAT DID NOT GENERATE
# A macro that fails to appear is invisible at compile time: \newcommand is
# simply absent and the .tex errors on an undefined control sequence a hundred
# lines away from the cause.
WANTED <- c("PanelRows", "PanelPersons", "WageRows", "WagePersons",
            "MedWageWTwentyFour", "MedWeeklyWTwentyFour", "MedAnnualWTwentyFour",
            "SctWithinSD", "ValidTwoWave", "ValidSameWave",
            "ContaminationTwentyFifty", "ContaminationThirtyFortyNine")
.missing <- setdiff(WANTED, ls(defs))
if (length(.missing)) {
  cat("\n  NOT GENERATED: ", paste(.missing, collapse = ", "), "\n", sep = "")
  cat("  Each needs a column this panel does not carry under the name\n")
  cat("  tried. Check the loader select before assuming the quantity is\n")
  cat("  unavailable: the aim battery and educ_years were both present on\n")
  cat("  analysis_sample and absent from a narrower file.\n")
  for (m in .missing) {
    hint <- switch(m,
                   MedAnnualWTwentyFour = "needs annual_earnings",
                   ValidTwoWave  = , ValidSameWave =
                     "needs the birth event column via event_col(); 00compat must be sourced",
                   ContaminationTwentyFifty = ,
                   ContaminationThirtyFortyNine =
                     "needs num_own_resident_children or total_own_children, and age",
                   "")
    if (nzchar(hint)) cat("    ", m, ": ", hint, "\n", sep = "")
  }
}

# =============================================================================
# 7. WRITE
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

# EVERY MACRO THE MANUSCRIPT USES MUST BE DEFINED, OR THE BUILD STOPS DEAD.
.man <- get0("MANUSCRIPT", ifnotfound = NA_character_)
if (is.na(.man)) .man <- get0("PT_MANUSCRIPT", ifnotfound = NA_character_)
if (is.na(.man)) {
  # dirname(dirname(OUT)) is output/, and the manuscript is not under it, so
  # this only ever resolved when something else in the session had bound
  # MANUSCRIPT. Search from the root instead.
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
  .gap <- setdiff(.use, c(nm, .defd))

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
    # here are those that look like the pipeline's own.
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
      cat("      Each now falls back to \\tofill, so the build completes and\n",
          "      the gap shows as a red rule instead of halting at the first\n",
          "      one. Then find the guard that skipped it. On 6 September\n",
          "      \\WageRows went missing because the block that writes it is\n",
          "      conditional on in_wage_sample being on the panel, and nothing\n",
          "      said so when it was not: a data problem wearing a LaTeX\n",
          "      error, and LaTeX cannot tell you which script owes it.\n",
          sep = "")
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
  # NO SILENT SKIP. This block is the only thing standing between a macro a
  # guard quietly declined to write and LaTeX halting on it, so a run where
  # it does not execute has to say so louder than a run where it finds
  # nothing missing.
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
cat("Add \\input{data_section_numbers} to the preamble, then replace each\n")
cat("\\refresh{...} in data_section.tex with the matching macro.\n")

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
# DID EVERY FRAGMENT ACTUALLY ARRIVE, AND IS IT THIS BUILD. sync_paper()
# withholds any fragment containing \\tofill, which is the right behaviour and
# has a consequence nothing was reporting: a withheld fragment leaves the
# PREVIOUS build sitting in the paper folder, and the manuscript compiles
# against it without complaint.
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
    cat("  *** STALE IS TESTED FIRST, on content. A fragment whose bytes differ
      from the paper's copy is stale whether or not its builder ran this
      session, and that is the one that reaches the compiled page.
  *** A NOT REBUILT row means that fragment's builder did not\n",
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
    # the v8 draft includes most tables through
    # \safeinput{tables/...}{fallback}, which counts as an input here.
    inp  <- grepl(paste0("\\\\(safe)?input\\{tables/", stem, "\\}"), .src, fixed = FALSE)
    fl   <- .nm(.lab1(frag))
    # The manuscript's label for a body-only fragment is the one in the
    # float that inputs it: take the last label before the \input.
    ml <- NA_character_
    i  <- regexpr(paste0("\\\\(safe)?input\\{tables/", stem, "\\}"), .src)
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
  # the two macro files hold no table, so they need no
  # label; v8 inputs them through \safeinput, which the audit now sees.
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
        "      retired script. A typed table is the defect tab_t2_profile was.\n",
        sep = "")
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

