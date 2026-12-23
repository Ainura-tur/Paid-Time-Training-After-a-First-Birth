# =============================================================================
# paper_numbers.R: the registry of the numbers the text quotes. Each stage
# registers its numbers where it computes them, as keyed csv files;
# paper_tables.R writes them to paper_numbers.tex, which the manuscript reads
# through \pn{key}.
# =============================================================================

suppressPackageStartupMessages(library(dplyr))

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

# The registry folder is anchored to the project root, so every script finds the
# same folder whatever its working directory.
if (!exists("PN_DIR"))
  PN_DIR <- file.path(if (exists("PROJ_ROOT") && is.character(PROJ_ROOT) && dir.exists(PROJ_ROOT))
                        PROJ_ROOT else getwd(), "output", "numbers")
# The derived numbers live beside this file, in the project root.
if (!exists("PN_DERIVED"))
  PN_DERIVED <- file.path(dirname(dirname(PN_DIR)), "paper_numbers_derived.R")
.PN <- new.env()

# ---- Opening files ---------------------------------------------------------------
# Every read and write goes through .pn_io(), so a failure names the file and
# says why: not there, or there but locked. On Windows, Excel locks a CSV for
# as long as it is open, and R can then neither read nor replace it; an
# editor holding a .tex file open does not lock it.
.pn_io <- function(expr, f, mode = c("read", "write")) {
  mode <- match.arg(mode); why <- ""
  withCallingHandlers(
    tryCatch(expr, error = function(e) {
      full <- normalizePath(f, winslash = "/", mustWork = FALSE)
      detail <- if (nzchar(why)) why else conditionMessage(e)
      msg <- if (mode == "read" && !file.exists(f))
        sprintf("Cannot read %s: no such file (looked from %s). Save it there or give the full path.",
                full, normalizePath(getwd(), winslash = "/"))
      else if (dir.exists(f)) sprintf("Cannot %s %s: it is a folder, not a file.", mode, full)
      else sprintf("Cannot %s %s: the file exists but is locked. If it is open in Excel or another program, close it and run again. (R: %s)",
                   mode, full, detail)
      stop(msg, call. = FALSE)
    }),
    warning = function(w) if (grepl("cannot open|not a regular file", conditionMessage(w))) {
      why <<- conditionMessage(w); invokeRestart("muffleWarning")
    })
}
# The content tag paper_tables.R stamps on every fragment it builds (its
# .content_tag()), computed the same way, so its fragment audit can tell a
# current copy of paper_numbers.tex from a stale one.
.pn_content_tag <- function(x) {
  z <- utf8ToInt(paste(x, collapse = "\n"))
  sprintf("%08x", as.integer(sum(as.numeric(z) * seq_along(z)) %% 2^31))
}
.pn_read_csv    <- function(f, ...) .pn_io(utils::read.csv(f, ...), f, "read")
.pn_write_csv   <- function(x, f, ...) .pn_io(utils::write.csv(x, f, ...), f, "write")
.pn_write_lines <- function(x, f, ...) .pn_io(writeLines(x, f, ...), f, "write")

# ---- Registering -----------------------------------------------------------------

# Start a script's registry. Everything registered after this belongs to it.
pn_begin <- function(script, build_tag = NA_character_) {
  .PN$script <- script
  .PN$build_tag <- if (is.null(build_tag)) NA_character_ else as.character(build_tag)
  .PN$rows <- list()
  invisible(TRUE)
}

# Keys hold letters, digits, dots and underscores; anything else becomes _.
pn_key <- function(x) gsub("^_+|_+$", "", gsub("[^A-Za-z0-9._]+", "_", x))

# A row label made into a key part: operators become letters (k>=2 -> kge2,
# -8 -> m8), so labels that differ only in an operator stay apart.
pn_idval <- function(x) {
  x <- as.character(x)
  for (p in list(c(">=", "ge"), c("<=", "le"), c(">", "gt"), c("<", "lt"), c("=", "eq"), c("+", "plus")))
    x <- gsub(p[1], p[2], x, fixed = TRUE)
  x <- gsub("(?<![A-Za-z0-9])-(?=[0-9])", "m", x, perl = TRUE)
  gsub("\\.", "p", pn_key(x))
}

# The printed form, in TeX that works in text and in math alike.
pn_text <- function(value, digits, sign = FALSE, money = FALSE) {
  s <- formatC(abs(value), format = "f", digits = digits, big.mark = ",")
  s <- gsub(",", "{,}", s, fixed = TRUE)                 # a comma, not a math separator
  if (money) s <- paste0("\\$", s)
  lead <- if (value < 0 && round(abs(value), digits) > 0) "-" else if (sign && value > 0) "+" else ""
  paste0("\\ensuremath{", lead, s, "}")
}

# Register one number. value is what the script computed; scale turns a
# fraction into a percentage (scale = 100). words, if given, is printed
# instead of the number, so a phrase such as "about a third" is tied to the
# value it describes; check_words() below keeps the two consistent.
pn_register <- function(key, value, digits = 3L, scale = 1, sign = FALSE, money = FALSE,
                        words = NULL, note = "") {
  if (is.null(.PN$script)) stop("Call pn_begin() before pn_register().", call. = FALSE)
  if (!identical(key, pn_key(key))) stop("Key '", key, "' may hold only letters, digits, dots and underscores.", call. = FALSE)
  if (length(value) != 1 || !is.numeric(value) || is.na(value))
    stop("Key '", key, "': value must be one number, not NA.", call. = FALSE)
  v <- value * scale
  txt <- if (is.null(words)) pn_text(v, digits, sign, money) else words
  txt_abs <- if (is.null(words)) pn_text(abs(v), digits, FALSE, money) else NA_character_
  if (key %in% names(.PN$rows)) warning("Key '", key, "' registered twice in ", .PN$script, "; the later value is kept.", call. = FALSE)
  .PN$rows[[key]] <- data.frame(key = key, value = v, digits = digits, text = txt, text_abs = txt_abs,
                                script = .PN$script,
                                build_tag = .PN$build_tag, written = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                                note = note, stringsAsFactors = FALSE)
  invisible(txt)
}

# Register a whole results table as its own part of the registry, written at
# once to <PN_DIR>/<script>__<part>.csv. Identifying columns are the text
# columns plus whole-number columns named like event time (k, horizon, ...);
# the other numeric columns are values.
pn_register_csv <- function(df, prefix, part, script, build_tag = NA_character_,
                            id = NULL, digits = NULL, default_digits = 3L) {
  df <- as.data.frame(df)
  if (!nrow(df)) return(invisible(0L))
  idish <- function(nm, v) !is.numeric(v) ||
    (grepl("^(k|k_lo|k_hi|event_time|horizon|wave|year|window_lo|window_hi|lo_k|hi_k)$", nm) &&
       all(is.na(v) | v == round(v)))
  if (is.null(id)) id <- names(df)[vapply(names(df), function(n) idish(n, df[[n]]), logical(1))]
  vals <- setdiff(names(df)[vapply(df, is.numeric, logical(1))], id)
  dig <- function(col) {
    if (!is.null(digits) && col %in% names(digits)) return(as.integer(digits[[col]]))
    if (grepl("^(n|n_[a-z_]+|count|persons|rows|obs|nobs|n_obs|n_persons|n_ok|reps|b)$", col)) return(0L)
    as.integer(default_digits)
  }
  stem <- if (length(id)) apply(df[, id, drop = FALSE], 1, function(r) paste(c(prefix, pn_idval(r)), collapse = ".")) else
    paste0(prefix, ".r", seq_len(nrow(df)))
  dup <- duplicated(stem) | duplicated(stem, fromLast = TRUE)
  if (any(dup)) {                           # rows the labels do not tell apart
    stem[dup] <- paste0(stem[dup], ".r", seq_len(nrow(df))[dup])
    warning(part, ": ", sum(dup), " row(s) share labels; their keys carry the row number.", call. = FALSE)
  }
  bt <- if (is.null(build_tag)) NA_character_ else as.character(build_tag)
  when <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  out <- list()
  for (col in vals) {
    v <- df[[col]]; ok <- !is.na(v) & is.finite(v)
    if (!any(ok)) next
    d <- dig(col)
    out[[col]] <- data.frame(key = paste(stem[ok], pn_key(col), sep = "."), value = v[ok], digits = d,
                             text = vapply(v[ok], pn_text, "", digits = d),
                             text_abs = vapply(abs(v[ok]), pn_text, "", digits = d),
                             script = script, build_tag = bt, written = when,
                             note = paste0(part, ", row ", which(ok), ", ", col), stringsAsFactors = FALSE)
  }
  reg <- bind_rows(out)
  dir.create(PN_DIR, showWarnings = FALSE, recursive = TRUE)
  f <- file.path(PN_DIR, paste0(sub("\\.[Rr]$", "", script), "__", pn_key(part), ".csv"))
  .pn_write_csv(reg, f, row.names = FALSE)
  cat(sprintf("  paper numbers: %d key(s) from %s registered as %s\n", nrow(reg), part, basename(f)))
  invisible(nrow(reg))
}

# Words that describe a number are checked against it: the phrase must be one
# the table allows for the value, or the script stops.
check_words <- function(value, words, table = list("about a quarter" = c(0.20, 0.30),
                                                   "about a third"   = c(0.28, 0.38),
                                                   "about half"      = c(0.45, 0.55))) {
  if (!words %in% names(table)) stop("No range defined for '", words, "'.", call. = FALSE)
  rg <- table[[words]]
  if (value < rg[1] || value > rg[2])
    {
      # On the synthetic panel no value is the paper's, so a phrase written for the
      # paper cannot describe it. run_all.R sets SYNTHETIC_DATA, and for that run
      # alone the mismatch is a warning. On real data the check stops.
      .cw_msg <- sprintf("'%s' does not describe %.3f (allowed %.2f to %.2f).",
                         words, value, rg[1], rg[2])
      if (isTRUE(get0("SYNTHETIC_DATA", ifnotfound = FALSE))) {
        warning(.cw_msg, " Synthetic data: reported, not enforced.", call. = FALSE)
        return(invisible(words))
      }
      stop(.cw_msg, call. = FALSE)
    }
  invisible(words)
}

# Write this script's registry, replacing its previous one, so a number the
# script no longer registers disappears from the paper's macro file.
pn_flush <- function() {
  if (is.null(.PN$script)) stop("Call pn_begin() first.", call. = FALSE)
  dir.create(PN_DIR, showWarnings = FALSE, recursive = TRUE)
  f <- file.path(PN_DIR, paste0(sub("\\.[Rr]$", "", .PN$script), ".csv"))
  if (!length(.PN$rows)) {                  # nothing registered: leave no stale registry behind
    if (file.exists(f)) file.remove(f)
    cat(sprintf("  paper numbers: %s registered nothing\n", .PN$script)); return(invisible(NULL))
  }
  rows <- bind_rows(.PN$rows)
  .pn_write_csv(rows, f, row.names = FALSE)
  cat(sprintf("  paper numbers: %d key(s) from %s written to %s\n", nrow(rows), .PN$script, f))
  invisible(f)
}

# ---- Derived numbers -------------------------------------------------------------
# Declared in PN_DERIVED (paper_numbers_derived.R), one call each. The formula
# names registered keys, or derived keys declared above it; words may be a
# phrase that check_words() must accept for the value, or a function of the
# value that returns the text.
# A derived key whose inputs are not registered is skipped with a message, and the
# paper prints a red rule where a missing key stands.
pn_derive <- function(key, formula, digits = 3L, scale = 1, sign = FALSE, money = FALSE,
                      words = NULL, note = "") {
  if (!identical(key, pn_key(key)))
    stop("Derived key '", key, "' may hold only letters, digits, dots and underscores.", call. = FALSE)
  if (!inherits(formula, "formula") || length(formula) != 2L)
    stop("Derived key '", key, "': give the formula as ~ expression.", call. = FALSE)
  if (!is.null(.PN$derive[[key]])) stop("Derived key '", key, "' is declared twice.", call. = FALSE)
  .PN$derive[[key]] <- list(key = key, expr = formula[[2]], digits = as.integer(digits), scale = scale,
                            sign = sign, money = money, words = words, note = note)
  invisible(key)
}

# The registry as one table, every part file in PN_DIR.
.pn_registry <- function() {
  fs <- list.files(PN_DIR, pattern = "\\.csv$", full.names = TRUE)
  reg <- bind_rows(lapply(fs, function(f) {
    x <- .pn_read_csv(f, stringsAsFactors = FALSE, colClasses = c(build_tag = "character", text = "character"))
    if (nrow(x)) x$part_file <- basename(f)
    x
  }))
  if (nrow(reg) && !"text_abs" %in% names(reg)) reg$text_abs <- NA_character_
  reg
}

# The registry with the derived numbers appended. attr(, "skipped") names the
# derived keys left out because an input is not registered.
.pn_add_derived <- function(reg, quiet = FALSE) {
  skipped <- character(0)
  if (!is.character(PN_DERIVED) || !nzchar(PN_DERIVED) || !file.exists(PN_DERIVED)) {
    attr(reg, "skipped") <- skipped; return(reg)
  }
  .PN$derive <- list()
  sys.source(PN_DERIVED, envir = new.env(parent = environment(pn_derive)))
  env <- new.env(parent = environment(pn_derive))
  if (nrow(reg)) list2env(stats::setNames(as.list(reg$value), reg$key), envir = env)
  rows <- list()
  for (s in .PN$derive) {
    if (s$key %in% reg$key)
      stop("Derived key '", s$key, "' is also registered by ", reg$script[match(s$key, reg$key)], ".", call. = FALSE)
    need <- all.vars(s$expr)
    miss <- need[!vapply(need, exists, logical(1), envir = env, inherits = FALSE)]
    if (length(miss)) { skipped[s$key] <- paste(miss, collapse = ", "); next }
    v <- tryCatch(eval(s$expr, env),
                  error = function(e) stop("Derived key '", s$key, "': ", conditionMessage(e), call. = FALSE))
    if (length(v) != 1L || !is.numeric(v) || !is.finite(v))
      stop("Derived key '", s$key, "' does not give one finite number.", call. = FALSE)
    v <- v * s$scale
    if (is.null(s$words)) {
      txt <- pn_text(v, s$digits, s$sign, s$money); txt_abs <- pn_text(abs(v), s$digits, FALSE, s$money)
    } else if (is.function(s$words)) {
      txt <- s$words(v); txt_abs <- NA_character_
    } else {
      tryCatch(check_words(v, s$words),
               error = function(e) stop("Derived key '", s$key, "': ", conditionMessage(e), call. = FALSE))
      txt <- s$words; txt_abs <- NA_character_
    }
    src  <- reg[match(intersect(need, reg$key), reg$key), , drop = FALSE]
    tags <- unique(stats::na.omit(src$build_tag[nzchar(src$build_tag)]))
    rows[[length(rows) + 1L]] <- data.frame(
      key = s$key, value = v, digits = s$digits, text = txt, text_abs = txt_abs,
      script = basename(PN_DERIVED), build_tag = if (length(tags)) paste(tags, collapse = ",") else NA_character_,
      written = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      note = trimws(paste0(s$note, if (nzchar(s$note)) ": " else "",
                           paste(deparse(s$expr, width.cutoff = 500L), collapse = " "))),
      part_file = basename(PN_DERIVED), stringsAsFactors = FALSE)
    assign(s$key, v, envir = env)              # later declarations may use it
  }
  if (length(skipped) && !quiet)
    cat(sprintf("  paper numbers: %d derived key(s) skipped, inputs not registered: %s\n", length(skipped),
                paste(sprintf("%s (needs %s)", utils::head(names(skipped), 5), utils::head(skipped, 5)), collapse = "; ")))
  out <- bind_rows(reg, bind_rows(rows))
  attr(out, "skipped") <- skipped
  out
}

# ---- The macro file --------------------------------------------------------------

pn_write_tex <- function(texdir, file = "paper_numbers.tex", allow_stale = FALSE) {
  reg <- .pn_registry()
  if (!nrow(reg)) {
    # Nothing registered yet: write the definitions alone, so the preamble's
    # \input compiles; a \pn{} in the text still stops the compile.
    reg <- data.frame(key = character(), value = numeric(), digits = integer(), text = character(),
                      text_abs = character(), script = character(), build_tag = character(),
                      written = character(), note = character(), stringsAsFactors = FALSE)
    cat("  paper numbers: nothing registered in ", normalizePath(PN_DIR, mustWork = FALSE),
        " yet; writing the definitions only\n", sep = "")
  } else {
    dup <- reg %>% group_by(key) %>% filter(n() > 1) %>% ungroup()
    if (nrow(dup))
      stop("Keys registered more than once:\n",
           paste(sprintf("  %s: %s", unique(dup$key),
                         tapply(dup$part_file, dup$key, paste, collapse = ", ")[unique(dup$key)]), collapse = "\n"),
           call. = FALSE)
    .tagged <- reg[!is.na(reg$build_tag) & nzchar(reg$build_tag), ]
    newest <- if (nrow(.tagged)) .tagged$build_tag[which.max(as.POSIXct(.tagged$written))] else NA_character_
    stale <- reg %>% filter(!is.na(build_tag), !is.na(newest), build_tag != newest) %>% distinct(script, build_tag)
    if (nrow(stale)) {
      msg <- paste0("Registered on an older build than ", newest, ":\n",
                    paste(sprintf("  %s (%s)", stale$script, stale$build_tag), collapse = "\n"),
                    "\nRerun those scripts.")
      if (allow_stale) warning(msg, call. = FALSE) else stop(msg, call. = FALSE)
    }
  }
  tags <- unique(stats::na.omit(reg$build_tag[nzchar(reg$build_tag)]))
  n_reg <- nrow(reg)
  reg <- .pn_add_derived(reg) %>% arrange(key)
  body <- c("\\makeatletter",
           "\\providecommand{\\pnset}[2]{\\expandafter\\gdef\\csname pn@#1\\endcsname{#2}}",
           "\\providecommand{\\pn}[1]{\\ifcsname pn@#1\\endcsname\\csname pn@#1\\endcsname\\else",
           "  \\PackageError{paper_numbers}{No number is registered under `#1'}%",
           "    {Run the script that registers it, then paper_tables.R.}\\fi}",
           "\\makeatother",
           if (nrow(reg)) sprintf("\\pnset{%s}{%s}%% %s", reg$key, reg$text, reg$script) else character(0),
           if (nrow(reg) && any(!is.na(reg$text_abs)))
             with(reg[!is.na(reg$text_abs), ], sprintf("\\pnset{%s.abs}{%s}", key, text_abs)) else character(0))
  # Line 2 is the stamp paper_tables.R's fragment audit reads: a copy in the
  # paper that differs from this build shows there as STALE.
  out <- c(paste0("% Generated by paper_numbers.R from the csv files in output/numbers. ",
                  "Do not edit by hand; rerun the script that registers the number."),
           paste0("% ", format(Sys.time(), "%Y-%m-%d %H:%M"), "  build_tag: ",
                  if (length(tags)) paste(tags, collapse = ",") else "ABSENT",
                  "  content: ", .pn_content_tag(body)),
           paste0("% ", nrow(reg), " key(s) from ", n_distinct(reg$script), " script(s)."),
           body)
  .pn_write_lines(out, file.path(texdir, file))
  prov <- file.path(texdir, sub("\\.tex$", "_provenance.csv", file))
  .pn_write_csv(reg %>% select(key, text, text_abs, value, digits, script, build_tag, written, note), prov, row.names = FALSE)
  cat(sprintf("  wrote %s (%d keys, %d of them derived; content %s, from %s) and %s\n", file.path(texdir, file),
              nrow(reg), nrow(reg) - n_reg, .pn_content_tag(body), normalizePath(PN_DIR, mustWork = FALSE), basename(prov)))
  invisible(reg)
}
