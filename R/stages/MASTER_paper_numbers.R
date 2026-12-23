# =============================================================================
# MASTER_paper_numbers.R registers the numbers that MASTER_training_y.R
# produces or reads, part by part, so that the paper can print them by key.
# =============================================================================

suppressPackageStartupMessages(library(dplyr))

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

if (!exists("pn_register_csv", mode = "function")) source("paper_numbers.R")

.MPN <- new.env()
.MPN$script <- "MASTER_training_y.R"
.MPN$parts  <- c("trpost", "trwin", "dose", "csatt", "wptest", "side", "hoursarm", "ledger")

# The contract's mde(); the same formula if a session lacks it.
.mpn_mde <- function(se) {
  if (exists("mde", mode = "function")) return(mde(se))
  ifelse(is.finite(se) & se > 0, (stats::qnorm(0.975) + stats::qnorm(0.8)) * se, NA_real_)
}

# Where MASTER_training_y.R writes its results.
.mpn_path <- function(f) td_out("results", f)

.mpn_part_file <- function(part)
  file.path(PN_DIR, paste0(sub("\\.[Rr]$", "", .MPN$script), "__", pn_key(part), ".csv"))

mpn_begin <- function(panel) {
  bt <- attr(panel, "build_tag")
  .MPN$bt <- if (is.null(bt) || !length(bt)) NA_character_ else as.character(bt[1])
  .MPN$t0 <- Sys.time()
  pm <- attr(panel, "td_panel_mtime"); pf <- attr(panel, "td_panel_file")
  .MPN$panel_mtime <- if (!is.null(pm)) as.POSIXct(pm) else
    if (!is.null(pf) && file.exists(pf)) file.mtime(pf) else NULL
  .MPN$done <- list()
  cat(sprintf("\n  paper numbers: MASTER registers into %s, build_tag %s\n",
              normalizePath(PN_DIR, winslash = "/", mustWork = FALSE), .MPN$bt))
  if (is.null(.MPN$panel_mtime))
    cat("  paper numbers: the panel carries no file time, so the ledger's age cannot be\n",
        "  checked against it; every ledger row will be registered.\n", sep = "")
  invisible(TRUE)
}

# One part of the registry, with the failure reported rather than raised.
.mpn_reg <- function(df, part, id, digits = NULL, default_digits = 3L) {
  if (is.null(.MPN$t0)) {
    cat("  paper numbers: mpn_begin() has not run, so ", part, " is not registered.\n", sep = "")
    return(invisible(NA_integer_))
  }
  if (is.null(df) || !nrow(df)) {
    cat("  paper numbers: ", part, " has no rows, so its previous registration stands.\n", sep = "")
    .MPN$done[[part]] <- NA_integer_
    return(invisible(NA_integer_))
  }
  n <- tryCatch(pn_register_csv(as.data.frame(df), prefix = part, part = part, script = .MPN$script,
                                build_tag = .MPN$bt, id = id, digits = digits,
                                default_digits = default_digits),
                error = function(e) {
                  cat("  *** paper numbers NOT registered for ", part, ": ", conditionMessage(e), "\n", sep = "")
                  NA_integer_
                })
  .MPN$done[[part]] <- n
  invisible(n)
}

# ---- The modules' own tables -------------------------------------------------------

# The quantity labels of wage_path_tests.csv are unique except the rows of the
# gap net of the lead drift, one per horizon, which carry it in the key.
.mpn_wp_row <- function(x) {
  q <- as.character(x$quantity); h <- trimws(as.character(x$horizons))
  net <- !is.na(q) & q == "gap net of the lead drift"
  hk <- suppressWarnings(as.integer(h))
  q[net] <- paste0(q[net], " k", ifelse(is.na(hk[net]), h[net], as.character(hk[net])))
  q
}

.MPN_CSV <- list(
  trpost = list(file = "training_post_att.csv", from = "training_event_study.R",
                id = c("frame", "sex", "outcome"), mde = TRUE, digits = NULL),
  trwin  = list(file = "training_window_att.csv", from = "training_event_study.R",
                id = c("frame", "sex", "outcome", "k_lo", "k_hi"), mde = TRUE,
                digits = c(base = 3, n_base = 0, base_pct = 1, pct = 0, pct_se = 1,
                           pct_lo = 0, pct_hi = 0)),
  dose   = list(file = "dosage_decomposition.csv", from = "MASTER_training_y.R",
                id = c("arm", "outcome"), mde = FALSE,
                digits = c(part2_pct = 1)),
  csatt  = list(file = "cs_post_period_att.csv", from = "CS_event_study.R",
                id = c("sex", "outcome"), mde = TRUE, digits = NULL),
  wptest = list(file = "wage_path_tests.csv", from = "CS_event_study.R",
                id = c("path", "row"), mde = FALSE, digits = c(stat = 2, df = 0, p = 3)))

mpn_module_csv <- function(part) {
  s <- .MPN_CSV[[part]]
  if (is.null(s)) stop("no csv is defined for part '", part, "'.")
  f <- .mpn_path(s$file)
  if (!file.exists(f)) {
    cat("  paper numbers: ", s$file, " is absent, so ", part, " is not registered.\n", sep = "")
    .MPN$done[[part]] <- NA_integer_
    return(invisible(NA_integer_))
  }
  if (!is.null(.MPN$t0) && file.mtime(f) < .MPN$t0 - 5) {
    cat("  paper numbers: ", s$file, " dates from ", format(file.mtime(f), "%Y-%m-%d %H:%M"),
        ", before this run, so ", s$from, " did not rewrite it.\n",
        "    ", part, " keeps its previous registration.\n", sep = "")
    .MPN$done[[part]] <- NA_integer_
    return(invisible(NA_integer_))
  }
  x <- utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE)
  if (part == "wptest") x$row <- .mpn_wp_row(x)
  if (isTRUE(s$mde) && "se" %in% names(x)) x$mde <- .mpn_mde(x$se)
  .mpn_reg(x, part, s$id, s$digits)
}

# ---- Which side moves, unrounded -----------------------------------------------------
# The table of training_decomposition.csv, before the rounding to four decimals
# that the file applies.
mpn_side <- function(te) {
  sexed <- grep(" (women|men) ", names(te), value = TRUE)
  rows  <- list()
  for (a in unique(sub(" (women|men) .*$", "", sexed)))
    for (o in unique(sub("^\\S+ (women|men) ", "", sexed))) {
      w <- te[[paste(a, "women", o)]]; m <- te[[paste(a, "men", o)]]; g <- te[[paste(a, "gap", o)]]
      if (is.null(w) || is.null(m) || is.null(g)) next
      d <- merge(w[, c("event_time", "att", "se")], m[, c("event_time", "att", "se")],
                 by = "event_time", suffixes = c("_mo", "_fa"))
      i <- match(d$event_time, g$event_time)
      rows[[length(rows) + 1L]] <- data.frame(
        arm = a, outcome = o, k = as.integer(d$event_time),
        mothers = d$att_mo, mothers_se = d$se_mo, fathers = d$att_fa, fathers_se = d$se_fa,
        gap = g$gap[i], gap_se = g$se[i], stringsAsFactors = FALSE)
    }
  x <- do.call(rbind, rows)
  if (is.null(x)) return(.mpn_reg(NULL, "side", NULL))
  x$mothers_t <- abs(x$mothers / x$mothers_se)
  x$fathers_t <- abs(x$fathers / x$fathers_se)
  x$gap_t     <- abs(x$gap / x$gap_se)
  .mpn_reg(x, "side", id = c("arm", "outcome", "k"),
           digits = c(mothers_t = 2, fathers_t = 2, gap_t = 2))
}

# ---- The static comparison under five treatments of hours -----------------------------
# Each specification is keyed by its letter. t and the smallest detectable effect
# are recomputed unrounded.
mpn_hours <- function(hrs) {
  if (is.null(hrs) || !nrow(hrs)) return(.mpn_reg(NULL, "hoursarm", NULL))
  h <- as.data.frame(hrs)
  h$arm_id <- toupper(substr(trimws(as.character(h$arm)), 1, 1))
  h$t   <- h$est / h$se
  h$mde <- .mpn_mde(h$se)
  .mpn_reg(h[, intersect(c("arm_id", "est", "se", "t", "mde", "n", "persons"), names(h))],
           "hoursarm", id = "arm_id", digits = c(t = 2))
}

# ---- The ledger of the design stages ---------------------------------------------------
# Estimates come from the sealed list, unrounded; n and the benchmarks from the
# ledger. A sealed estimate with no ledger row, such as the withheld one on hours
# of training, takes the module of the ledger rows in its design (T5 for T5_...).
mpn_ledger <- function(ledger, blind, dir) {
  if (is.null(ledger) && !length(blind)) {
    cat("  paper numbers: no ledger and no sealed estimates, so ledger is not registered.\n")
    .MPN$done[["ledger"]] <- NA_integer_
    return(invisible(NA_integer_))
  }
  led  <- if (is.null(ledger)) data.frame(tag = character(), stringsAsFactors = FALSE) else as.data.frame(ledger)
  tags <- unique(c(as.character(led$tag), names(blind)))
  tags <- tags[!is.na(tags) & nzchar(tags)]
  cell <- function(t, j) {
    b <- blind[[t]]
    if (is.null(b) || is.null(dim(b)) || ncol(b) < j) return(NA_real_)
    v <- suppressWarnings(as.numeric(b[1, j]))
    if (length(v) == 1L) v else NA_real_
  }
  i   <- match(tags, led$tag)
  col <- function(nm) if (nm %in% names(led)) suppressWarnings(as.numeric(led[[nm]][i])) else rep(NA_real_, length(tags))
  x <- data.frame(tag = tags,
                  est = vapply(tags, cell, 0, j = 1), se = vapply(tags, cell, 0, j = 2),
                  t   = vapply(tags, cell, 0, j = 3), p  = vapply(tags, cell, 0, j = 4),
                  n = col("n"), benchmark = col("benchmark"), benchmark_f = col("benchmark_f"),
                  stringsAsFactors = FALSE, row.names = NULL)
  x$se  <- ifelse(is.na(x$se), col("se"), x$se)
  x$mde <- .mpn_mde(x$se)

  # Which module wrote each row, and whether it ran after the panel was built.
  mod <- if ("module" %in% names(led)) as.character(led$module[i]) else rep(NA_character_, length(tags))
  des <- sub("^(T[0-9]+).*$", "\\1", tags)
  for (r in which(is.na(mod))) {
    m <- unique(stats::na.omit(mod[des == des[r]]))
    if (length(m) == 1L) mod[r] <- m
  }
  ran <- vapply(mod, function(m) {
    f <- file.path(dir, paste0("training_ledger_", m, ".csv"))
    if (is.na(m) || !file.exists(f)) NA_real_ else as.numeric(file.mtime(f))
  }, 0)
  pm <- .MPN$panel_mtime
  any_age <- isTRUE(getOption("master_pn_ledger_any_age", FALSE))
  fresh <- if (is.null(pm) || any_age) rep(TRUE, length(tags)) else !is.na(ran) & ran >= as.numeric(pm)
  if (any(!fresh)) {
    who <- unique(ifelse(is.na(mod[!fresh]), "no module recorded", mod[!fresh]))
    cat("  *** paper numbers: ", sum(!fresh), " ledger row(s) left out, because the module that\n",
        "      wrote them ran before the panel file was built: ", paste(who, collapse = ", "), ".\n",
        "      Rerun those modules. If the panel file was only copied, set\n",
        "      options(master_pn_ledger_any_age = TRUE) and run this block again.\n", sep = "")
  }
  if (!any(fresh)) {
    f <- .mpn_part_file("ledger")
    if (file.exists(f)) file.remove(f)
    cat("  paper numbers: no ledger row is current, so the ledger part is removed.\n")
    .MPN$done[["ledger"]] <- 0L
  } else {
    .mpn_reg(x[fresh, , drop = FALSE], "ledger", id = "tag",
             digits = c(t = 2, p = 3, benchmark = 4, benchmark_f = 4))
  }
  invisible(TRUE)
}

# ---- Close ------------------------------------------------------------------------------
mpn_end <- function() {
  d <- .MPN$done
  cat("\n  paper numbers registered by MASTER in this run:\n")
  if (!length(d)) cat("    none\n")
  for (p in names(d))
    cat(sprintf("    %-10s %s\n", p, if (is.na(d[[p]])) "not registered (see above)" else paste(d[[p]], "key(s)")))
  miss <- setdiff(.MPN$parts, names(d))
  if (length(miss))
    cat("    not reached in this run: ", paste(miss, collapse = ", "), ".\n",
        "    Their previous registrations, if any, stand.\n", sep = "")
  cat("  Next: pn_write_tex() writes the macro file (paper_tables.R calls it).\n")
  invisible(d)
}
