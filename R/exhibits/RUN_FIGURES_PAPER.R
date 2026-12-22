# =============================================================================
# RUN_FIGURES_PAPER.R draws two of the paper's figures:
# P4_wage_sample_selection, from the panel, and SA_paid_own_contrast, from 06's
# results. 07 and the selection stage draw the others.
# =============================================================================

# ---- settings, asserted here so an invocation cannot default them ----------
if (!exists("PUB"))        PUB        <- TRUE
if (!exists("HALF"))       HALF       <- "both"
if (!exists("PUB_ONLY"))   PUB_ONLY   <- TRUE
if (!exists("PUB_FORMAT")) PUB_FORMAT <- "pdf"
# PUBDIR follows FIGDIR.
if (!exists("PUBDIR"))
  PUBDIR <- if (exists("FIGDIR", envir = globalenv()))
    get("FIGDIR", envir = globalenv()) else
      if (exists("DIR_FIGURES") && nzchar(DIR_FIGURES)) DIR_FIGURES else
        if (exists("PAPER_FIGURES") && nzchar(PAPER_FIGURES)) PAPER_FIGURES else
          "figures"

cat("\n", strrep("=", 70), "\n  MANUSCRIPT FIGURES\n", strrep("=", 70), "\n",
    sep = "")
cat(sprintf("  PUB %s | HALF %s | format %s -> %s/\n",
            PUB, HALF, PUB_FORMAT, PUBDIR))
if (isTRUE(PUB))
  cat("  Drawing on the FULL sample, confirmation half included. If the\n",
      "  specification is not yet fixed, set PUB <- FALSE and run again.\n",
      sep = "")


suppressPackageStartupMessages({
  library(dplyr); library(ggplot2); library(tidyr)
})

# =====================================================================
# LOG
# =====================================================================
.fg_sink_before <- sink.number()
.fg_msg_before  <- sink.number(type = "message")
.fg_owns <- (.fg_sink_before == 0L)
.fg_log  <- NA_character_
if (.fg_owns) {
  .fg_dir <- if (exists("LOG_DIR")) LOG_DIR else
    file.path(if (exists("PROJ_ROOT")) PROJ_ROOT else getwd(), "run_logs")
  dir.create(.fg_dir, showWarnings = FALSE, recursive = TRUE)
  .fg_log <- file.path(.fg_dir, paste0(
    "RUN_FIGURES_PAPER_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".log"))
  sink(.fg_log, split = TRUE)
  cat("Log: ", .fg_log, "\n", sep = "")
  cat("  (standalone run; this file owns the sink and will close it)\n")
  cat("  If a figure aborts, restore the console with: fg_log_close()\n")
} else {
  cat("Log: inheriting a sink already open (", .fg_sink_before,
      " output). This run is\n  written into whatever is already recording.\n",
      sep = "")
}
fg_log_close <- function() {
  if (!isTRUE(get0(".fg_owns", ifnotfound = FALSE))) {
    cat("fg_log_close(): this file does not own a sink; nothing to do.\n")
    return(invisible(NULL))
  }
  while (sink.number(type = "message") > .fg_msg_before) sink(type = "message")
  while (sink.number() > .fg_sink_before) sink()
  cat("Log written to ", .fg_log, "\n", sep = "")
  invisible(.fg_log)
}

# --- Namespace protection (avoid MASS/stats masking dplyr verbs) ------
select <- dplyr::select;       filter    <- dplyr::filter
mutate <- dplyr::mutate;       slice     <- dplyr::slice
recode <- dplyr::recode;       rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange <- dplyr::arrange;     count     <- dplyr::count;  lag <- dplyr::lag

# One figures folder.
EXPL_DIR <- if (exists("FIGDIR", envir = globalenv()))
  get("FIGDIR", envir = globalenv()) else
    if (exists("DIR_FIGURES") && nzchar(DIR_FIGURES)) DIR_FIGURES else
      if (exists("PAPER_FIGURES") && nzchar(PAPER_FIGURES)) PAPER_FIGURES else
        "figures"
EXPL_PREFIX <- "explore_"

# --- SETTINGS A CALLER CAN OVERRIDE -----------------------------------
.eda_flag <- function(nm, default) {
  if (!exists(nm, envir = globalenv())) {
    assign(nm, default, envir = globalenv()); return(invisible(NULL))
  }
  v <- get(nm, envir = globalenv())
  if (!identical(v, default))
    cat(sprintf(paste0("  NOTE: %s = %s INHERITED from this session, not\n",
                       "        defaulted (%s). rm(%s) or restart to clear.\n"),
                nm, format(v), format(default), nm))
  invisible(NULL)
}
.eda_flag("HALF", "discovery")   # "discovery" | "confirmation" | "both"

# --- PUBLICATION MODE ---
# PUB <- TRUE with HALF <- "both" renders the paper's versions; otherwise the
# figures are exploratory and drawn on one half of the sample.
.eda_flag("PUB", FALSE)      # TRUE renders Section P for the manuscript
# PUB_ONLY, on by default under PUB, suppresses the exploratory writes so a
# publication run leaves figures_explore/ exactly as the discovery run left
# it. Set it FALSE to redraw everything on the full sample deliberately.
.eda_flag("PUB_ONLY", TRUE)
.eda_flag("PUBDIR", if (exists("FIGDIR", envir = globalenv()))
                     get("FIGDIR", envir = globalenv()) else "figures")
# "pdf" or "png".
.eda_flag("PUB_FORMAT", "pdf")

# INHERITED IS NOT THE SAME AS INTENDED, and these two are checked. .eda_flag
# deliberately keeps a value the caller set, which is what makes PUB usable
# from the console instead of by editing this file.
if (!isTRUE(HALF %in% c("discovery", "confirmation", "both")))
  stop("HALF is '", HALF, "'. It must be \"discovery\", \"confirmation\" or ",
       "\"both\". If that value came from an earlier session, rm(HALF) and ",
       "run again.", call. = FALSE)
if (!isTRUE(PUB_FORMAT %in% c("pdf", "png")))
  stop("PUB_FORMAT is '", PUB_FORMAT, "'. It must be \"pdf\" or \"png\": it ",
       "becomes the file extension, so anything else writes a figure the ",
       "manuscript cannot find. If that value came from an earlier session, ",
       "rm(PUB_FORMAT) and run again.", call. = FALSE)
if (isTRUE(PUB) && !identical(HALF, "both"))
  stop("PUB is TRUE but HALF is '", HALF, "'. Publication figures must be ",
       "rendered on the full sample: set HALF <- \"both\". A half-sample ",
       "figure beside full-sample estimates misstates both.", call. = FALSE)
if (isTRUE(PUB)) dir.create(PUBDIR, showWarnings = FALSE)
SEED     <- 42
MIN_BIN  <- 40               # a bin below this is not plotted, it is noise
dir.create(EXPL_DIR, showWarnings = FALSE)
set.seed(SEED)

# =============================================================================
# 0. DATA AND THE SPLIT
# SOURCE ORDER: WIDEST FIRST.
.fig_find <- function(nm) {
  .r <- unique(as.character(unlist(list(
    if (exists("PROJ_ROOT")) PROJ_ROOT,
    if (exists("project_dir")) project_dir,
    getwd(), normalizePath(file.path(getwd(), ".."), mustWork = FALSE)))))
  .p <- unique(c(if (exists("PANEL") &&
                     basename(PANEL) == nm) PANEL, file.path(.r, nm)))
  .h <- .p[file.exists(.p)]
  if (length(.h)) .h[1] else NA_character_
}
.src <- NULL
if (exists("panel") && is.data.frame(panel)) {
  d0 <- panel; .src <- "in-memory `panel`"
} else {
  .p <- .fig_find("hilda_panel_data_W12_W24_slim.rds")
  .narrow <- FALSE
  if (is.na(.p)) { .p <- .fig_find("hilda_panel_data_training.rds"); .narrow <- TRUE }
  if (is.na(.p)) stop("No panel found. Run the loader first.", call. = FALSE)
  d0 <- readRDS(.p)
  .src <- paste0(.p, if (.narrow) " (NARROW: a training_vars subset)"
                     else " (analysis_sample: widest)")

  # The screen, so the figures are drawn on the rows the estimates use.
  # td_frame(d0) WAS A MISCALL, the one CS_event_study.R found at its
  # td_frame's first argument is need_cols, not a frame, so the call errored on
  # every run and the filter with 10 and 35 typed in ran instead.
  .n_raw  <- nrow(d0)
  .scr_on <- if (exists("TD_SCREEN_ON")) isTRUE(TD_SCREEN_ON) else
    identical(tolower(trimws(Sys.getenv("TD_SCREEN", "off"))), "on")
  .ruled  <- FALSE
  if (exists("td_apply_sample_rule", mode = "function")) {
    d0 <- td_apply_sample_rule(d0)
    .ruled <- TRUE
  } else if (!.scr_on) {
    cat("Contract not loaded, and no screen: TD_SCREEN is off.\n")
    .ruled <- TRUE
  } else if (all(c("age", "experience_years") %in% names(d0))) {
    .lo <- suppressWarnings(as.numeric(Sys.getenv("TD_SAMPLE_LO", "")))
    .hi <- suppressWarnings(as.numeric(Sys.getenv("TD_SAMPLE_HI", "")))
    if (is.na(.lo)) .lo <- 10
    if (is.na(.hi)) .hi <- 35
    .gp <- d0$age - d0$experience_years
    d0  <- d0[!is.na(.gp) & .gp >= .lo & .gp <= .hi, , drop = FALSE]
    cat(sprintf("Contract not loaded: screen applied by hand, %g to %g.\n", .lo, .hi))
    .ruled <- TRUE
    rm(.gp, .lo, .hi)
  }
  cat(sprintf("Sample rule: %s of %s rows retained.\n",
              format(nrow(d0), big.mark = ","), format(.n_raw, big.mark = ",")))
  if (!.ruled)
    cat("*** NO SCREEN WAS APPLIED although TD_SCREEN is on: the contract is\n",
        "    not loaded and the panel lacks age or experience_years. These\n",
        "    figures are on the whole extract and do not match the estimates.\n",
        sep = "")
  rm(.n_raw, .p, .narrow, .ruled, .scr_on)
}
cat("Source: ", .src, "\n", sep = "")

.bt <- attr(d0, "build_tag")
cat(sprintf("  %s rows x %d cols | build_tag %s\n",
            format(nrow(d0), big.mark = ","), ncol(d0),
            if (is.null(.bt)) "ABSENT" else .bt))

# Person-level hash. Deterministic, so the halves are stable across runs and
# across scripts, which is the only way a discovery/confirmation split means
# anything. Hashing the ID rather than sampling rows keeps whole persons
# together: a split that put a person's pre-birth waves in one half and
# post-birth waves in the other would leak the outcome across the boundary.
.ids  <- sort(unique(as.character(d0$person_id)))
.hash <- vapply(.ids, function(x)
  sum(utf8ToInt(x) * seq_along(utf8ToInt(x))) %% 2L, integer(1))
half_map <- data.frame(person_id = .ids,
                       half = ifelse(.hash == 0L, "discovery", "confirmation"),
                       stringsAsFactors = FALSE)
d0$person_id <- as.character(d0$person_id)
d0 <- left_join(d0, half_map, by = "person_id")

if (HALF != "both") d <- filter(d0, half == HALF) else d <- d0
cat(sprintf("  %s half: %s rows, %s persons (of %s)\n", HALF,
            format(nrow(d), big.mark = ","),
            format(n_distinct(d$person_id), big.mark = ","),
            format(n_distinct(d0$person_id), big.mark = ",")))
if (HALF == "confirmation")
  cat("  *** CONFIRMATION HALF. Only look at this once the specification\n",
      "      is fixed and written down. ***\n", sep = "")

# The clock the manifest at the foot compares against. Set once, here,
# before anything is drawn.
.FIG_RUN_START <- Sys.time()

# --- group labels -----------------------------------------------------
if (!"group_ever" %in% names(d)) {
  d <- d %>% mutate(group_ever = case_when(
    female == 1 & ever_parent == 1 ~ "mothers_ever",
    female == 1 & ever_parent == 0 ~ "never_mothers",
    female == 0 & ever_parent == 1 ~ "fathers_ever",
    TRUE                           ~ "childless_men_ever"))
}
.glab <- c(childless_men_ever = "Childless men", fathers_ever = "Fathers",
           never_mothers = "Never-mothers", mothers_ever = "Mothers")
d$grp <- factor(unname(.glab[d$group_ever]), levels = unname(.glab))

# ---------------------------------------------------------------------
# grp IS NOT A LIFETIME CLASSIFICATION, WHATEVER ITS NAME SUGGESTS.
if ("ever_parent" %in% names(d)) {
  d <- d %>%
    group_by(person_id) %>%
    mutate(.ever_life = if (all(is.na(ever_parent))) NA_integer_
           else as.integer(max(ever_parent, na.rm = TRUE))) %>%
    ungroup()
  d$grp_life <- factor(unname(.glab[dplyr::case_when(
    d$female == 0 & d$.ever_life == 1 ~ "fathers_ever",
    d$female == 0 & d$.ever_life == 0 ~ "childless_men_ever",
    d$female == 1 & d$.ever_life == 1 ~ "mothers_ever",
    d$female == 1 & d$.ever_life == 0 ~ "never_mothers",
    TRUE ~ NA_character_)]), levels = unname(.glab))
  
  # THE CHECK IS PRINTED, NOT ASSUMED. If grp ever becomes person-
  # invariant upstream this says so, and if a future panel silently
  # swaps one for the other the row counts here will not match.
  .sw <- d %>% group_by(person_id) %>%
    summarise(nv = dplyr::n_distinct(grp[!is.na(grp)]), .groups = "drop")
  cat(sprintf("\n  grp switches within person for %s of %s persons: it is a\n",
              format(sum(.sw$nv > 1), big.mark = ","),
              format(nrow(.sw), big.mark = ",")))
  cat("  BEFORE/AFTER cut, not a lifetime one. grp_life is the lifetime\n")
  cat("  version and is what the pre-birth panels use.\n")
  print(rbind(grp = table(d$grp, useNA = "ifany"),
              grp_life = table(d$grp_life, useNA = "ifany")))
  rm(.sw)
} else {
  d$grp_life <- d$grp
  cat("\n  No ever_parent: grp_life falls back to grp. Pre-birth panels\n")
  cat("  are NOT meaningful in this run and should not be read.\n")
}

# Captions are wrapped at draw time rather than by hand, because subtitle and
# caption widths depend on the device size, which is not known when the string
# is written. A hand-placed break is a guess that expires. Lifted from the two
# figure drivers when they were folded in, where it was defined twice.
.wrap <- function(..., width = 108)
  paste(strwrap(paste(...), width = width), collapse = "\n")

theme_x <- theme_minimal(base_size = 9) +
  theme(panel.grid.minor = element_blank(),
        plot.title    = element_text(size = 10, face = "bold"),
        plot.subtitle = element_text(size = 7.5, colour = "grey35"),
        plot.caption  = element_text(size = 6.5, colour = "grey45", hjust = 0),
        strip.text    = element_text(size = 8, face = "bold"),
        legend.position = "bottom", legend.title = element_blank())

CAP <- paste0("EXPLORATORY, ", HALF, " half only. Not for publication. ",
              "Bands are precision of the plotted bin mean, not tests.")

# Section P's caption and saver. Under PUB the caption goes empty, since a
# manuscript figure carries its note in the LaTeX float rather than burned
# into the image, and the file lands in PUBDIR. Otherwise both are the
# ordinary exploratory ones, so a P figure looked at in the default mode
# is stamped exactly like every other panel here.
CAP_P <- if (isTRUE(PUB)) NULL else CAP

# THE PAPER'S FIGURES CARRY NO TEXT ABOVE OR BELOW THE PANELS.
.paper_plain <- function(p, name) {
  .lab <- tryCatch(p$labels, error = function(e) NULL)
  .txt <- list()
  for (.k in c("title", "subtitle", "caption")) {
    .v <- tryCatch(.lab[[.k]], error = function(e) NULL)
    if (is.character(.v) && length(.v) == 1L && nzchar(.v)) .txt[[.k]] <- .v
  }
  if (length(.txt)) {
    cat("  in-image text removed from ", name, "; the float carries it:\n",
        sep = "")
    for (.k in names(.txt))
      cat(sprintf("    %-9s%s\n", .k,
                  gsub("\n", "\n             ", .txt[[.k]], fixed = TRUE)))
  }
  p + labs(title = NULL, subtitle = NULL, caption = NULL) +
    theme(plot.title    = element_blank(),
          plot.subtitle = element_blank(),
          plot.caption  = element_blank())
}

svp <- function(p, name, w = 16, h = 10) {
  # The paper's copy goes out plain; see .paper_plain(). The
  # exploratory copy keeps its title, subtitle and stamp.
  if (isTRUE(PUB)) p <- .paper_plain(p, name)
  # PUB_FORMAT under PUB, raster otherwise. The exploratory copies are
  # always PNG: they are looked at on screen and rewritten far more often
  # than they are printed.
  dir <- if (isTRUE(PUB)) PUBDIR else EXPL_DIR
  ext <- if (isTRUE(PUB)) paste0(".", PUB_FORMAT) else ".png"
  # The exploratory copy takes the prefix; the publication one must not,
  # because the manuscript names these files.
  nm  <- if (isTRUE(PUB)) name else paste0(EXPL_PREFIX, name)
  # cairo_pdf EMBEDS ITS FONTS. The default pdf device only names Helvetica,
  # so the paper carried five figures with an unembedded font, which journal
  # production rejects. The PNG copies keep the default device.
  ggsave(file.path(dir, paste0(nm, ext)), p,
         width = w/2.54, height = h/2.54,
         dpi = if (isTRUE(PUB)) 300 else 200,
         device = if (ext == ".pdf") grDevices::cairo_pdf else NULL)
  cat("  ", dir, "/", nm, ext, if (isTRUE(PUB)) "  [PAPER]" else "",
      "\n", sep = "")
}

# Column resolver.
need <- function(..., what = NULL) {
  cand <- c(...)
  hit <- cand[cand %in% names(d)]
  if (length(hit)) return(hit[1])
  if (!is.null(what))
    cat(sprintf("  [absent: %s — tried %s]\n", what,
                paste(cand, collapse = ", ")))
  NA_character_
}
V <- list(
  educ  = need("educ_years", "education", "educ", what = "years of education"),
  # hourly_wage_clean is the trimmed version (NA outside 10-500); the raw
  # hourly_wage is preferred here so the coverage table describes the
  # variable rather than the trim. Both are on analysis_sample.
  wage  = need("hourly_wage", "hourly_wage_clean", what = "hourly wage"),
  lnw   = need("ln_hourly_wage_real", "ln_hourly_wage", what = "log wage"),
  exp   = need("experience_years", what = "experience"),
  hw    = need("housework_hours", what = "housework"),
  ten   = need("tenure_employer", what = "employer tenure"),
  prec  = need("precarious_score", what = "precarious score"),
  # THE MANUSCRIPT'S MEASURE FIRST. Section 4.3 defines employer-financed
  # as jttpewt, at the place of employment during paid work time, and says
  # the other-place pair is not used. training_paid_time is
  # jttopwt | jttpewt, so leading with it put Table 4's companion figure on
  # a different object from Table 4 itself.
  paid  = need("jttpewt_obs", "jttpewt_any", "training_paid_time_obs",
               "training_paid_time", what = "employer-financed training"),
  crs   = need("total_courses", what = "training courses"),
  hrs   = need("total_training_hours_z", "total_training_hours",
               what = "training hours"),
  days  = need("total_training_days", what = "training days"),
  aph   = need("avg_training_hours", what = "hours per course day"))
cat(sprintf("Resolved %d of %d covariates.\n",
            sum(!is.na(unlist(V))), length(V)))

# =============================================================================

# P. CANDIDATE MANUSCRIPT FIGURES
cat("\n--- P. Candidate manuscript figures ---\n")
if (isTRUE(PUB) && isTRUE(PUB_ONLY))
  cat("  PUB_ONLY is TRUE: sections A-G still run, because Section P reads\n",
      "  what they build, but their figures are NOT written. The\n",
      "  discovery-half copies in ", EXPL_DIR, "/ are left untouched.\n", sep = "")
if (isTRUE(PUB)) {
  cat("  PUB is TRUE: rendering to ", PUBDIR, "/ at 300 dpi, with no title,\n",
      "  subtitle or caption in the image; the log keeps their text.\n", sep = "")
} else {
  cat("  PUB is FALSE: rendering to ", EXPL_DIR, "/ with the exploratory\n", sep = "")
  cat("  caption. Set PUB <- TRUE and HALF <- \"both\" for the paper versions.\n")
}

# ---- P4. The wage sample discards the response it is measuring ---------
.wg <- V$wage
if (!is.na(.wg) && "ever_parent" %in% names(d)) {
  bwp <- d %>%
    filter(!is.na(ever_parent)) %>%
    arrange(person_id, wave) %>%
    group_by(person_id) %>%
    summarise(ep_at_entry = ever_parent[which.min(wave)],
              bw = if (any(ever_parent == 1)) min(wave[ever_parent == 1])
              else NA_real_,
              .groups = "drop") %>%
    filter(ep_at_entry == 0, !is.na(bw))
  # The window, named and matched to the other figures.
  P4_KLO <- -8L
  P4_KHI <-  8L
  .w <- d %>%
    inner_join(bwp, by = "person_id") %>%
    mutate(k = wave - bw, sex = ifelse(female == 1, "Women", "Men")) %>%
    filter(k >= P4_KLO, k <= P4_KHI) %>%
    group_by(sex, k) %>%
    summarise(n = dplyr::n(),
              pct = 100 * mean(!is.na(.data[[.wg]])),
              se = 100 * sqrt(mean(!is.na(.data[[.wg]])) *
                                (1 - mean(!is.na(.data[[.wg]]))) / dplyr::n()),
              .groups = "drop") %>%
    filter(n >= MIN_BIN)
  if (nrow(.w)) {
    p <- ggplot(.w, aes(k, pct, colour = sex, fill = sex)) +
      geom_vline(xintercept = -0.5, linetype = "dotted", colour = "grey40") +
      geom_ribbon(aes(ymin = pct - 1.96 * se, ymax = pct + 1.96 * se),
                  alpha = 0.15, colour = NA) +
      geom_line(linewidth = 0.7) + geom_point(size = 1.5) +
      scale_colour_manual(values = c(Men = "#264653", Women = "#B2182B")) +
      scale_fill_manual(values = c(Men = "#264653", Women = "#B2182B")) +
      # Breaks follow the window rather than repeating its bounds. Hard-coded
      # as seq(-4, 8, 2), they labelled only the old range and would have left
      # the widened lead unmarked.
      scale_x_continuous(breaks = seq(P4_KLO, P4_KHI, 2)) +
      labs(title = "A wage-based design drops the women whose response was largest",
           subtitle = paste("Share of person-waves carrying a valid hourly wage,",
                            "by event time. The coverage gap opens\nAT the birth",
                            "and does not close, so a wage sample conditions on",
                            "the outcome it measures."),
           x = "Years from first birth", y = "With a valid hourly wage (%)",
           caption = CAP_P) +
      theme_x
    svp(p, "P4_wage_sample_selection")
    print(as.data.frame(.w[, c("sex", "k", "n", "pct")]), row.names = FALSE,
          digits = 3)
    rm(.w)
  }
  rm(bwp)
}

cat("\nDone. Figures in ", if (isTRUE(PUB)) PUBDIR else EXPL_DIR, "/\n", sep = "")
if (isTRUE(PUB)) cat("Manuscript candidates in ", PUBDIR, "/\n", sep = "")
cat("REMINDER: ", HALF, " half only. Fix the specification from these\n", sep = "")
cat("pictures, write it down, THEN estimate on the confirmation half.\n")



# =============================================================================
# FIGURES DRAWN FROM SAVED RESULTS
# =============================================================================
# FIGDIR is resolved once, from the contract.
.fig_abs <- function(x) is.character(x) && length(x) == 1L &&
  grepl("^(/|\\\\|[A-Za-z]:[/\\\\])", x)
FIGDIR <- if (exists("FIGDIR", envir = globalenv()) &&
              .fig_abs(get("FIGDIR", envir = globalenv())))
  get("FIGDIR", envir = globalenv()) else
    if (exists("PAPER_FIGURES", envir = globalenv()))
      get("PAPER_FIGURES", envir = globalenv()) else
        if (exists("PUBDIR") && .fig_abs(PUBDIR)) PUBDIR else "figures"
dir.create(FIGDIR, showWarnings = FALSE, recursive = TRUE)
cat("  FIGDIR: ", normalizePath(FIGDIR, winslash = "/", mustWork = FALSE),
    if (!exists("PAPER_FIGURES", envir = globalenv()))
      "   (no contract; this may not be the folder the .tex reads)"
    else if (!identical(normalizePath(FIGDIR, winslash = "/", mustWork = FALSE),
                        normalizePath(get("PAPER_FIGURES", envir = globalenv()),
                                      winslash = "/", mustWork = FALSE)))
      "   (NOT the manuscript's folder; an absolute FIGDIR was inherited)"
    else "", "\n", sep = "")

# PUBDIR and EXPL_DIR were resolved from FIGDIR near the top of this file,
# before the block above ran, so they still carry the relative default. They
# name the same place now that FIGDIR does.
PUBDIR   <- FIGDIR
EXPL_DIR <- FIGDIR

# The event window: a horizon is shown while its standard error stays under
# three times the birth-wave value.
FIG_K_LO <- -8L
FIG_K_HI <-  9L

# Significance runs are read off the series, not asserted.
.sigrun <- function(d) {
  d <- d %>% filter(k >= 0) %>% arrange(k)
  s <- abs(d$est / d$se) >= 1.96
  if (!any(s)) return(c(NA_integer_, NA_integer_))
  i <- which(s)[1]; j <- i
  while (j < length(s) && s[j + 1L]) j <- j + 1L
  c(d$k[i], d$k[j])
}
# %+d renders zero as "+0", which is how the subtitle came to read
# "significant from k = +0". Signed everywhere except at the origin.
.kf <- function(x) if (is.na(x)) "NA" else if (x == 0) "0" else sprintf("%+d", x)
# Three phrasings because three things can be true, and one template would
# have to misdescribe two of them. "Onward" is reserved for a run that
# reaches the right edge, which is the only case in which the figure has
# not seen the series stop clearing.
.spanf <- function(r, kmax) {
  if (is.na(r[1]))         "at no horizon drawn"
  else if (r[1] == r[2])   sprintf("at k = %s alone", .kf(r[1]))
  else if (r[2] >= kmax)   sprintf("from k = %s onward", .kf(r[1]))
  else                     sprintf("from k = %s through k = %s",
                                   .kf(r[1]), .kf(r[2]))
}

# =============================================================================
# FIGURE: THE FINANCING CONTRAST AS AN EVENT STUDY
# =============================================================================
FC_FIG   <- "SA_paid_own_contrast"
# "paid-time", as the paper says.
FC_PANEL <- "Paid-time less own-time training"
FC_COL   <- "#B2182B"     # the gap's colour in the ordering figure
FC_LEADS <- -8:-2         # the leads Section 7.1 tests jointly, 06's REV_LEADS
FC_RULE  <- 3             # SE at most this multiple of the birth-wave SE

# 06 writes into DIR_DIAG, which .fig_in() does not search.
.fig_diag <- function(f) {
  .r <- if (exists("project_dir", envir = globalenv()))
          get("project_dir", envir = globalenv()) else
        if (exists("PROJ_ROOT", envir = globalenv()))
          get("PROJ_ROOT", envir = globalenv()) else getwd()
  .c <- unique(c(if (exists("DIR_DIAG", envir = globalenv()))
                   file.path(get("DIR_DIAG", envir = globalenv()), f),
                 file.path(.r, "output", "diagnostics", f)))
  .h <- .c[file.exists(.c)]
  if (!length(.h)) return(NA_character_)
  cat("  ", f, " <- ", .h[1], "\n", sep = "")
  .h[1]
}

cat("\n  ", FC_FIG, ": the financing contrast as an event study\n", sep = "")
.fc_pf  <- .fig_diag("paid_own_path.csv")
.fc_sf  <- .fig_diag("inference_summary.csv")
.fc_raw <- if (is.na(.fc_pf)) NULL else
  tryCatch(utils::read.csv(.fc_pf, stringsAsFactors = FALSE),
           error = function(e) NULL)
.fc_sum <- if (is.na(.fc_sf)) NULL else
  tryCatch(suppressWarnings(utils::read.csv(
    .fc_sf, stringsAsFactors = FALSE,
    colClasses = c(macro = "character", status = "character",
                   build_tag = "character", written = "character",
                   checked = "character", files = "character"))),
    error = function(e) NULL)
# One macro's row of the summary: its value and status.
.fc_val <- function(m) {
  r <- if (is.null(.fc_sum) || !("macro" %in% names(.fc_sum))) NULL else
    .fc_sum[!is.na(.fc_sum$macro) & .fc_sum$macro == m, , drop = FALSE]
  if (is.null(r) || nrow(r) != 1L) return(list(v = NA_real_, s = "absent"))
  list(v = suppressWarnings(as.numeric(r$value)), s = r$status)
}

# Why the figure cannot be drawn, or "" if it can. paper_tables.R's tests on
# \SADddATT, in its order, then the path file's own. 06 writes times in UTC.
.fc_gate <- function() {
  if (is.na(.fc_pf))
    return("06_inference.R has not written paid_own_path.csv")
  if (is.null(.fc_raw) || !all(c("event_time", "gap", "gap_se") %in% names(.fc_raw)))
    return(paste("paid_own_path.csv cannot be read, or lacks",
                 "event_time, gap or gap_se"))
  if (!is.numeric(.fc_raw$event_time) || !is.numeric(.fc_raw$gap) ||
      !is.numeric(.fc_raw$gap_se))
    return("paid_own_path.csv has a column that is not numeric")
  if (!any(.fc_raw$event_time %in% 0 & is.finite(.fc_raw$gap) &
           is.finite(.fc_raw$gap_se) & .fc_raw$gap_se > 0))
    return("paid_own_path.csv has no usable birth-wave estimate")
  if (is.null(.fc_sum))
    return(paste("inference_summary.csv is missing, so nothing says",
                 "06 reproduced the contrast"))
  if (!all(c("macro", "status", "build_tag", "written", "checked", "files") %in%
           names(.fc_sum)))
    return("inference_summary.csv has an older layout")
  r <- .fc_sum[!is.na(.fc_sum$macro) & .fc_sum$macro == "SADddATT", , drop = FALSE]
  if (nrow(r) != 1L)
    return(sprintf("inference_summary.csv has %d SADddATT rows", nrow(r)))
  if (!identical(r$status, "ok"))
    return(sprintf("06 marked the contrast \"%s\"", r$status))
  b <- if (is.null(.bt)) NA_character_ else as.character(.bt)
  if (!is.na(b) && !identical(r$build_tag, b))
    return(sprintf("06 ran on build %s, and this panel is build %s", r$build_tag, b))
  utc <- function(x) as.POSIXct(x, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC")
  ck <- utc(r$checked); wr <- utc(r$written)
  if (is.na(ck) || is.na(wr))
    return("the summary does not say when 06 checked the contrast")
  f <- if (is.na(r$files)) character(0) else strsplit(r$files, "|", fixed = TRUE)[[1]]
  f <- f[nzchar(f) & !startsWith(f, "MISSING:")]
  if (!length(f))
    return("the summary does not name the files 06 checked the contrast against")
  gone <- f[!file.exists(f)]
  if (length(gone))
    return(sprintf("%s is no longer where 06 read it",
                   paste(basename(gone), collapse = " and ")))
  moved <- f[file.mtime(f) > ck]
  if (length(moved))
    return(sprintf("06 checked the contrast at %s UTC, and %s has changed since",
                   substr(r$checked, 1, 19), paste(basename(moved), collapse = " and ")))
  if (file.mtime(.fc_pf) < wr - 1)
    return(sprintf(paste("paid_own_path.csv is older than the run of 06",
                         "that wrote the contrast, at %s UTC"), substr(r$written, 1, 19)))
  ""
}
.fc_withheld <- tryCatch(.fc_gate(), error = function(e)
  paste0("the check stopped: ", conditionMessage(e)))

if (nzchar(.fc_withheld)) {
  cat("  *** NOT DRAWN: ", .fc_withheld, ".\n",
      "      Rerun 06_inference.R (REV_BOOT_B=0 is enough for this\n",
      "      figure), then this file.\n", sep = "")
  .fc_old <- file.path(FIGDIR, paste0(FC_FIG, ".pdf"))
  if (file.exists(.fc_old))
    cat("      The copy in FIGDIR, from ",
        format(file.info(.fc_old)$mtime, "%Y-%m-%d %H:%M"),
        ", is left in place, and the manuscript\n",
        "      draws it until then. The manifest below marks it stale.\n", sep = "")
  rm(.fc_old)
} else tryCatch({

  .fc <- .fc_raw %>%
    transmute(k = as.integer(round(event_time)), est = gap, se = gap_se) %>%
    filter(k >= FIG_K_LO, k <= FIG_K_HI, is.finite(est), is.finite(se)) %>%
    arrange(k)
  cat(sprintf("  %d horizons, k = %s to %s\n", nrow(.fc),
              .kf(min(.fc$k)), .kf(max(.fc$k))))

  # WHAT THE WINDOW HOLDS. k = -1 is the omitted reference, so it is never in
  # the path; anything else missing is named.
  .fc_miss <- setdiff(FIG_K_LO:FIG_K_HI, c(.fc$k, -1L))
  if (length(.fc_miss))
    cat("  *** no estimate at k = ",
        paste(vapply(.fc_miss, .kf, character(1)), collapse = ", "),
        ", so the figure has no point there.\n", sep = "")
  .fc_miss <- setdiff(FC_LEADS, .fc$k)
  if (length(.fc_miss))
    cat("  *** Section 7.1 tests the leads k = ", .kf(min(FC_LEADS)), " to ",
        .kf(max(FC_LEADS)), " jointly, and the figure has no estimate at k = ",
        paste(vapply(.fc_miss, .kf, character(1)), collapse = ", "), ".\n", sep = "")

  # THE PATH, printed so the note can be checked against it. The last column
  # is the precision rule, computed: each SE as a multiple of the birth-wave
  # SE. The shared window was set where the training series stay under
  # FC_RULE.
  .fc_rat <- .fc$se / .fc$se[.fc$k == 0]
  cat("      k       gap       SE       t   SE/SE(0)\n")
  cat(sprintf("    %3s  %+.4f  %.4f  %6.2f  %8.2f\n", vapply(.fc$k, .kf, character(1)),
              .fc$est, .fc$se, .fc$est / .fc$se, .fc_rat), sep = "")
  .fc_over <- .fc$k[.fc_rat >= FC_RULE]
  if (length(.fc_over))
    cat("  *** at k = ", paste(vapply(.fc_over, .kf, character(1)), collapse = ", "),
        " the SE is at least ", FC_RULE, " times the birth-wave SE, past the\n",
        "      rule that set the shared window. Drawn, so the three event-study\n",
        "      figures share one axis; the note should name these horizons.\n", sep = "")
  .fc_run <- .sigrun(.fc)
  .fc_ns  <- .fc$k[.fc$k >= 0 & abs(.fc$est / .fc$se) < 1.96]
  cat("  significant at 5 percent ", .spanf(.fc_run, FIG_K_HI),
      "; not significant at k >= 0: ",
      if (length(.fc_ns)) paste(vapply(.fc_ns, .kf, character(1)), collapse = ", ")
      else "none", "\n", sep = "")
  .fc_ld <- .fc[.fc$k %in% FC_LEADS, , drop = FALSE]
  if (nrow(.fc_ld)) {
    .fc_ld <- .fc_ld[which.max(abs(.fc_ld$est / .fc_ld$se)), ]
    cat(sprintf("  largest lead: %+.4f at k = %s, |t| = %.2f\n", .fc_ld$est,
                .kf(.fc_ld$k), abs(.fc_ld$est / .fc_ld$se)))
  }

  # THE TEXT'S THREE NUMBERS, from the same summary, so the figure and the
  # sentence beside it can be read together in this log.
  .fc_a <- .fc_val("SADddATT"); .fc_s <- .fc_val("SADddSE"); .fc_p <- .fc_val("SADddPreP")
  cat(sprintf(paste0("  Section 7.1's numbers, from the summary: post-birth average ",
                     "%+.4f (SE %.4f),\n  leads p = %.3f\n"),
              .fc_a$v, .fc_s$v, .fc_p$v))
  for (.fc_x in list(c("SADddSE", .fc_s$s), c("SADddPreP", .fc_p$s)))
    if (!identical(.fc_x[2], "ok"))
      cat("  *** ", .fc_x[1], " is \"", .fc_x[2], "\", so paper_tables.R leaves it ",
          "\\tofill.\n", sep = "")

  # The path is the change from k = -1, so the line passes through zero there.
  # Without that year it would run straight from k = -2 to k = 0.
  .fc <- rbind(.fc[c("k", "est", "se")], data.frame(k = -1L, est = 0, se = 0))
  .fc <- .fc[order(.fc$k), ]
  .fc_minus <- function(x) gsub("-", "\u2212", format(x, trim = TRUE), fixed = TRUE)
  .fc$lo    <- .fc$est - 1.96 * .fc$se
  .fc$hi    <- .fc$est + 1.96 * .fc$se
  .fc$panel <- FC_PANEL
  # A ONE-PANEL FACET, for the strip, which names the outcome. The y axis names
  # the difference, as in the other event studies.
  p <- ggplot(.fc, aes(k, est)) +
    geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
    geom_vline(xintercept = -0.5, linetype = 3, linewidth = 0.3) +
    geom_ribbon(aes(ymin = lo, ymax = hi), fill = FC_COL, alpha = 0.15,
                colour = NA) +
    geom_line(colour = FC_COL, linewidth = 0.7) +
    geom_point(colour = FC_COL, size = 1.5) +
    facet_wrap(~ panel) +
    scale_x_continuous(breaks = seq(FIG_K_LO, FIG_K_HI, 2), labels = .fc_minus) +
    scale_y_continuous(labels = .fc_minus) +
    # The axis is the shared window even when an edge horizon is missing.
    coord_cartesian(xlim = c(FIG_K_LO, FIG_K_HI)) +
    labs(x = "Years from first birth", y = "Mothers minus fathers",
         title = "The financing contrast around first birth",
         subtitle = .wrap(sprintf(paste(
           "Mothers minus fathers, paid-time less own-time training at the",
           "workplace, on employed person-waves that report both. Post-birth",
           "average %+.3f (SE %.3f); the joint test that the leads from k = %s",
           "to %s are zero gives p = %.3f. The contrast is significant %s."),
           .fc_a$v, .fc_s$v, .kf(min(FC_LEADS)), .kf(max(FC_LEADS)), .fc_p$v,
           .spanf(.fc_run, FIG_K_HI))),
         caption = .wrap(
           "Sun-Abraham event-study estimates by sex, each against",
           "never-treated controls of the same sex, HILDA Waves 12-24, from",
           "06_inference.R. Each point is the change from k = -1, the",
           "omitted reference period. The gap is formed within each",
           "cohort-by-event cell and averaged on common cohort weights.",
           "Bands are 95 percent confidence intervals; the standard errors",
           "add the two sexes' variances.")) +
    theme_x
  p <- .paper_plain(p, FC_FIG)   # the words go to the log, as for the T1 pairs

  ggsave(file.path(FIGDIR, paste0(FC_FIG, ".pdf")), p,
         width = 16/2.54, height = 10/2.54,
         device = grDevices::cairo_pdf)   # embeds its fonts; see svp()
  ggsave(file.path(FIGDIR, paste0(FC_FIG, ".png")), p,
         width = 16/2.54, height = 10/2.54, dpi = 200)
  cat("  wrote ", FIGDIR, "/", FC_FIG, ".pdf and .png\n", sep = "")

}, error = function(e) {
  .fc_withheld <<- paste0("the block stopped: ", conditionMessage(e))
  cat("  *** ", FC_FIG, " NOT DRAWN: ", .fc_withheld, "\n", sep = "")
})
rm(list = intersect(c(".fc", ".fc_raw", ".fc_pf", ".fc_sf", ".fc_sum", ".fc_val",
                      ".fc_gate", ".fc_miss", ".fc_rat", ".fc_over", ".fc_run",
                      ".fc_ns", ".fc_ld", ".fc_a", ".fc_s", ".fc_p", ".fc_x",
                      ".fc_minus"),
                    ls(all.names = TRUE)))

# =============================================================================
# WHAT LANDED
# =============================================================================
cat("\n", strrep("=", 70), "\n", sep = "")
# Report each figure as written this run, stale, or missing.
.T0 <- get0(".FIG_RUN_START", ifnotfound = Sys.time()) - 1

# P2 WAS NOT IN THIS LIST AT ALL, so nothing reported on it either way.
# It is the figure most likely to skip, because its block is gated on a
# panel column while the T1 pair reads csv files that are always there.
.svp_made <- "P4_wage_sample_selection"
# THE alt_ PAIR IS REQUIRED, not optional: the .tex draws it in both
# event-study figures. .alt is kept as an empty vector so the reporting
# branch below stays in place for anything genuinely diagnostic added later.
# SA_paid_own_contrast is required too, for Section 7.1. It is saved
# like the T1 pairs, to FIGDIR with no prefix, so it is looked for there.
.want <- c(.svp_made, FC_FIG)
.alt  <- character(0)
for (.n in c(.want, .alt)) {
  .svp <- .n %in% .svp_made
  .dir <- if (.svp && !isTRUE(PUB)) EXPL_DIR else FIGDIR
  .pre <- if (.svp && !isTRUE(PUB)) EXPL_PREFIX else ""
  .f   <- list.files(.dir, pattern = paste0("^", .pre, .n, "\\."),
                     full.names = TRUE)
  .age <- if (length(.f)) file.info(.f[1])$mtime else NA
  .msg <- if (!length(.f)) {
    if (.n %in% .alt) "not written (diagnostic)" else
      "*** NOT WRITTEN, see the log above"
  } else if (isTRUE(.age >= .T0)) {
    paste("written this run,", basename(.f[1]))
  } else {
    paste0("*** STALE, from ", format(.age, "%Y-%m-%d %H:%M"),
           ". Its block did not run; the file is a previous build")
  }
  cat(sprintf("  %-32s %s\n", .n, .msg))
}
if (nzchar(.fc_withheld))
  cat("  ", FC_FIG, " was not drawn: ", .fc_withheld, ".\n", sep = "")
cat(strrep("=", 70), "\n", sep = "")
cat("  STALE is not a warning about tidiness. The manuscript draws\n")
cat("  whatever is in the folder, so a stale figure is a figure of the\n")
cat("  old panel sitting under a caption written for the new one.\n")
rm(.svp_made, .want, .alt, .dir, .pre, .n, .f, .svp, .T0, .age, .msg,
   .fc_withheld)

# ---------------------------------------------------------------------
# THE FIGURES ARE BUILT INTO FIGDIR AND COPIED TO THE PAPER.
# ---------------------------------------------------------------------
.fig_paper <- if (exists("PAPER_FIGURES", envir = globalenv()))
  get("PAPER_FIGURES", envir = globalenv()) else NA_character_
if (!is.na(.fig_paper) &&
    identical(normalizePath(FIGDIR, winslash = "/", mustWork = FALSE),
              normalizePath(.fig_paper, winslash = "/", mustWork = FALSE))) {
  cat("  written straight into the manuscript's folder; no copy needed.\n")
} else if (exists("sync_paper", mode = "function")) {
  sync_paper("figures")
} else if (!is.na(.fig_paper)) {
  # NOT A COPY. Two folders is what this project keeps paying for, so the
  # remedy is to say which one the .tex will read and let one of them go.
  cat("  *** the figures are in ", FIGDIR, "\n      and the manuscript reads ",
      .fig_paper, "\n      They were NOT copied. Set FIGDIR to the second, or",
      " unset it and let\n      the contract decide, then delete the first.\n",
      sep = "")
} else {
  cat("  no contract and no sync_paper; figures are in ", FIGDIR, ".\n", sep = "")
}
rm(.fig_paper)

# CLOSE ONLY WHAT WAS OPENED.
fg_log_close()
rm(.fg_owns, .fg_sink_before, .fg_msg_before, .fg_log)
if (exists(".fg_dir")) rm(.fg_dir)
