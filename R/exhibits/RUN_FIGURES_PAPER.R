# =============================================================================
# RUN_FIGURES_PAPER.R  -  the manuscript's figures, and nothing else
# -----------------------------------------------------------------------------
# WAS TWO FILES. RUN_FIGURES_EDA.R was 2,280 lines across sections A to G plus
# a Section P of manuscript candidates, and RUN_FIGURES_PAPER.R was a settings
# wrapper that sourced it. Folded, with A to G removed, this is what the paper
# actually needs.
#
# WHAT THE MANUSCRIPT INCLUDES, checked against \includegraphics in
# Motherhood_training_v5.tex rather than assumed:
#
#   P3_margin_split              extensive against intensive, Section 6.1
#   P4_wage_sample_selection     wage-sample coverage by event time, Section 4
#   alt_T1_ordering_pooled       investment against price, Section 7.2
#   alt_T1_which_side_pooled     mothers against fathers, Section 7.2
#   P2_training_experience_profile   COMMENTED OUT in the manuscript at the
#                                moment, kept here because the float and its
#                                caption are still in the .tex ready to be
#                                uncommented, and because the block warns when
#                                the conditional gap changes sign
#   SA_paid_own_contrast        the financing contrast as an event study,
#                                Section 7.1. v28: new, so the .tex draws it
#                                only once its float is pasted in. Read from
#                                06_inference.R's output and written
#                                only when 06's contrast checks out
#
# v26. THE INVENTORY HAD THE PAIR BACKWARDS, and said so in one place while
# contradicting itself in two others. It listed T1_ordering and
# T1_which_side_moves as the manuscript's Section 7.2 figures and described
# the alt_ pair as "not included by the manuscript". The .tex draws
# alt_T1_ordering_pooled and alt_T1_which_side_pooled and draws neither T1_
# figure: those are its only two event-study \includegraphics lines. Both
# TRAIN_MEASURES (the note field on the second measure) and the manifest at
# the foot of this file already said the alt_ pair is the one drawn and is
# required rather than optional, so the header was the last copy still
# wrong. Corrected here, and the two statements below now agree with it.
#
# ALSO WRITTEN, and not drawn by the manuscript: T1_ordering and
# T1_which_side_moves, the same two figures on the workplace item
# (jttpewt_any) that carries every table and every triple difference in the
# paper. They are not diagnostics kept for curiosity. They are the arm the
# text quotes, so the two must be produced together and compared: the run
# report after the ordering loop is what makes the comparison, and
# Section 4.3 of the .tex cites it.
#
# The two T1 figures were Fig_ordering.R and Fig_which_side_moves.R and were
# folded in at v21.47. Neither file is used any more, and the inventory above
# said otherwise for two versions after the fold.
#
# v-cw. COMMON COHORT WEIGHTS. Every women-minus-men series drawn here is the
# difference formed inside each cohort-by-event cell and averaged on pooled
# cell counts (sa_common_weights.R). This file computes none of it: it reads
# gap and gap_se from training_decomposition.csv and timing_paths.csv, which
# MASTER_training_y.R now fills from the common-weight series, and the
# financing path from 06_inference.R, which forms it the same way.
# The one place the old construction could leak in was the which-side band,
# drawn from the fathers' line to the mothers' line: that is each arm on its
# own weights. It is now drawn as the common-weight gap measured from the
# fathers' line, and the log reports how far the two constructions differ.
#
# P1_interruption_by_group is NOT in the manuscript and is not kept. It was in
# an earlier compile as Figure 2 and the text has since diverged from it.
#
# WHAT WAS DROPPED, AND WHAT THAT COSTS. Sections A to G were diagnostics and
# their findings are already written into the data section: the hours mixture
# and its percentiles (C), the wave-20 break (E), missingness by group (F),
# the sector and union panels (G), overlap and functional form (A, B), and the
# event-time composition checks (D). Those numbers are in the paper and cannot
# now be regenerated from this script. If the panel changes, they are the ones
# to re-derive, and the old file in version control is where to get them.
#
# ONE FIGURES FOLDER. figures/ holds everything. Exploratory renders, which
# this file only produces when PUB is FALSE, take an explore_ prefix so that
# a missing publication PDF can never let \includegraphics resolve to a
# half-sample panel captioned "Not for publication".
#
#   source("RUN_FIGURES_PAPER.R")      # or Rscript RUN_FIGURES_PAPER.R
#
# The settings below are in the file rather than left to the session, because
# RUN_FIGURES_EDA.R took its flags from the caller and `Rscript` starts with
# an empty environment: it defaulted every flag, succeeded, and wrote
# exploratory PNGs with the caption burned in without reporting an error.
# =============================================================================

# ---- settings, asserted here so an invocation cannot default them ----------
if (!exists("PUB"))        PUB        <- TRUE
if (!exists("HALF"))       HALF       <- "both"
if (!exists("PUB_ONLY"))   PUB_ONLY   <- TRUE
if (!exists("PUB_FORMAT")) PUB_FORMAT <- "pdf"
# PUBDIR FOLLOWS FIGDIR, which paths.R sets beside the manuscript. Defaulting
# it to the bare string "figures" resolved against the working directory, so
# svp() wrote P3 and P4 into TG/figures while the four ggsave figures went to
# FIGDIR under wg_latex. That is the split the note at the FIGDIR line warns
# about, arriving from the other side: on 2 September the contract reported
# the T1_* pair as 31 August because it was looking where they no longer were.
if (!exists("PUBDIR"))
  # v26. THE FALLBACK WAS A RELATIVE PATH AND THAT IS WHERE P2, P3 AND P4
  # HAVE BEEN GOING. FIGDIR is not resolved until line ~1397, hundreds of
  # lines below this one, so in a session that has not already set it this
  # test is FALSE and PUBDIR became "figures" relative to the working
  # directory, which is PROJ_ROOT. The manuscript reads
  # els-cas-templates/figures, so the P blocks ran, wrote three current
  # figures to TG/figures, and the staleness check at the foot compared
  # against FIGDIR and correctly called the manuscript's copies stale.
  # Three figures of the new panel under captions written for it, sitting
  # in a folder nothing compiles.
  #
  # THE CONTRACT KNOWS THE ANSWER BEFORE FIGDIR IS COMPUTED. DIR_FIGURES
  # and PAPER_FIGURES are both sealed at load and both resolve to the
  # manuscript's own figures folder, so they are available here. A relative
  # path stays as the last resort for a run with no contract at all, and it
  # is named in the console so it cannot pass unnoticed again.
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


# RUN_FIGURES_explore.R
#
# Exploratory figures, to INFORM the master scripts. Nothing here goes in
# the paper.
#
# -----------------------------------------------------------------------------
# THE ONE RULE THIS SCRIPT ENFORCES: IT RUNS ON THE DISCOVERY HALF ONLY.
#
# Choosing a specification after looking at the data, then estimating it on
# the same data, is the garden of forking paths, and it is exactly how a
# project talks itself into a result that will not replicate. This project
# has already been bitten once: PAPER_ATTENTION 2.22 records a causal forest
# whose variable-importance rankings agreed across halves while its
# predictions ordered people OPPOSITELY, and the ranking agreement read as
# replication until the out-of-sample effect difference was computed
# (+0.0025, SE 0.0567, against an MDE of 0.111).
#
# So: persons are hashed into two halves by person_id, and everything below
# uses the DISCOVERY half. The confirmation half is never touched here and
# should not be looked at until the specification is fixed. The hash matches
# the one used in the forest work so the halves are the same people.
#
# What that buys: a shape seen here can be turned into a modelling decision
# (a spline knot, a subgroup, a functional form) and then estimated on the
# confirmation half honestly. What it does not buy: licence to report
# anything from this script as a finding.
#
# -----------------------------------------------------------------------------
# NO P-VALUES, AND THAT IS DELIBERATE.
#
# Every panel here is a picture or a count. There are no tests, no stars, no
# confidence bands on fitted lines. A p-value computed on data you are
# eyeballing is not a p-value, and printing one invites it to be quoted.
# Bands that DO appear are binomial or bootstrap intervals on the plotted
# means, which describe how well the BIN is estimated, not whether an effect
# exists.
#
# -----------------------------------------------------------------------------
# WHAT EACH SECTION IS FOR
#
#   A. Overlap. Who is comparable to whom. If mothers and childless women do
#      not share support on experience or education, no estimator fixes that
#      and the event study is extrapolating.
#   B. Functional form. The three non-linearities PAPER_ATTENTION already
#      documents (2.8 hump-shaped training-wage profile, 2.9 concave
#      experience profile, 2.19 the cross-partial falling 3.3-fold), drawn
#      so the modelling choice is made on the shape rather than by default.
#   C. Outcome distributions. Why total_courses and not
#      total_training_hours_z: the hours tail is the whole story. C5 is
#      the fee item, which is a training measure rather than an hours
#      one and sits here because C is where the measures are examined.
#   D. Event-time composition. Which people occupy each k cell, since a
#      coefficient path can move because the outcome moves or because the
#      sample does.
#   E. The wave-20 break, which is confounded between a questionnaire
#      renumbering and the pandemic and cannot be separated.
#   F. Coverage and missingness, by wave and by group.
#   P. Candidate MANUSCRIPT figures, gated behind PUB. Four claims the
#      paper currently asserts in prose with no figure behind them.
#
# Writes to figures_explore/. Nothing overwrites a paper figure: Section P
# writes to figures_paper/ and only when PUB is TRUE, which additionally
# requires HALF == "both" so a half-sample panel cannot reach the paper.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(ggplot2); library(tidyr)
})

# =====================================================================
# LOG
#
# v2. THE FIGURES SCRIPT KEPT NO RECORD EITHER. It prints which figures
# it wrote, which it skipped for want of an input, and the settings each
# was drawn under, and none of that survived the session. A figure whose
# provenance is a console line is a figure nobody can date, and this file
# writes into the paper's own figures directory.
#
# Same discipline as the rest of the pipeline: own the sink only when
# nothing else does, record the incoming depth, unwind to it.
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

# ONE FIGURES FOLDER, as of v21.47. There were three: figures_explore for
# the exploratory PNGs, figures_paper for the PUB renders, and figures/ for
# what the manuscript actually reads, which meant collecting a paper's
# exhibits from three places and hand-copying between two of them.
#
# figures_paper and figures/ were the same job done twice, so PUBDIR is now
# figures/ and svp() writes where \includegraphics looks.
#
# THE EXPLORATORY FILES NEEDED A PREFIX BEFORE THEY COULD SHARE IT. svp()
# under PUB = FALSE writes Section P figures under the SAME basenames as the
# publication versions, differing only in extension. Merged without a
# prefix, figures/P1_interruption_by_group.png would sit beside
# figures/P1_interruption_by_group.pdf, and if the PDF were ever missing
# \includegraphics{figures/P1_interruption_by_group} would resolve to the
# PNG in silence, putting "EXPLORATORY, discovery half only. Not for
# publication." under a figure in the compiled paper. EXPL_PREFIX makes that
# impossible and sorts the exploratory panels together in a listing.
# OUTDIR IS NOT THIS SCRIPT'S TO SET. It held "figures" here, and under
# RUN_ALL.R the figures stage runs before verify, so
# verify_manuscript_numbers.R inherited a relative path with no ledger in it
# and died on "Could not locate OUTDIR". Its own header describes this exact
# failure coming from RUN_FIGURES_EDA.R line 78; the fold carried it across.
#
# The exploratory saver wants a directory of its own, so it gets one under a
# name nobody else reads. OUTDIR keeps whatever paths.R set.
# v26. SAME ORDERING FAULT AS PUBDIR ABOVE, same fix. This one is less
# costly because the exploratory saver prefixes its files and nothing
# compiles them, but a discovery figure landing in the manuscript's folder
# or in the project root is still a file somebody has to identify later.
EXPL_DIR <- if (exists("FIGDIR", envir = globalenv()))
  get("FIGDIR", envir = globalenv()) else
    if (exists("DIR_FIGURES") && nzchar(DIR_FIGURES)) DIR_FIGURES else
      if (exists("PAPER_FIGURES") && nzchar(PAPER_FIGURES)) PAPER_FIGURES else
        "figures"
EXPL_PREFIX <- "explore_"

# --- SETTINGS A CALLER CAN OVERRIDE -----------------------------------
# These were plain assignments, and that was a bug with a quiet symptom.
# Setting PUB <- TRUE in the session and then sourcing this file wrote
# FALSE straight back over it, so the run produced exploratory PNGs with
# the "Not for publication" caption burned in and reported no error. The
# only way to turn publication mode on was to edit this file, which is
# not what a setting is for.
#
# Same pattern as .t_flag_note in the 03 design stage, and for the
# same reason: a value inherited from the session is doing exactly what it
# was told, nothing errors, and the only symptom is output that looks
# subtly wrong. So an inherited value is announced.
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

# --- PUBLICATION MODE -------------------------------------------------
# THIS SCRIPT IS QUARANTINED FROM THE PAPER AND THAT IS DELIBERATE. It
# runs on the discovery half, it writes to figures_explore/, and CAP
# stamps every panel "Not for publication". Section P below adds figures
# that ARE candidates for the manuscript, which puts a hole in that wall,
# so the hole has a door on it.
#
# PUB = FALSE, the default, renders Section P into figures_explore/ with
# the exploratory caption like everything else. That is the mode for
# looking at them and deciding whether they earn a place.
#
# PUB = TRUE renders them into figures_paper/ without the caption, and
# REFUSES TO RUN UNLESS HALF == "both". A figure built on half the sample
# and printed in a paper that reports full-sample estimates beside it is
# the failure this project has already had once, in a different form:
# a discovery-half panel read as though it described the estimation
# frame. The guard is a stop() rather than a warning because the output
# of the mistake is a perfectly ordinary-looking figure.
.eda_flag("PUB", FALSE)      # TRUE renders Section P for the manuscript
# PUB_ONLY, on by default under PUB, suppresses the exploratory writes so a
# publication run leaves figures_explore/ exactly as the discovery run left
# it. Set it FALSE to redraw everything on the full sample deliberately.
.eda_flag("PUB_ONLY", TRUE)
.eda_flag("PUBDIR", if (exists("FIGDIR", envir = globalenv()))
                     get("FIGDIR", envir = globalenv()) else "figures")
# "pdf" or "png". PDF for consistency with the manuscript's existing
# figures/T1_ordering.pdf: vector throughout, so nothing in the set is
# resampled at print size and no figure is visibly softer than its
# neighbours. PNG remains available for a quick look. The manuscript loads
# these without an extension, so graphicx picks up whichever exists and a
# change here needs no edit there.
.eda_flag("PUB_FORMAT", "pdf")

# INHERITED IS NOT THE SAME AS INTENDED, and these two are checked.
#
# .eda_flag deliberately keeps a value the caller set, which is what makes
# PUB usable from the console instead of by editing this file. The cost is
# that a TYPO in a caller-set value now survives, where the old plain
# assignment would have quietly corrected it. That cost is real: PUB_FORMAT
# is pasted straight into a filename, so PUB_FORMAT <- "pdg" left in a
# session writes figures the manuscript cannot find, under names nothing
# opens by extension, and ggsave does not always object.
#
# Both settings below are small closed sets, so membership is checkable and
# a value outside the set is a mistake rather than a preference. Checked
# here, before anything is drawn, rather than at the point of writing.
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
# =============================================================================
# SOURCE ORDER: WIDEST FIRST.
# The loader builds training_panel as
#     analysis_sample %>% select(any_of(training_vars))
# so the slim file (analysis_sample) is a strict SUPERSET of the training
# file. An earlier version of this script preferred the training file and
# lost every covariate that training_vars does not name, which is how the
# education column went missing in what was section D: present in the master
# workspace, absent from the narrower file, and the failure looked like a
# loader bug rather than a source-selection one.
#
# Exploration wants breadth, so read the widest source available and say
# which one it was. The training file is a fallback for a machine that
# only has that.
# v2. THE FALLBACK RESOLVED BARE NAMES AND DID NOT SCREEN, which is the
# same defect fixed in CS_event_study.R and training_event_study.R. Two
# copies of the panel exist, so a bare name takes whichever is nearer, and
# a frame loaded here had 134,131 rows where the master hands in 129,544.
# Figures drawn on that frame are not the figures the estimates describe,
# and nothing in the output would say so.
#
# PANEL from paths.R is preferred when it is in scope, since that is the
# one answer to where the panel is. The in-memory branch is unchanged and
# is still first.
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
  #
  # v28. td_frame(d0) WAS A MISCALL, the one CS_event_study.R found at its
  # v13. td_frame's first argument is need_cols, not a frame, so the call
  # errored on every run and the filter with 10 and 35 typed in ran instead.
  # That agreed with the contract only while its bounds were 10 and 35; under
  # TD_SAMPLE_HI=60 the estimates would drop the screen and these figures
  # would keep it. td_apply_sample_rule() takes a frame and applies the
  # contract's bounds; without the contract, its bounds are read if set and
  # 10 and 35 otherwise.
  # v-screen, 14 October (apply_screen_off.R). NO SCREEN BY DEFAULT. The
  # contract's rule is "none" unless TD_SCREEN=on. Without the contract, the
  # hand rule below follows the same setting, with its bounds from
  # TD_SAMPLE_LO and TD_SAMPLE_HI, so the figures use the estimates' rows.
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
#
# The loader builds group_ever from ever_mother, and ever_mother is
# ifelse(female == 1, ever_parent, NA) -- a straight copy of the
# WAVE-VARYING ever_parent, which is 0 before a first birth and 1 from
# the birth wave onward. The loader calls it "absorbing", and it is:
# absorbing means it never switches back. It does NOT mean constant
# within person. The "_ever" suffix and the label "Mothers" both read as
# though it were, which is how three rounds of debugging went past it.
#
# WHAT THAT MEANS FOR EVERY FIGURE CUT BY grp:
#   "Mothers"       = mother-waves, FROM the first birth onward
#   "Never-mothers" = true never-mothers PLUS mothers-to-be BEFORE theirs
#   likewise for fathers and childless men
# So a grp contrast is a before-and-after comparison with never-parents
# stacked into the "before" arm. That is a legitimate descriptive cut and
# several figures here want exactly it. It is NOT a comparison of women
# who become mothers against women who do not, and any panel that tries
# to take a pre-birth slice of the "Mothers" group gets the empty set by
# construction, because that group is defined as post-birth.
#
# grp_life IS the lifetime version, built here because the panel does not
# ship one. It is person-invariant, so a mother's pre-birth waves stay in
# the Mothers arm and the pre-birth question can actually be asked.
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

# v27. THE PAPER'S FIGURES CARRY NO TEXT ABOVE OR BELOW THE PANELS. Emptying
# the caption left the title and subtitle in place, and the two T1 figures
# kept all three, so every figure in the paper had a title in the image
# above the float's own and the T1 pair repeated their notes. The in-image
# copy was in its own style ("per cent", "grey", hyphens for en dashes,
# capitals for emphasis), and its numbers were ones the verifier never
# reads, because it reads only the .tex. One disagreed with the text:
# never-mothers' mean experience, 10.8 years on the wage sample against the
# 10.9 the text quotes.
#
# THE FLOAT OWNS THE WORDS. Its \caption is the title, and its notes carry
# what the subtitles and captions said.
#
# THE STATEMENTS STILL REACH THE LOG. The subtitles are computed from the
# series so that a figure cannot contradict its own claim, and that check is
# worth keeping. So this prints what it removes before removing it, and the
# log is where to read the spans and crossings against the notes.
#
# labs(NULL) drops the text; the blank theme elements make sure no version
# of ggplot2 draws it or keeps its space.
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
  # v27. The paper's copy goes out plain; see .paper_plain(). The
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
# ---------------------------------------------------------------------
# This script runs against whichever panel it finds, and the training
# panel is a SUBSET of analysis_sample built by a second select. A column
# present in the master workspace can be absent from the file, which is
# how educ_years crashed what was section D: visible while developing, missing on
# the saved panel. Resolve names once, up front, and report what is
# missing rather than failing eleven sections in.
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
# =============================================================================
# WHAT EARNS A PLACE HERE. Not every true thing needs a figure. The test
# applied to each of the four below is that the manuscript already ASSERTS
# the claim in prose, the claim does real work in the argument, and no
# table currently shows the shape the prose describes. A figure that
# restates a table is a cost with no return; a figure that lets a reader
# check a sentence they would otherwise have to take on trust is not.
#
# WHAT IS DELIBERATELY ABSENT. The event-study paths are already Figure 1.
# The raw event-time gap is Table 4 and a figure of it would duplicate
# Figure 1's upper panel. Missingness by group is Table 3 and reads
# perfectly well as numbers. The education-experience cross-partial in
# Table 9 would make a good figure and is NOT here, because this script
# has no regression machinery and estimating one inside a figures script
# is how a figures script becomes a second analysis script with no ledger.
#
# P1  the interruption contrast, which is the descriptive foundation of
#     Section 4.2 and the sentence "mothers stand apart"
# P2  the training-experience profile with the group means marked, which
#     is the resolution of the cross-section against event-study tension
#     in Section 4.7 and the answer to the most natural referee objection
# P3  the bimodality of training hours, which is why the paper reports
#     courses rather than hours and drops the conditional dosage design
# P4  wage-sample selection by event time, which is why the paper uses
#     earnings rather than wages for the penalty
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
# Section 4 makes the paper's central measurement argument in two numbers:
# a wage-based design discards 36.2 per cent of mothers' person-waves
# against 18.7 of never-mothers', so the women it drops are exactly those
# whose labour-supply response was largest, and such a design conditions on
# the outcome it is trying to measure. That argument is why the penalty is
# estimated on earnings rather than on wages, which is a choice the reader
# has to accept early and on trust.
#
# The two pooled numbers do not show WHEN the selection opens. By event
# time it opens at the birth wave and does not close, which is a stronger
# statement than either number and is the one the design rests on. A
# reader can then see that the gap in coverage arrives with the event
# rather than being a standing difference between the sexes.
#
# EVENT TIME IS BUILT HERE, the way the 03 design stage builds it and the
# way C5b above does, for the reason given there: diff() misses a
# transition across a missing wave and files the person as never-treated.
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
  # THE WINDOW, NAMED AND MATCHED TO THE OTHERS. This ran k = -4 to +8 while
  # P3 runs -8 to +8 and the two ordering figures -8 to +9, so the paper had
  # a fourth event axis and this one started four years later than the rest.
  # Nothing in the caption said why, and a reader comparing Figure 1 with
  # Figure 2 would have been comparing different leads.
  #
  # THE LEAD EXTENDS SAFELY HERE, unlike the intensive panel in P3. This
  # plots a coverage SHARE over every person-wave in the cell, not a median
  # over trainees, so the binding constraint is the at-risk count rather than
  # a conditional subsample. The block below cuts to the cells that clear
  # MIN_BIN and reports the cut, so a thin lead pulls the drawn range inside
  # this window rather than plotting noise.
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
# FIGDIR IS RESOLVED ONCE. It was assigned here from PUBDIR and then
# hard-coded to "figures" twice below, so the routing this line describes
# was dead and setting PUBDIR would have split the figure set in two: these
# two under "figures" and the svp() renders under PUBDIR.
# v2. THE DESTINATION IS THE MANUSCRIPT'S OWN FOLDER, NOT A BARE STRING.
#
# "figures" resolves against getwd(), so a run from the root wrote TG/figures
# while \includegraphics{figures/...} resolves relative to the .tex and reads
# els-cas-templates/figures. The figures were written and the paper drew the
# previous ones, and the natural repair is to copy them across, which is how
# this project acquired two tables folders, two wage ledgers and two panels.
#
# PAPER_FIGURES is sealed in 00_contract.R beside PAPER_TABLES. An explicit
# FIGDIR still wins, for a caller that means one.
# v3. AN INHERITED FIGDIR IS NOT A CALLER'S CHOICE.
#
# v2 honoured any FIGDIR already in the session on the principle that an
# explicit value wins. The value it found was "figures", left there by THIS
# script's own previous run, so the contract's PAPER_FIGURES lost to a
# default the file had set itself an hour earlier and the figures went to
# TG/figures again. .eda_flag() already distinguishes inherited from intended
# for HALF and PUB, and prints a NOTE for each; FIGDIR had no such guard.
#
# A RELATIVE PATH IS A DEFAULT, AN ABSOLUTE ONE IS A DECISION. Nothing that
# means a particular folder writes "figures" and hopes; paths.R sets a full
# path, and so does the contract. So a relative FIGDIR is discarded in favour
# of PAPER_FIGURES, and an absolute one is kept and reported as inherited.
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

# THE EVENT WINDOW, ONE PAIR FOR BOTH FIGURES.
#
# The rule is the paper's own: a horizon is shown while its standard error
# stays under three times the birth-wave value. On jttpewt, employed-only,
# every series the two figures plot clears that at both edges of this
# window and the training side fails immediately outside it.
#
#            k = -8   k = -7   k = +9   k = +10
#   gap        2.17     1.95     2.47      3.27
#   mothers    2.21     1.89     2.40      3.27
#   fathers    2.09     2.04     2.57      3.27
#   wage       2.04       --     2.69      2.86
#
# THE UPPER CUT IS +9 AND NOT +10. Three of the four series jump to 3.27
# at +10 together, which is the same at-risk cells thinning rather than a
# judgement about any one of them. The training gap there is -0.059
# against a standard error of 0.071, so its interval contains zero and
# also contains the birth-wave estimate; drawn at the right edge it reads
# as the gap having closed, which is the one thing the data cannot say in
# either direction.
#
# THE WAGE SERIES COULD GO TO +10 and does not, because the panels share
# an axis and the binding series governs. The ten-year wage estimate of
# -0.119, which the abstract quotes, is therefore cited from the wage-path
# table rather than drawn, and the figure note has to say so.
#
# NOT +8 EITHER. On this item the fathers' arm clears five per cent at two
# post-birth horizons, k = +2 and k = +9. Cutting at +8 removes one of the
# two points that works against the which-side figure's own title, and a
# window trimmed until an inconvenient point falls outside it is the move
# Section 5.4 spends a page promising not to make.
#
# THE LEAD CUT IS -8, one horizon inside what the rule licenses. It puts
# the largest pre-birth deviations in the picture rather than outside it:
# the training gap is +0.077 at k = -8 and the wage gap +0.067, both the
# biggest lead values in their series and neither distinguishable from
# zero, at |t| = 1.64 and 1.76. A lead window that stops at -6 excludes
# them while the text calls the leads flat, which is conservative in the
# direction that flatters the claim. Drawing them is the stronger position.
# v2. FIG_K_*, NOT K_*. 00compat.R sets K_HI <- 8 for the descriptive window
# and 00_contract.R seals WAGE_K_HI at 10 for the reported wage path; this
# figure draws to +9, the training series' last horizon, because the two
# panels share an axis and the wage series' tenth year is reported in
# Appendix B instead. Three windows, three meanings, and while two of them
# shared the name K_HI the value depended on which file was sourced last.
FIG_K_LO <- -8L
FIG_K_HI <-  9L

# Crossings are read off the series, not asserted: a subtitle that cannot
# contradict its own figure is worth the lines it costs.
#
# A FIRST CROSSING IS NOT A SPAN, and the subtitle was reading one as the
# other. .cross() returned the first horizon at which a series clears five
# per cent, and the string built from it said "significant from k = 0",
# which asserts every later horizon the figure draws. On the training
# series that is false at the right edge: the gap clears at k = 0 and holds
# through k = +8, and at k = +9 the standard error has grown enough that
# the interval contains zero. On the wage series only k = +6 clears inside
# this window; it falls back at +7, +8 and +9 and clears again at +10,
# which is outside what the shared axis draws.
#
# So the run is computed. .sigrun() returns the first significant horizon
# and the end of the CONTIGUOUS run that starts there, which is the only
# span the word "from" can honestly describe.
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
#
# v28. ADDED IN REVISION, for Section 7.1. That section fits equation (es) by
# sex to employer-financed less own-time training within each employed
# person-wave, and quotes the post-birth average and the joint test of the
# leads. This figure draws the path that both numbers summarize: women less
# men, by year from the first birth.
#
# IT DRAWS NOTHING FROM THE PANEL. The SADDD block of 06_inference.R
# writes the path to output/diagnostics/paid_own_path.csv: each
# sex's coefficients, and the gap with standard errors that add the two
# sexes' covariance matrices. The panel's build tag is used only to check the
# path's build. Like the T1 pairs, the figure goes to FIGDIR as pdf and png
# under the name the manuscript uses, through .paper_plain(), in either PUB
# mode.
#
# IT IS DRAWN ONLY WHEN THE TEXT CAN QUOTE IT. paper_tables.R prints
# \SADddATT only if 06 marked its row ok, on this build of the panel, and no
# file 06 checked it against has gone or changed since. The same tests run
# here, so the figure cannot show a path whose average the text withholds.
# One test is the figure's own: the path file must be at least as new as the
# run that wrote the row. 06 writes the path partway through its block, so a
# block that fails before then leaves the old path in place.
#
# THE WINDOW IS THE SHARED ONE, FIG_K_LO to FIG_K_HI, so the three
# event-study figures sit on one axis. The precision rule that set that
# window is printed for this series, not applied: a horizon past it is named
# in the log and still drawn, and the float's note should say so.
#
# A FAILURE HERE DOES NOT STOP THE RUN. The block runs after every other
# figure, and stopping would skip the manifest and the copy to the paper's
# folder for all of them. A failure is reported instead, and the manifest
# repeats it.
# =============================================================================
FC_FIG   <- "SA_paid_own_contrast"
# v-v8, 8 December 2026: "paid-time", as the paper says.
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

  .fc$lo    <- .fc$est - 1.96 * .fc$se
  .fc$hi    <- .fc$est + 1.96 * .fc$se
  .fc$panel <- FC_PANEL
  # A ONE-PANEL FACET, for the strip. It names the outcome the way the
  # ordering figure's strips do, so the y axis can read "Women - men" there
  # and here.
  p <- ggplot(.fc, aes(k, est)) +
    geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
    geom_vline(xintercept = -0.5, linetype = 3, linewidth = 0.3) +
    geom_ribbon(aes(ymin = lo, ymax = hi), fill = FC_COL, alpha = 0.15,
                colour = NA) +
    geom_line(colour = FC_COL, linewidth = 0.7) +
    geom_point(colour = FC_COL, size = 1.5) +
    facet_wrap(~ panel) +
    scale_x_continuous(breaks = seq(FIG_K_LO, FIG_K_HI, 2)) +
    # The axis is the shared window even when an edge horizon is missing.
    coord_cartesian(xlim = c(FIG_K_LO, FIG_K_HI)) +
    labs(x = "Years from first birth", y = "Women \u2212 men",
         title = "The financing contrast around first birth",
         subtitle = .wrap(sprintf(paste(
           "Women minus men, paid-time less own-time training at the",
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
                      ".fc_ns", ".fc_ld", ".fc_a", ".fc_s", ".fc_p", ".fc_x"),
                    ls(all.names = TRUE)))

# =============================================================================
# WHAT LANDED
# =============================================================================
cat("\n", strrep("=", 70), "\n", sep = "")
# THE TWO T1 FIGURES BYPASS svp(). They take no explore_ prefix and are
# always written to FIGDIR in both formats, so checking them against PUB's
# prefix and extension reported both as missing on every non-PUB run: the
# one check meant to catch a missing figure raised a false alarm on the two
# that matter most. Resolved by extension rather than assumed.
# THE CHECK REPORTED ON THE DISK, NOT ON THE RUN, which is how a build
# that skipped three figures reported all of them "written". list.files()
# matches a file from any previous run, so on 6 September at 19:25 the
# four T1 figures rebuilt and P2, P3 and P4 stayed at their 4 September
# 20:11 versions, and the manifest said nothing. A driver that confirms
# what is on disk confirms nothing about what just happened.
#
# .T0 IS TAKEN BEFORE ANY FIGURE IS DRAWN, so a file older than it was
# written by an earlier run whatever its name. One second of slack, for a
# filesystem whose timestamps are coarser than R's.
.T0 <- get0(".FIG_RUN_START", ifnotfound = Sys.time()) - 1

# P2 WAS NOT IN THIS LIST AT ALL, so nothing reported on it either way.
# It is the figure most likely to skip, because its block is gated on a
# panel column while the T1 pair reads csv files that are always there.
.svp_made <- "P4_wage_sample_selection"
# THE alt_ PAIR IS REQUIRED, not optional: the .tex draws it in both
# event-study figures. .alt is kept as an empty vector so the reporting
# branch below stays in place for anything genuinely diagnostic added later.
# v28. SA_paid_own_contrast is required too, for Section 7.1. It is saved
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
# v2. THE FIGURES ARE BUILT INTO FIGDIR AND COPIED TO THE PAPER.
# Nothing here writes into the manuscript's own folder; sync_paper() does
# it, and reports what it copied. If sync_paper is not in scope this file
# was sourced without paths.R, and the figures are in FIGDIR either way.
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
