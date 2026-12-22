# =====================================================================
# reconcile_pre_birth_base.R reconciles the pre-birth employer-financed base
# rate, and writes the csvs behind several counts that the text quotes: the
# base by block, the unmatched birth transitions, experience at the first birth
# and the never-treated birth reports.
# =====================================================================

suppressPackageStartupMessages({
  library(dplyr)
})

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

# --- logging ---------------------------------------------------------------
.rp_log <- exists("td_log_open", mode = "function")
if (.rp_log) {
  .rp_sink0 <- sink.number()
  .rp_try <- try(td_log_open("reconcile_pre_birth_base.R"), silent = TRUE)
  if (inherits(.rp_try, "try-error")) {
    cat("  td_log_open() failed: ", conditionMessage(attr(.rp_try, "condition")),
        "\n  Output goes to the console only.\n", sep = "")
  } else {
    .rp_f <- if (exists(".TD_LOG") && exists("file", envir = .TD_LOG))
      get("file", envir = .TD_LOG) else NA_character_
    if (is.na(.rp_f))
      cat("  no registry log is open; output is console only.\n")
    else if (grepl("reconcile_pre_birth_base", basename(.rp_f)))
      cat("  log: ", .rp_f,
          if (.rp_sink0 > 0)
            paste0("\n  (", .rp_sink0, " sink(s) were already open when this",
                   " started; the td_log_open line above says what it did",
                   " with them)") else "",
          "\n", sep = "")
    else
      cat("  writing into the caller's log: ", .rp_f, "\n", sep = "")
    rm(.rp_f)
  }
  rm(.rp_sink0, .rp_try)
} else {
  cat("  no contract loaded, so there is no log. Output is console only.\n")
}

# --- THE BODY RUNS INSIDE tryCatch(finally = close) -----------------------
# source() has no exit hook, so an error below would otherwise skip the close
# and leave this file's sink open, which is how every orphan sink in this
# project arose. finally runs on success and on error, the error still
# propagates after it, and top-level assignments still land in the global
# environment, where the waterfall's add() finds `steps`.
.rp_ok <- FALSE
tryCatch({

PRE_LO <- -3L
PRE_HI <- -1L

# --- WHERE THE FIVE CSVs GO ------------------------------------------
.rp_dir <- if (exists("DIR_DESIGNS") && is.character(DIR_DESIGNS) &&
               nzchar(DIR_DESIGNS)) DIR_DESIGNS else "."
if (!identical(.rp_dir, ".")) dir.create(.rp_dir, showWarnings = FALSE,
                                         recursive = TRUE)
OUT        <- file.path(.rp_dir, "reconcile_pre_birth_base.csv")
OUT_BLOCKS <- file.path(.rp_dir, "reconcile_pre_birth_base_blocks.csv")
cat("Writing to  :", .rp_dir,
    if (identical(.rp_dir, ".")) "  (no contract loaded)" else "", "\n")

# ---------------------------------------------------------------------
# The frame. Prefer the sealed accessor; fall back to an ambient panel.
# ---------------------------------------------------------------------
.p <- if (exists("td_frame", mode = "function")) {
  td_frame(need_cols = c("person_id", "wave", "female", "employed",
                         "ever_parent"))
} else if (exists("panel")) {
  get("panel", envir = globalenv())
} else {
  stop("No panel. Source 00_contract.R or load the panel first.")
}
.p <- as.data.frame(.p)

cat(sprintf("Frame: %s person-waves, %s persons\n",
            format(nrow(.p), big.mark = ","),
            format(dplyr::n_distinct(.p$person_id), big.mark = ",")))

# ---------------------------------------------------------------------
# Two cohort rules, kept separate on purpose.
#
# rule A is 03_common.R: drop anyone already a parent at entry, birth
# wave is the first wave the indicator is 1.
# rule B is paid_own_divergence.R: the first positive first
# difference, with first()/last() endpoints and no missing filter.
# ---------------------------------------------------------------------
coh_A <- .p %>%
  filter(!is.na(ever_parent)) %>%
  arrange(person_id, wave) %>%
  group_by(person_id) %>%
  summarise(ep_at_entry = ever_parent[which.min(wave)],
            ever        = max(ever_parent, na.rm = TRUE),
            birth_wave  = if (any(ever_parent == 1))
              min(wave[ever_parent == 1]) else NA_integer_,
            .groups = "drop") %>%
  filter(ep_at_entry == 0) %>%
  mutate(cohort_A = ifelse(ever == 0, 10000, as.numeric(birth_wave))) %>%
  select(person_id, cohort_A)

coh_B <- .p %>%
  arrange(person_id, wave) %>%
  group_by(person_id) %>%
  summarise(ep_first = first(ever_parent),
            ep_last  = last(ever_parent),
            trans    = { d_ep <- diff(ever_parent)
                         idx  <- which(!is.na(d_ep) & d_ep > 0)
                         if (length(idx)) wave[idx[1] + 1] else NA_integer_ },
            .groups = "drop") %>%
  mutate(cohort_B = case_when(
    !is.na(trans)                                        ~ as.numeric(trans),
    !is.na(ep_first) & ep_first == 0 &
      !is.na(ep_last) & ep_last == 0                     ~ 10000,
    TRUE                                                 ~ NA_real_)) %>%
  select(person_id, cohort_B)

.rule_gap <- coh_A %>%
  full_join(coh_B, by = "person_id") %>%
  summarise(only_A = sum(!is.na(cohort_A) &  is.na(cohort_B)),
            only_B = sum( is.na(cohort_A) & !is.na(cohort_B)),
            both   = sum(!is.na(cohort_A) & !is.na(cohort_B)),
            disagree = sum(!is.na(cohort_A) & !is.na(cohort_B) &
                             cohort_A != cohort_B))
cat("\nCohort rules, person counts:\n"); print(as.data.frame(.rule_gap),
                                              row.names = FALSE)
if (.rule_gap$disagree > 0)
  cat("*** The two rules assign different birth waves to", .rule_gap$disagree,
      "persons. Every step below inherits that. ***\n")

# ---------------------------------------------------------------------
# Training-module waves, the tpanel restriction. Defined here the way the
# divergence script defines it: a wave counts if the employer-financed
# item is observed for anyone in it.
# ---------------------------------------------------------------------
.obs_col <- intersect(c("jttpewt_obs"), names(.p))[1]
.any_col <- intersect(c("jttpewt_any"), names(.p))[1]
.own_obs <- intersect(c("jttpeot_obs"), names(.p))[1]
if (is.na(.any_col)) stop("panel has no jttpewt_any")

tr_waves <- if (!is.na(.obs_col)) {
  .p %>% group_by(wave) %>%
    summarise(ok = any(!is.na(.data[[.obs_col]])), .groups = "drop") %>%
    filter(ok) %>% pull(wave)
} else sort(unique(.p$wave))
cat(sprintf("\nTraining module observed in waves %d-%d (%d of %d).\n",
            min(tr_waves), max(tr_waves), length(tr_waves),
            dplyr::n_distinct(.p$wave)))

# ---------------------------------------------------------------------
# One base, computed on whatever frame and column it is handed.
# ---------------------------------------------------------------------
base_of <- function(d, ycol, cohort_col) {
  k <- d[[cohort_col]]
  d$.rel <- ifelse(!is.na(k) & k < 10000, d$wave - k, NA_real_)
  d <- d[!is.na(d$.rel) & d$.rel >= PRE_LO & d$.rel <= PRE_HI, , drop = FALSE]
  d <- d[!is.na(d[[ycol]]), , drop = FALSE]
  if (!nrow(d)) return(c(n = 0, women = NA_real_, men = NA_real_))
  w <- mean(d[[ycol]][d$female == 1]); m <- mean(d[[ycol]][d$female == 0])
  c(n = nrow(d), women = w, men = m)
}

steps <- list()
add <- function(label, d, ycol, cohort_col) {
  b <- base_of(d, ycol, cohort_col)
  steps[[length(steps) + 1L]] <<- data.frame(
    step = length(steps) + 1L, label = label, column = ycol,
    n = unname(b["n"]), women = round(unname(b["women"]), 4),
    men = round(unname(b["men"]), 4), stringsAsFactors = FALSE)
}

d0 <- .p %>% left_join(coh_A, by = "person_id") %>%
  left_join(coh_B, by = "person_id")

# 0. 03_common.R as written.
add("03_common: rule A, all waves, employed, jttpewt_any",
    filter(d0, employed == 1), .any_col, "cohort_A")

# 1. + the training-wave restriction.
add("+ training waves only",
    filter(d0, employed == 1, wave %in% tr_waves), .any_col, "cohort_A")

# 2. + the divergence cohort rule.
add("+ cohort rule B (diff of ever_parent)",
    filter(d0, employed == 1, wave %in% tr_waves), .any_col, "cohort_B")

# 3. + the gated column.
if (!is.na(.obs_col))
  add("+ jttpewt_obs instead of jttpewt_any",
      filter(d0, employed == 1, wave %in% tr_waves), .obs_col, "cohort_B")

# 4. + listwise on both items of the pair.
if (!is.na(.obs_col) && !is.na(.own_obs))
  add("+ listwise on both _obs items",
      filter(d0, employed == 1, wave %in% tr_waves,
             !is.na(.data[[.obs_col]]), !is.na(.data[[.own_obs]])),
      .obs_col, "cohort_B")

# 5. drop the employment filter: this is the divergence unconditional arm.
if (!is.na(.obs_col) && !is.na(.own_obs))
  add("- employed filter  = pe_gated | unconditional",
      filter(d0, wave %in% tr_waves,
             !is.na(.data[[.obs_col]]), !is.na(.data[[.own_obs]])),
      .obs_col, "cohort_B")

# 6. restore it and drop the self-employed: the employed_only arm.
if (!is.na(.obs_col) && !is.na(.own_obs)) {
  d6 <- filter(d0, employed == 1, wave %in% tr_waves,
               !is.na(.data[[.obs_col]]), !is.na(.data[[.own_obs]]))
  if ("is_self_employed" %in% names(d6))
    d6 <- filter(d6, is.na(is_self_employed) | is_self_employed != 1)
  else
    cat("\nNOTE: is_self_employed absent; step 7 omits the self-employed drop.\n")
  add("+ employed, self-employed dropped = pe_gated | employed_only",
      d6, .obs_col, "cohort_B")
}

tab <- do.call(rbind, steps)
tab$d_women <- c(NA, round(diff(tab$women), 4))
tab$d_men   <- c(NA, round(diff(tab$men),   4))

cat("\n")
cat(strrep("=", 78), "\n")
cat("Pre-birth employer-financed base, k =", PRE_LO, "to", PRE_HI,
    ", treated only\n")
cat(strrep("=", 78), "\n")
print(tab, row.names = FALSE)

cat("\nTargets: 03_common writes 0.2981 women / 0.2046 men",
    "(T0_pre_birth_base_rates.csv).\n")
cat("         divergence prints 0.2867 / 0.1994 unconditional",
    "and 0.3085 / 0.2281 employed.\n")
cat("A residual at the last two rows is a seventh difference nobody has named.\n")

write.csv(tab, OUT, row.names = FALSE)
cat("\nWrote", OUT, "\n")

# =====================================================================
# BLOCK COMPOSITION
# The waterfall shows only two steps move the base.
# =====================================================================
if (!is.na(.obs_col) && !is.na(.own_obs)) {

  block_of <- function(d, ycol, cohort_col, label) {
    k <- d[[cohort_col]]
    d$.rel <- ifelse(!is.na(k) & k < 10000, d$wave - k, NA_real_)
    d <- d[!is.na(d$.rel) & d$.rel >= PRE_LO & d$.rel <= PRE_HI &
             !is.na(d[[ycol]]), , drop = FALSE]
    if (!nrow(d)) return(NULL)
    d %>% group_by(female) %>%
      summarise(block = label, n = n(),
                rate = round(mean(.data[[ycol]]), 4), .groups = "drop") %>%
      select(block, female, n, rate)
  }

  .asked <- filter(d0, wave %in% tr_waves,
                   !is.na(.data[[.obs_col]]), !is.na(.data[[.own_obs]]))

  # Rows the employed filter excludes but the module still reached.
  b_routed <- block_of(filter(.asked, is.na(employed) | employed != 1),
                       .obs_col, "cohort_B", "asked, not flagged employed")

  # Rows DROP_SELFEMP removes from the employed arm.
  b_selfemp <- if ("is_self_employed" %in% names(.asked))
    block_of(filter(.asked, employed == 1, !is.na(is_self_employed),
                    is_self_employed == 1),
             .obs_col, "cohort_B", "employed, self-employed") else NULL

  comp <- bind_rows(b_routed, b_selfemp)
  if (!is.null(comp) && nrow(comp)) {
    cat("\n")
    cat(strrep("-", 78), "\n")
    cat("The two blocks that move the base\n")
    cat(strrep("-", 78), "\n")
    print(as.data.frame(comp), row.names = FALSE)
    cat("\nfemale = 1 is women. `rate` is the employer-financed rate in that\n")
    cat("block, to be read against 0.2981 women / 0.2046 men in the employed\n")
    cat("pre-birth window. A block far below those is what moves the base.\n")
    cat("\nOnline Appendix B quotes this table, under Routing and imputation: the two rows of\n")
    cat("the first block sum to the 321 person-waves asked without being\n")
    cat("flagged employed, and their rates are its 8.5 and 10.0 per cent.\n")
    write.csv(comp, OUT_BLOCKS, row.names = FALSE)
    cat("Wrote", OUT_BLOCKS, "\n")
  }
}


# =====================================================================
# THE BIRTH TRANSITION: what the unmatched transitions are.
.need_v <- c("had_child_this_wave", "had_pregnancy_this_wave",
             "experience_years", "ln_hourly_wage_real")
.miss_v <- setdiff(.need_v, names(.p))
if (length(.miss_v)) {
  cat("\n  Birth-validation blocks skipped; the frame lacks:",
      paste(.miss_v, collapse = ", "), "\n")
} else {
  .tr <- .p %>%
    arrange(person_id, wave) %>%
    group_by(person_id) %>%
    mutate(prev_ep = dplyr::lag(ever_parent),
           bx      = had_child_this_wave,
           bx_next = dplyr::lead(had_child_this_wave),
           px      = had_pregnancy_this_wave,
           px_prev = dplyr::lag(had_pregnancy_this_wave)) %>%
    ungroup() %>%
    filter(!is.na(prev_ep), prev_ep == 0, ever_parent == 1)

  .n_all <- nrow(.tr)
  .n_obs <- sum(!is.na(.tr$bx))
  .n_val <- sum(.tr$bx == 1, na.rm = TRUE)
  cat("\n", strrep("=", 78), "\n", sep = "")
  cat("BIRTH TRANSITION: THE UNMATCHED TRANSITIONS\n")
  cat(strrep("=", 78), "\n", sep = "")
  cat(sprintf("  transitions %s, birth item observed on %s, reporting a birth on %s\n",
              format(.n_all, big.mark = ","), format(.n_obs, big.mark = ","),
              format(.n_val, big.mark = ",")))
  cat(sprintf("  validated: %.1f%% of all transitions, %.1f%% of those with the item\n",
              100 * .n_val / .n_all, 100 * .n_val / .n_obs))
  # THE TARGET IS THE PAPER'S OWN SPLIT. A mismatch warns rather than
  # stops: the sample can legitimately change, but then the classes below
  # describe a different group from the one Section 4 reports.
  if (.n_all != 2704L || .n_obs != 2388L || .n_val != 2102L)
    cat("  *** These do not reproduce 2,704 / 2,388 / 2,102, so the classes\n",
        "      below are not the group behind the paper's 77.7 percent.\n",
        "      Reconcile before quoting them.\n", sep = "")

  .un <- .tr %>%
    filter(is.na(bx) | bx == 0) %>%
    mutate(
      item = ifelse(is.na(bx), "birth item missing", "birth item says no birth"),
      class = dplyr::case_when(
        !is.na(bx_next) & bx_next == 1 ~ "1 birth recorded next wave",
        (!is.na(px) & px == 1) | (!is.na(px_prev) & px_prev == 1) ~
          "2 pregnancy reported",
        !is.na(bx) | !is.na(bx_next) | !is.na(px) | !is.na(px_prev) ~
          "3 observed, no corroboration",
        TRUE ~ "4 no item observed"))

  .tab_v <- .un %>%
    count(item, class, name = "n") %>%
    group_by(item) %>%
    mutate(pct_of_item = round(100 * n / sum(n), 1)) %>%
    ungroup()
  .tot_v <- .un %>%
    count(class, name = "n") %>%
    mutate(item = "all unmatched", pct_of_item = round(100 * n / sum(n), 1))
  .out_v <- bind_rows(.tab_v, .tot_v)
  cat("\n")
  print(as.data.frame(.out_v), row.names = FALSE)

  .sx_v <- .un %>% count(item, female, name = "n")
  cat("\n  by sex (female = 1 is women):\n")
  print(as.data.frame(.sx_v), row.names = FALSE)

  .corr <- sum(.un$class %in% c("1 birth recorded next wave",
                                "2 pregnancy reported"))
  cat(sprintf(paste0("\n  %d of %d unmatched transitions (%.0f%%) are corroborated",
                     " as births, by a\n  birth reported at the next wave or a",
                     " pregnancy reported at or before it.\n"),
              .corr, nrow(.un), 100 * .corr / nrow(.un)))
  cat("  Class 3 is where a household change would sit, and class 4 cannot\n",
      "  be told apart from either. A large class 1 or 2 means that many of the\n",
      "  unmatched transitions are births. It does not say which way the misdated\n",
      "  ones bias the pooled estimate.\n", sep = "")

  OUT_UNMATCHED <- file.path(.rp_dir, "T0v_unmatched_transitions.csv")
  write.csv(.out_v, OUT_UNMATCHED, row.names = FALSE)
  cat("Wrote", OUT_UNMATCHED, "\n")

  # ===================================================================
  # EXPERIENCE AT THE FIRST BIRTH
  .eb <- .tr %>% filter(female == 1)
  .rep28 <- function(x, frame) {
    x <- x[!is.na(x)]
    q <- stats::quantile(x, c(0.25, 0.5, 0.75))
    data.frame(frame = frame, n = length(x),
               median = round(q[[2]], 1), q25 = round(q[[1]], 1),
               q75 = round(q[[3]], 1),
               within_2 = round(100 * mean(abs(x - 10.9) <= 2), 1),
               within_3 = round(100 * mean(abs(x - 10.9) <= 3), 1),
               within_5 = round(100 * mean(abs(x - 10.9) <= 5), 1))
  }
  .out_e <- rbind(
    .rep28(.eb$experience_years, "all mothers at the birth wave"),
    .rep28(.eb$experience_years[!is.na(.eb$ln_hourly_wage_real)],
           "mothers at the birth wave with a wage"))
  cat("\n", strrep("=", 78), "\n", sep = "")
  cat("EXPERIENCE AT THE FIRST BIRTH, AGAINST THE 10.9-YEAR CLAIM\n")
  cat(strrep("=", 78), "\n", sep = "")
  print(.out_e, row.names = FALSE)
  cat("\n  within_k is the percent of first births within k years of 10.9.\n",
      "  'Most' needs more than half within a band a reader would accept.\n",
      "  If the median is close but within_3 is below 50, 'where first births\n",
      "  typically occur' is the defensible wording.\n", sep = "")
  OUT_EXPER <- file.path(.rp_dir, "T0e_experience_at_birth.csv")
  write.csv(.out_e, OUT_EXPER, row.names = FALSE)
  cat("Wrote", OUT_EXPER, "\n")

  rm(.tr, .n_all, .n_obs, .n_val, .un, .tab_v, .tot_v, .out_v, .sx_v, .corr,
     .eb, .rep28, .out_e)

  # -------------------------------------------------------------------
  # NEVER-TREATED BIRTH REPORTS (Online Appendix E.1)
  .nt_ids <- coh_A$person_id[coh_A$cohort_A == 10000]
  .nt <- .p[.p$person_id %in% .nt_ids, , drop = FALSE]
  .nt <- .nt[order(.nt$person_id, .nt$wave), , drop = FALSE]
  .nt$bx <- suppressWarnings(as.numeric(.nt$had_child_this_wave))
  .has_age  <- "age" %in% names(.nt)
  .has_part <- "partnered" %in% names(.nt)
  if (.has_age)  .nt$age       <- suppressWarnings(as.numeric(.nt$age))
  if (.has_part) .nt$partnered <- suppressWarnings(as.numeric(.nt$partnered))
  .nt_pp <- .nt %>%
    group_by(person_id, female) %>%
    summarise(asked     = any(!is.na(bx)),
              reported  = any(bx == 1, na.rm = TRUE),
              first_rep = if (any(bx == 1, na.rm = TRUE))
                            min(wave[which(bx == 1)]) else NA_real_,
              last_wave = max(wave),
              age_rep   = if (.has_age && any(bx == 1, na.rm = TRUE))
                            age[which(bx == 1)[1]] else NA_real_,
              part_rep  = if (.has_part && any(bx == 1, na.rm = TRUE))
                            partnered[which(bx == 1)[1]] else NA_real_,
              pw_asked  = sum(!is.na(bx)),
              pw_rep    = sum(bx == 1, na.rm = TRUE),
              .groups = "drop")
  .out_n <- .nt_pp %>%
    group_by(female) %>%
    summarise(persons           = n(),
              asked             = sum(asked),
              reporting         = sum(reported),
              pct_of_persons    = round(100 * sum(reported) / n(), 1),
              pct_of_asked      = round(100 * sum(reported) / max(sum(asked), 1), 1),
              pct_of_pw_asked   = round(100 * sum(pw_rep) / max(sum(pw_asked), 1), 2),
              report_last_wave  = sum(reported & first_rep == last_wave, na.rm = TRUE),
              report_then_later = sum(reported & first_rep <  last_wave, na.rm = TRUE),
              more_than_one     = sum(pw_rep > 1),
              median_age_report = if (.has_age)
                                    stats::median(age_rep[reported], na.rm = TRUE) else NA_real_,
              partnered_at_report = if (.has_part)
                                    sum(part_rep[reported] == 1, na.rm = TRUE) else NA_real_,
              .groups = "drop") %>%
    mutate(sex = ifelse(female == 1, "women", "men")) %>%
    select(sex, everything(), -female)
  cat("\n", strrep("=", 78), "\n", sep = "")
  cat("NEVER-TREATED BIRTH REPORTS, AGAINST THE 3.7 AND 5.1 PERCENT CLAIM\n")
  cat(strrep("=", 78), "\n", sep = "")
  print(as.data.frame(.out_n), row.names = FALSE)
  cat("\n  E.1 says 3.7 percent for men and 5.1 for women. Whichever pct_ column\n",
      "  reproduces them is the base the paper used. report_then_later counts\n",
      "  people who report a birth, stay in the panel, and are never recorded\n",
      "  with a child: those are the ones E.1 has to explain.\n", sep = "")
  OUT_NEVER <- file.path(.rp_dir, "T0n_never_treated_births.csv")
  write.csv(.out_n, OUT_NEVER, row.names = FALSE)
  cat("Wrote", OUT_NEVER, "\n")
  rm(.nt_ids, .nt, .has_age, .has_part, .nt_pp, .out_n)
}
rm(.need_v, .miss_v)

.rp_ok <- TRUE          # the last line of the body: reaching it IS success
}, finally = {
  # CLOSE ONLY WHAT THIS FILE OPENED, ON EVERY PATH, and say which path.
  # td_log_close() defaults to "completed", so without the flag a run that
  # stopped on a missing frame would be stamped as a success.
  if (isTRUE(.rp_log) && exists("td_log_close", mode = "function"))
    try(td_log_close(if (isTRUE(.rp_ok)) "completed" else "stopped"),
        silent = TRUE)
  rm(.rp_log, .rp_ok)
})
