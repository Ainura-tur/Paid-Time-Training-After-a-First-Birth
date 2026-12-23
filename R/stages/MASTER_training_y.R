# =============================================================================
# MASTER_training_y.R: the main estimates. In order:
#   1. the event studies of training by sex (training_event_study.R);
#   2. the two parts of the fall in courses: taking any course, and the number of
#      courses among those who take one (Online Appendix F.6);
#   3. the event studies of paid-time training and of wages on common cohort
#      weights, and the tests of the wage path (CS_event_study.R);
#   4. which side moves: mothers and fathers, each against never-treated people of
#      the same sex (Online Appendix F.7);
#   5. the static difference in paid-time training under five treatments of hours
#      (Online Appendix F.11);
#   6. the ledger of the design stages 03a and 03b.
# MASTER_paper_numbers.R registers the numbers that the paper quotes from each.
#
# Run 03a and 03b first: they write the ledger and the event roster `ev`.
# Outputs: the csv and rds files in output/results, and a log.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(fixest) })

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

if (!exists("td_frame", mode = "function") || !exists("td_log_open", mode = "function")) {
  if (!file.exists("00_contract.R")) stop("00_contract.R not found in ", getwd(), ".", call. = FALSE)
  source("00_contract.R")
}
td_log_open("MASTER_training.R")
td_require("ev", context = "MASTER_training_y.R")

# Threads for fixest: N_THREADS, or the processors of a batch job, or up to four.
.threads <- suppressWarnings(as.integer(c(Sys.getenv("N_THREADS"), Sys.getenv("SLURM_CPUS_PER_TASK"))))
.threads <- .threads[!is.na(.threads) & .threads > 0L]
.threads <- if (length(.threads)) .threads[1] else
  min(4L, max(1L, parallel::detectCores(logical = TRUE) - 1L))
fixest::setFixest_nthreads(.threads)
cat(sprintf("  fixest uses %d thread(s)\n", .threads))
rm(.threads)

.rule <- function(x) cat("\n", strrep("=", 78), "\n  ", x, "\n", strrep("=", 78), "\n", sep = "")

# ---- the panel --------------------------------------------------------------
panel <- td_frame(need_cols = c("person_id", "wave", "female", "age", "ever_parent", "employed",
                                "jttpewt_any", "jttpeot_any", "total_courses_z",
                                "ln_hourly_wage_real"),
                  context = "MASTER_training")
if (!exists("compat_panel_check", mode = "function")) source("00compat.R")
compat_panel_check(panel)

# ---- the paper's numbers ---------------------------------------------------
source("MASTER_paper_numbers.R")
mpn_begin(panel)

if (!exists("sa_common_gap", mode = "function")) source("sa_common_weights.R")

# ---- 1. the event studies of training --------------------------------------
.rule("1. Event studies of training, by sex")
source("training_event_study.R")
mpn_module_csv("trpost")
mpn_module_csv("trwin")

# ---- 2. the two parts of the fall in courses -------------------------------
# Everyone asked about training, in work or not: total_courses_z is missing for
# a person-wave that was never asked and zero for one that did not train. Part 1
# is an event study of taking any course; part 2 one of the log number of courses
# among person-waves with at least one. Each part is fitted by sex, and the
# mother-father difference uses common cohort weights.
.rule("2. Courses: taking any, and how many")
local({
  num <- function(x) { x <- unclass(x); attributes(x) <- NULL
    if (is.numeric(x)) x else suppressWarnings(as.numeric(as.character(x))) }

  # The birth wave is the first wave in which ever_parent turns on; people who
  # are parents when first observed have no event time and are left out.
  born <- panel %>% group_by(person_id) %>% arrange(wave) %>%
    summarise(first = first(ever_parent), last = last(ever_parent),
              birth = { d <- diff(ever_parent); i <- which(!is.na(d) & d > 0)
                        if (length(i)) wave[i[1] + 1] else NA_integer_ }, .groups = "drop") %>%
    mutate(cohort = case_when(!is.na(birth) ~ as.double(birth),
                              first == 0 & last == 0 ~ 10000, TRUE ~ NA_real_))
  d <- panel %>% select(person_id, wave, female, total_courses_z) %>%
    inner_join(select(born, person_id, cohort), by = "person_id") %>%
    filter(!is.na(cohort)) %>%
    mutate(wave = as.double(num(wave)), female = num(female), y = num(total_courses_z),
           id = as.integer(factor(person_id))) %>%
    filter(is.finite(y)) %>% as.data.frame()

  gap_of <- function(x, outcome) {
    cells <- lapply(c(women = 1, men = 0), function(s)
      sa_cells(feols(stats::as.formula(paste0(outcome, " ~ sunab(cohort, wave) | id + wave")),
                     data = x[x$female == s, , drop = FALSE], cluster = ~id)))
    sa_common_gap(cells$women, cells$men)$post[c("est", "se")]
  }
  d$any <- as.numeric(d$y > 0)
  some  <- d[d$y > 0, , drop = FALSE]; some$log_n <- log(some$y)
  p1 <- gap_of(d, "any"); p2 <- gap_of(some, "log_n")
  dose <- data.frame(arm = "unconditional", outcome = "total_courses_z",
                     n = nrow(d), n_pos = nrow(some), pos_share = nrow(some) / nrow(d),
                     part1_est = unname(p1[["est"]]), part1_se = unname(p1[["se"]]),
                     part2_log = unname(p2[["est"]]), part2_log_se = unname(p2[["se"]]),
                     part2_pct = 100 * (exp(unname(p2[["est"]])) - 1), stringsAsFactors = FALSE)
  cat(sprintf("  %s person-waves asked, %s with a course\n", format(dose$n, big.mark = ","),
              format(dose$n_pos, big.mark = ",")))
  cat(sprintf("  part 1, any course:                 %+.4f (SE %.4f)\n", dose$part1_est, dose$part1_se))
  cat(sprintf("  part 2, log courses if any:         %+.4f (SE %.4f), %+.1f percent\n",
              dose$part2_log, dose$part2_log_se, dose$part2_pct))
  utils::write.csv(dose, td_out("results", "dosage_decomposition.csv"), row.names = FALSE)
  cat("  wrote dosage_decomposition.csv\n")
})
mpn_module_csv("dose")

# ---- 3. the main estimator, and the wage path ------------------------------
.rule("3. Paid-time training and wages on common cohort weights")
source("CS_event_study.R")
mpn_module_csv("csatt")
mpn_module_csv("wptest")

# ---- 4. which side moves ---------------------------------------------------
# training_event_study.R stores each sex's path against its own never-treated
# controls, and the difference on common cohort weights as "<frame> gap
# <outcome>". The difference therefore need not equal mothers less fathers.
.rule("4. Which side moves")
local({
  te    <- readRDS(td_out("results", "training_event_study_results.rds"))
  sexed <- grep(" (women|men) ", names(te), value = TRUE)
  rows  <- list()
  for (a in unique(sub(" (women|men) .*$", "", sexed)))
    for (o in unique(sub("^\\S+ (women|men) ", "", sexed))) {
      w <- te[[paste(a, "women", o)]]; m <- te[[paste(a, "men", o)]]; g <- te[[paste(a, "gap", o)]]
      if (is.null(w) || is.null(m) || is.null(g)) next
      x <- merge(w[, c("event_time", "att", "se")], m[, c("event_time", "att", "se")],
                 by = "event_time", suffixes = c("_mo", "_fa"))
      i <- match(x$event_time, g$event_time)
      rows[[length(rows) + 1L]] <- data.frame(
        arm = a, outcome = o, k = as.integer(x$event_time),
        mothers = round(x$att_mo, 4), mothers_se = round(x$se_mo, 4),
        fathers = round(x$att_fa, 4), fathers_se = round(x$se_fa, 4),
        gap = round(g$gap[i], 4), gap_se = round(g$se[i], 4), stringsAsFactors = FALSE)
    }
  side <- do.call(rbind, rows)
  side <- side[order(side$arm, side$outcome, side$k), ]
  side$mothers_t <- round(abs(side$mothers / side$mothers_se), 2)
  side$fathers_t <- round(abs(side$fathers / side$fathers_se), 2)
  utils::write.csv(side, td_out("results", "training_decomposition.csv"), row.names = FALSE)
  cat("  At the birth wave:\n")
  print(side[side$k == 0, c("arm", "outcome", "mothers", "mothers_t", "fathers", "fathers_t", "gap")],
        row.names = FALSE)
  cat("  wrote training_decomposition.csv\n")
  mpn_side(te)                                # registered before the rounding above
})

# ---- 5. hours --------------------------------------------------------------
# The static comparison on the event roster, employed person-waves. A is the
# reference. B and C control for full-time status and for usual hours, which the
# birth also changes. D keeps parents who work full time at every observed wave
# from two years before the birth to two years after; E those who do so in the
# three waves before the birth, a condition fixed before the birth.
.rule("5. The static comparison under five treatments of hours")
local({
  ev <- td_get("ev")
  d  <- ev[ev$employed %in% 1 & !is.na(ev$jttpewt_any), , drop = FALSE]
  full_time <- function(lo, hi, at_least) {
    x <- d[d$treated %in% 1 & !is.na(d$k) & d$k >= lo & d$k <= hi & !is.na(d$fulltime_num), ]
    names(which(tapply(x$fulltime_num == 1, as.character(x$person_id), all) &
                  table(as.character(x$person_id)) >= at_least))
  }
  static <- function(x, control, label) {
    m <- feols(stats::as.formula(paste0("jttpewt_any ~ post + post_f", control,
                                        " | person_id + wave^female")),
               data = x, cluster = ~person_id, notes = FALSE, warn = FALSE)
    ct <- coeftable(m)
    data.frame(arm = label, est = unname(ct["post_f", 1]), se = unname(ct["post_f", 2]),
               n = stats::nobs(m), persons = n_distinct(x$person_id), stringsAsFactors = FALSE)
  }
  keep <- function(ids) d[d$treated %in% 0 | as.character(d$person_id) %in% ids, , drop = FALSE]
  hrs <- rbind(
    static(d, "", "A employed (reference)"),
    static(d, " + fulltime_num", "B + full-time status"),
    static(d, " + hours_worked_clean", "C + usual weekly hours"),
    static(keep(full_time(-2, 2, 3)), "", "D full time from two years before to two after"),
    static(keep(full_time(-3, -1, 2)), "", "E full time in the three waves before"))
  hrs$t <- round(hrs$est / hrs$se, 2); hrs$mde <- round(mde(hrs$se), 4)
  print(transform(hrs, est = round(est, 4), se = round(se, 4)), row.names = FALSE)
  utils::write.csv(hrs, td_out("results", "hours_robustness.csv"), row.names = FALSE)
  cat("  wrote hours_robustness.csv\n")
  mpn_hours(hrs)
})

# ---- 6. the ledger of the design stages ------------------------------------
# 03a and 03b seal their point estimates in BLIND_training_estimates.rds and
# write everything else to training_ledger.csv. The status of each row was fixed
# before any estimate was seen.
.rule("6. The ledger of the design stages 03a and 03b")
local({
  ledger <- utils::read.csv(td_out("designs", "training_ledger.csv"), stringsAsFactors = FALSE)
  sealed <- readRDS(td_out("designs", "BLIND_training_estimates.rds"))
  ledger$est <- round(vapply(ledger$tag, function(t)
    if (is.null(sealed[[t]])) NA_real_ else unname(sealed[[t]][1, 1]), 0), 4)
  print(ledger[, intersect(c("tag", "n", "est", "se", "mde", "verdict", "status"), names(ledger))],
        row.names = FALSE)
  mpn_ledger(ledger, sealed, td_out("designs"))
})

mpn_end()
rm(.rule)
cat("\nRun complete\n")
td_check_seals("MASTER_training.R")
td_log_close()
