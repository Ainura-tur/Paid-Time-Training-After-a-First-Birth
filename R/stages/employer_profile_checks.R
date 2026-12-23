# =============================================================================
# employer_profile_checks.R: two results on the employed event-study sample.
#   1. Before the birth: the shares of employed future mothers who train in paid
#      time only, in their own time only or in both, in the three waves before the
#      birth (the first column of the table of the four groups), and the share of
#      own-time reports that also record paid-time training.
#   2. The same employer: the static estimate without person-waves after a change
#      of employer since the birth, by HILDA's life-event item and by employer
#      tenure (Online Appendix F.1).
#
# Inputs: the event roster `ev`, which 03a writes.
# Outputs: empcheck_G_owntime_split.csv, empcheck_G_owntime_summary.csv and
#   empcheck_F_stable_employer.csv in output/designs, the keys Grown.* and
#   Grownsum.*, and a log.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(fixest) })

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

if (!exists("td_frame", mode = "function")) source("00_contract.R")
if (!exists("pn_register_csv", mode = "function")) source("paper_numbers.R")
td_log_open("employer_profile_checks.R")

local({
  rule <- function(x) cat("\n", strrep("=", 76), "\n", x, "\n", strrep("=", 76), "\n", sep = "")
  td_require("ev", context = "employer_profile_checks.R")
  ev <- td_get("ev")
  bt <- attr(ev, "build_tag"); if (is.null(bt)) bt <- NA_character_
  # The birth wave; never-treated people have none.
  ev$birth <- ifelse(ev$cohort < 10000, as.numeric(ev$cohort), NA_real_)
  cat("  event-study sample: ", format(nrow(ev), big.mark = ","), " person-waves, ",
      format(n_distinct(ev$person_id), big.mark = ","), " people\n", sep = "")

  # ---- 1. training before the birth ------------------------------------------
  rule("1. Training of employed future mothers, the three waves before the birth")
  b <- ev[ev$employed %in% 1 & !is.na(ev$jttpewt_any) & !is.na(ev$jttpeot_any) &
            ev$female %in% 1 & !is.na(ev$birth) & ev$wave >= ev$birth - 3 & ev$wave < ev$birth, ]
  paid <- b$jttpewt_any == 1; own <- b$jttpeot_any == 1
  split <- data.frame(part = c("pure_own", "mixed", "released_alone"),
                      base_rate = c(mean(!paid & own), mean(paid & own), mean(paid & !own)),
                      stringsAsFactors = FALSE)
  total <- data.frame(item = "owntime_arm", mixed_base_pct = 100 * sum(paid & own) / sum(own),
                      stringsAsFactors = FALSE)
  cat(sprintf("  %s person-waves. Own time only %.3f, both %.3f, paid time only %.3f.\n",
              format(nrow(b), big.mark = ","), split$base_rate[1], split$base_rate[2], split$base_rate[3]))
  cat(sprintf("  %.1f percent of own-time reports also record paid-time training.\n", total$mixed_base_pct))
  utils::write.csv(split, td_out("designs", "empcheck_G_owntime_split.csv"), row.names = FALSE)
  utils::write.csv(total, td_out("designs", "empcheck_G_owntime_summary.csv"), row.names = FALSE)
  pn_register_csv(split, prefix = "Grown", part = "G_roster_owntime_split", script = "employer_profile_checks.R",
                  build_tag = bt, id = "part", digits = c(base_rate = 3))
  pn_register_csv(total, prefix = "Grownsum", part = "G_roster_owntime_summary",
                  script = "employer_profile_checks.R", build_tag = bt, id = "item",
                  digits = c(mixed_base_pct = 1))

  # ---- 2. the same employer ----------------------------------------------------
  # event_job_change is 2 in a wave whose report covers a change of employer.
  # Tenure with the current employer falls when a person starts with a new one.
  # Each count runs from the birth on, over all of a person's waves in order.
  rule("2. The static estimate with the same employer since the birth")
  g <- ev %>% arrange(person_id, wave) %>% group_by(person_id) %>%
    mutate(post    = as.integer(!is.na(birth) & wave >= birth),
           changed = cumsum(as.integer(event_job_change %in% 2) * post),
           reset   = cumsum(as.integer(!is.na(dplyr::lag(tenure_employer)) &
                                         tenure_employer < dplyr::lag(tenure_employer) & post == 1))) %>%
    ungroup() %>% filter(employed == 1, !is.na(jttpewt_any))
  static <- function(d, label) {
    m <- feols(jttpewt_any ~ post + post:female | person_id + female^wave, data = d, cluster = ~person_id)
    i <- grep("post:female", names(coef(m)))[1]
    data.frame(sample = label, est = unname(coef(m)[i]), se = unname(sqrt(diag(stats::vcov(m)))[i]),
               n = stats::nobs(m), persons = n_distinct(d$person_id),
               treated = n_distinct(d$person_id[!is.na(d$birth)]), stringsAsFactors = FALSE)
  }
  same <- rbind(static(g, "all employed (reference)"),
                static(filter(g, changed == 0), "no job change since the birth"),
                static(filter(g, reset == 0), "employer tenure never resets"))
  same$t <- same$est / same$se
  same$pct_of_reference <- round(100 * same$est / same$est[1], 1)
  same$frame <- "event sample"
  print(same, row.names = FALSE, digits = 4)
  cat("  Staying with an employer is itself an outcome of the birth, so these rows\n",
      "  describe continuing jobs; they do not remove selection.\n", sep = "")
  utils::write.csv(same, td_out("designs", "empcheck_F_stable_employer.csv"), row.names = FALSE)
  cat("  wrote empcheck_G_owntime_split.csv, empcheck_G_owntime_summary.csv and\n",
      "  empcheck_F_stable_employer.csv\n", sep = "")
})

td_check_seals("employer_profile_checks.R")
td_log_close()
