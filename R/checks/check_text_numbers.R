# =============================================================================
# check_text_numbers.R recomputes the numbers that the paper types.
#
# Most numbers in the paper are registered: a stage writes them to
# paper_numbers.tex and the text prints them from there, so they follow the run.
# The rest are typed. This script takes each typed number, finds or recomputes
# its value from the outputs of the same run, and says whether the two agree at
# the precision the paper prints. It fits no model.
#
# RUN IT LAST: after every other stage and the steps that no driver runs (README
# Section 6). A number whose source is not on disk is reported as NOT CHECKED, never
# as right.
#
# THE TEXT. The script also looks for each passage it checks in the newest LaTeX
# source of the paper, in the folder that MANUSCRIPT names, so a number edited in
# the paper cannot escape the comparison. Without the source it says so and
# compares the numbers only.
#
# NOT CHECKED HERE: numbers that the paper takes from other studies, dates, and
# words such as "about a third".
#
# THE CODE. The log also gives a short fingerprint of every script in the folder,
# so that it shows which code the outputs lie beside.
#
# Inputs: the frame and the event roster (td_frame(), td_get("ev")), and files in
#   output/. TWO_DATES can name the run folder of the two-date package. Where no
#   run folder is found, the script reads paired_four.tex, the table that the
#   package wrote for the paper.
# Outputs: output/diagnostics/text_numbers/text_numbers_against_the_run.csv and a
#   log. Both hold aggregates only, and a count of one to four prints as <5.
# The work runs inside local(), so nothing stays in the session.
# =============================================================================

suppressPackageStartupMessages(library(dplyr))

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

if (!exists("td_frame", mode = "function")) source("00_contract.R")
if (exists("td_log_open", mode = "function"))
  try(td_log_open("check_text_numbers.R"), silent = TRUE)

local({
  out_dir <- td_out("diagnostics", "text_numbers")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  rule <- function(label) cat("\n", strrep("=", 76), "\n", label, "\n", strrep("=", 76), "\n", sep = "")
  num  <- function(x) { x <- unclass(x); attributes(x) <- NULL
    if (is.numeric(x)) x else suppressWarnings(as.numeric(as.character(x))) }

  # ------------------------------------------------------------- the sources
  # Each file is read once. A missing file stops the numbers that need it, not
  # the script. The date of every file read is printed at the end.
  used <- character(0)
  tab <- function(path, name = basename(path)) {
    if (!length(path) || !file.exists(path)) stop("no ", name, call. = FALSE)
    used <<- union(used, path)
    utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  }
  newest <- function(paths) {
    paths <- paths[file.exists(paths)]
    if (length(paths)) paths[which.max(file.mtime(paths))] else character(0)
  }
  designs <- function(f) tab(td_out("designs", f))
  coverage <- function() designs("T0_module_coverage_by_wave.csv")
  profile  <- function() designs("T2_profile_by_event_time.csv")
  union_public <- function(v) { x <- designs("T12_compression_gaps.csv"); x[x$variable == v, ] }
  wage_loss <- function(g) { x <- designs("T0b_missingness_by_group.csv"); x[x$variable == "hourly_wage_clean", g] }
  employer <- function(s) { x <- designs("empcheck_F_stable_employer.csv")
    x[x$frame == "event sample" & x$sample == s, ] }
  leave24 <- function() { x <- tab(td_out("results", "w24_calendar_check.csv"))
    x[x$group == "leave days (180,400]", ] }
  couples_n <- function() { x <- designs("training_ledger.csv"); x$n[x$tag == "T6_couple_x_wave"] }
  birth_wave <- function(sx) {
    x <- tab(newest(Sys.glob(file.path(td_out("diagnostics", "selection"), "*", "counts_by_horizon.csv"))),
             "counts_by_horizon.csv")
    x[x$female == sx & x$k == 0, ]
  }
  # The two-date package's CSV file if its run folder is here. Otherwise the table
  # that the package wrote for the paper (Table 19), with the same numbers to two
  # decimals.
  two_dates <- function(y, col) {
    named <- Sys.getenv("TWO_DATES")
    f <- if (nzchar(named)) file.path(named, "final", "comparison_pp.csv") else
      newest(Sys.glob(file.path(PROJ_ROOT, c("output/two_dates/*", "output/*", "HILDA_paired*", "HILDA_paired*/*"),
                                "final", "comparison_pp.csv")))
    if (nzchar(named) || length(f)) {
      x <- tab(f, "comparison_pp.csv in the folder that TWO_DATES names")
      return(x[x$outcome == y, col])
    }
    f <- newest(file.path(c(td_out("tables"), get0("PAPER_TABLES", ifnotfound = td_out("tables"))), "paired_four.tex"))
    if (!length(f)) stop("neither comparison_pp.csv nor paired_four.tex from the two-date package", call. = FALSE)
    x <- readLines(f, warn = FALSE)
    x <- x[startsWith(x, c(own_only = "Own time only &", own = "Own-time training &",
                           paid = "Paid-time training &")[[y]])]
    v <- num(unlist(regmatches(x, gregexpr("[-+]?[0-9]+[.][0-9]+", x))))
    if (length(v) != 8L) stop("paired_four.tex holds no such row", call. = FALSE)
    used <<- union(used, f)
    v[match(col, paste0(c("main", "aligned", rep(c("paired", "aligned_minus_paired"), each = 3)),
                        c("_estimate", "_estimate", rep(c("_estimate", "_lo", "_hi"), 2))))]
  }
  # A registered number, from whichever stage wrote it last.
  key <- function(k) {
    hit <- NULL
    for (f in Sys.glob(file.path(PROJ_ROOT, "output", "numbers", "*.csv"))) {
      x <- utils::read.csv(f, stringsAsFactors = FALSE)
      if (k %in% x$key) hit <- rbind(hit, data.frame(file = f, value = num(x$value[x$key == k])[1]))
    }
    if (is.null(hit)) stop("no stage registered ", k, call. = FALSE)
    f <- newest(hit$file); used <<- union(used, f); hit$value[hit$file == f]
  }
  wave7 <- function(q) {
    x <- tab(td_out("diagnostics", "wave7", "wave7_against_the_paper.csv"))
    i <- which(trimws(x$quantity) == q[1])
    if (length(i) != 1) stop("no row ", q[1], call. = FALSE)
    x$this_run[i + if (length(q) > 1) as.integer(q[2]) else 0L]
  }

  # ------------------------------------------------------------ the two frames
  rule("The frame and the roster")
  ev <- td_get("ev")
  for (v in c("female", "k", "treated", "employed", "training_module_asked", "any_training",
              "training_self_funded_z"))
    if (v %in% names(ev)) ev[[v]] <- num(ev[[v]])
  cat("  event-study sample: ", format(nrow(ev), big.mark = ","), " person-waves, ",
      format(n_distinct(ev$person_id), big.mark = ","), " people\n", sep = "")
  fr <- td_frame(need_cols = c("person_id", "wave", "female", "ever_parent", "age", "partner_id",
                               "employed", "training_module_asked", "had_child_this_wave",
                               "had_pregnancy_this_wave"),
                 context = "check_text_numbers.R")
  fr <- data.frame(person_id = as.character(fr$person_id), wave = num(fr$wave), female = num(fr$female),
                   ever_parent = num(fr$ever_parent), age = num(fr$age),
                   partner_id = as.character(fr$partner_id), employed = num(fr$employed),
                   asked = num(fr$training_module_asked), birth = num(fr$had_child_this_wave),
                   pregnant = num(fr$had_pregnancy_this_wave), stringsAsFactors = FALSE)

  # Age at the first interview in the panel, for people who are parents by then
  # and for people whose first birth the panel observes.
  first_seen <- fr %>% filter(!is.na(ever_parent)) %>% arrange(person_id, wave) %>% group_by(person_id) %>%
    summarise(parent = ever_parent[1], age = age[1], .groups = "drop")
  birth_seen <- as.character(unique(ev$person_id[ev$treated %in% 1]))
  entry_age <- c(parent = mean(first_seen$age[first_seen$parent %in% 1], na.rm = TRUE),
                 birth  = mean(first_seen$age[first_seen$person_id %in% birth_seen], na.rm = TRUE))

  # First births, dated by the wave in which ever_parent turns on, that HILDA's birth
  # item does not report in that wave: those it reports one wave later, and the others
  # with a pregnancy reported in the birth wave or the wave before.
  unmatched <- fr %>% arrange(person_id, wave) %>% group_by(person_id) %>%
    mutate(before = lag(ever_parent), next_birth = dplyr::lead(birth), expecting = lag(pregnant)) %>%
    ungroup() %>% filter(before %in% 0, ever_parent %in% 1, !birth %in% 1) %>%
    mutate(later = next_birth %in% 1, expected = !later & (pregnant %in% 1 | expecting %in% 1))

  # Heterosexual couples with both partners interviewed in the same wave.
  other <- fr[c("person_id", "wave", "female")]; names(other) <- c("partner_id", "wave", "p_female")
  cw <- fr[!is.na(fr$partner_id) & nzchar(fr$partner_id), ] %>%
    inner_join(other, by = c("partner_id", "wave")) %>% filter(female != p_female) %>%
    mutate(couple = paste(pmin(person_id, partner_id), pmax(person_id, partner_id)))

  # Parents employed at or after the birth but in no wave before it.
  only_after <- function(sx) {
    e <- ev[ev$treated %in% 1 & ev$employed %in% 1 & ev$female %in% sx, ]
    length(setdiff(e$person_id[e$k >= 0], e$person_id[e$k < 0]))
  }
  out_of_work <- ev$female %in% 1 & ev$k %in% 0 & ev$treated %in% 1 & ev$employed %in% 0
  trainee <- ev$employed %in% 1 & ev$training_module_asked %in% 1 & ev$any_training %in% 1

  # The change in the raw gap at the birth wave, with the standard error of a
  # difference between four independent shares.
  raw_step <- function(k) {
    p <- profile(); a <- p[p$k == k, ]; b <- p[p$k == k - 1, ]
    v <- function(r) r$rate_0 * (1 - r$rate_0) / r$n_0 + r$rate_1 * (1 - r$rate_1) / r$n_1
    c(change = a$rate_1 - a$rate_0 - (b$rate_1 - b$rate_0), se = sqrt(v(a) + v(b)))
  }
  leads_500 <- function() { p <- profile(); p[p$k < 0 & p$n_0 > 500 & p$n_1 > 500, ] }

  # ------------------------------------------------------------ the comparison
  rows <- list()
  # where, what: how the log names the number. text: the passage that holds it.
  # paper, digits: the number as printed. tol: for a number that the paper calls
  # approximate. n: the number counts people or person-waves, so a value of one to
  # four is not shown. few: the paper itself says "fewer than five".
  check <- function(where, what, text, paper, run, digits = 0, tol = NULL, n = few, few = FALSE) {
    note <- ""
    v <- tryCatch({ x <- num(run); if (length(x) != 1L) stop("the source has no such row", call. = FALSE); x },
                  error = function(e) { note <<- conditionMessage(e); NA_real_ })
    ok <- if (is.na(v)) NA else if (few) v >= 1 && v <= 4 else
      abs(v - paper) <= (if (is.null(tol)) 0.5 * 10^-digits else tol) + 1e-9
    show <- function(x, d) formatC(x, format = "f", digits = d, big.mark = ",")
    rows[[length(rows) + 1L]] <<- data.frame(
      where = where, what = what, paper = if (few) "<5" else show(paper, digits),
      this_run = if (is.na(v)) "" else if (n && v %in% 1:4) "<5" else show(v, digits + (digits > 0)),
      verdict = if (is.na(ok)) "NOT CHECKED" else if (ok) "agrees" else "DIFFERS",
      note = note, text = text, stringsAsFactors = FALSE)
  }

  s <- "between 20.6 and 23.8 percent"
  check("2.2", "paid-time incidence, lowest wave (%)", s, 20.6, 100 * min(coverage()$rate_pewt), 1)
  check("2.2", "paid-time incidence, highest wave (%)", s, 23.8, 100 * max(coverage()$rate_pewt), 1)
  s <- "between 0.206 and 0.238"
  check("C.4", "paid-time incidence, lowest wave", s, 0.206, min(coverage()$rate_pewt), 3)
  check("C.4", "paid-time incidence, highest wave", s, 0.238, max(coverage()$rate_pewt), 3)
  s <- "Own-time incidence lies between 0.048 and 0.057 up to Wave~19. It falls to 0.036 at Wave~22 and partly recovers to 0.046 at Wave~24."
  own <- function(w) { x <- coverage(); x$rate_peot[x$wave %in% w] }
  check("C.4", "own-time incidence to Wave 19, lowest", s, 0.048, min(own(12:19)), 3)
  check("C.4", "own-time incidence to Wave 19, highest", s, 0.057, max(own(12:19)), 3)
  check("C.4", "own-time incidence, Wave 22", s, 0.036, own(22), 3)
  check("C.4", "own-time incidence, Wave 24", s, 0.046, own(24), 3)
  check("C.4", "employed person-waves not asked", "All but nine employed person-waves were asked.", 9,
        sum(coverage()$gap_emp), n = TRUE)
  check("C.3", "employed person-waves not asked", "and to nine employed person-waves in the event-study sample", 9,
        sum(coverage()$gap_emp), n = TRUE)
  s <- "Of the mothers out of work at the birth wave, 70.8 percent were asked, against 32.0 percent of all person-waves out of work."
  check("C.3", "mothers out of work at the birth wave, asked (%)", s, 70.8,
        100 * mean(ev$training_module_asked[out_of_work] %in% 1), 1)
  check("C.3", "all person-waves out of work, asked (%)", s, 32.0,
        100 * mean(fr$asked[fr$employed %in% 0] %in% 1), 1)

  s <- "falls from 9.3 percentage points in the wave before birth to 0.4 points in the birth wave"
  gap <- function(k) { p <- profile(); p <- p[p$k == k, ]; p$rate_1 - p$rate_0 }
  check("5.2", "raw gap, wave before birth (points)", s, 9.3, 100 * gap(-1), 1)
  check("5.2", "raw gap, birth wave (points)", s, 0.4, 100 * gap(0), 1)
  s <- "At the five leads with more than five hundred person-waves per sex, the women-minus-men gap lies between 0.084 and 0.100."
  check("D", "leads with more than 500 per sex", s, 5, nrow(leads_500()))
  check("D", "raw gap at those leads, lowest", s, 0.084, with(leads_500(), min(rate_1 - rate_0)), 3)
  check("D", "raw gap at those leads, highest", s, 0.100, with(leads_500(), max(rate_1 - rate_0)), 3)
  s <- "It falls by 0.090 (SE 0.025) at the birth wave, the only change between adjacent horizons that is distinguishable from zero, and it recovers to about 0.06 by six years after the birth."
  check("D", "change in the raw gap, birth wave", s, 0.090, -raw_step(0)[["change"]], 3)
  check("D", "  its standard error", s, 0.025, raw_step(0)[["se"]], 3)
  check("D", "changes distinguishable from zero", s, 1,
        sum(vapply(-7:8, function(k) { x <- raw_step(k); abs(x[["change"]]) > 1.96 * x[["se"]] }, NA)))
  check("D", "raw gap six years after the birth", s, 0.06, gap(6), 2)

  s <- "The rate is 37.6 percent of employed person-waves in the public sector against 18.7 outside it, and 36.7 under union coverage against 19.4 without, on 56,751 person-waves."
  check("A.1", "paid-time training, public sector (%)", s, 37.6, union_public("pub_pre")$rate_yes_pct, 1)
  check("A.1", "paid-time training, elsewhere (%)", s, 18.7, union_public("pub_pre")$rate_no_pct, 1)
  check("A.1", "paid-time training, union (%)", s, 36.7, union_public("uni_pre")$rate_yes_pct, 1)
  check("A.1", "paid-time training, no union (%)", s, 19.4, union_public("uni_pre")$rate_no_pct, 1)
  check("A.1", "person-waves, public sector rows", s, 56751, union_public("pub_pre")$n_total, n = TRUE)
  check("A.1", "person-waves, union rows", s, 56751, union_public("uni_pre")$n_total, n = TRUE)

  s <- "The wage sample loses 33.4 percent of mothers' person-waves, against 20.6 percent of never-mothers'."
  check("B.3", "wage missing, mothers (%)", s, 33.4, wage_loss("mothers"), 1)
  check("B.3", "wage missing, never-mothers (%)", s, 20.6, wage_loss("never-mothers"), 1)
  s <- "They enter the panel at an average age of about 40, against 26 for those whose first birth we observe."
  check("B.4", "age at entry, already parents", s, 40, entry_age[["parent"]], tol = 1)
  check("B.4", "age at entry, first birth observed", s, 26, entry_age[["birth"]])
  s <- "9.0 percent report the birth a wave later, and 42.0 percent report a pregnancy at or before the transition."
  check("B.5", "unmatched births reported a wave later (%)", s, 9.0, 100 * mean(unmatched$later), 1)
  check("B.5", "unmatched births with a pregnancy (%)", s, 42.0, 100 * mean(unmatched$expected), 1)
  s <- "6,762 couples and 39,150 couple-waves"
  check("B.7", "couples", s, 6762, n_distinct(cw$couple), n = TRUE)
  check("B.7", "couple-waves", s, 39150, n_distinct(paste(cw$couple, cw$wave)), n = TRUE)
  s <- "The 10,190 person-waves in Table~\\ref{tab:training_main} represent 5,095 matched couple-waves."
  check("B.7", "person-waves, within-couple row", s, 10190, couples_n(), n = TRUE)
  check("B.7", "couple-waves, within-couple row", s, 5095, couples_n() / 2, n = TRUE)
  s <- "Of the 18,711 employed person-waves with training, fewer than five have no answer"
  check("C.2", "employed person-waves with training", s, 18711, sum(trainee), n = TRUE)
  check("C.2", "  with no answer on costs", s, NA, sum(trainee & is.na(ev$training_self_funded_z)), few = TRUE)

  s <- "In Wave~24, the only wave with a separate parental leave module \\citep{HILDAManual24}, the 16 respondents who took more than 180 days of leave in the previous twelve months still report 96.5 percent"
  check("6.2", "respondents with over 180 days of leave", s, 16, leave24()$persons, n = TRUE)
  check("6.2", "  their share of the year in a job (%)", s, 96.5, leave24()$mean_capj, 1)

  s <- "58 mothers and 38 fathers have no employed pre-birth observation"
  check("E.8", "mothers employed only from the birth on", s, 58, only_after(1), n = TRUE)
  check("E.8", "fathers employed only from the birth on", s, 38, only_after(0), n = TRUE)
  s <- "Employed only in the birth wave or later & 58 & 38"
  check("E.8", "mothers employed only from the birth on, Table 17", s, 58, only_after(1), n = TRUE)
  check("E.8", "fathers employed only from the birth on, Table 17", s, 38, only_after(0), n = TRUE)
  s <- "the two-date comparison includes 727 of the 794 mothers and 1,099 of the 1,206 fathers in the employed regression"
  check("E.9", "mothers at the birth wave, two dates", s, 727, birth_wave(1)$paired, n = TRUE)
  check("E.9", "mothers at the birth wave, employed fit", s, 794, birth_wave(1)$fitted, n = TRUE)
  check("E.9", "fathers at the birth wave, two dates", s, 1099, birth_wave(0)$paired, n = TRUE)
  check("E.9", "fathers at the birth wave, employed fit", s, 1206, birth_wave(0)$fitted, n = TRUE)
  s <- "percent of all 1,398 mothers and \\pnfp{100*1099/1310} percent of all 1,310 fathers observed at that wave"
  check("E.9", "mothers observed at the birth wave", s, 1398, birth_wave(1)$roster, n = TRUE)
  check("E.9", "fathers observed at the birth wave", s, 1310, birth_wave(0)$roster, n = TRUE)

  check("5.3", "two dates, own time only (points)", "own time only changes by $+0.1$ points", 0.1,
        two_dates("own_only", "paired_estimate"), 1)
  # Sections 5.3 and E.9 both type this interval, from the paid-time row of Table 19.
  s <- "$-0.72$ to $+1.42$"
  check("5.3", "reweighted less two dates, paid time, lower end", s, -0.72, two_dates("paid", "aligned_minus_paired_lo"), 2)
  check("5.3", "  upper end of the interval", s, 1.42, two_dates("paid", "aligned_minus_paired_hi"), 2)
  s <- "is $-1.03$ points among workers employed at both dates (95 percent bootstrap interval $-3.25$ to $+1.15$)"
  check("E.9", "two dates, all own time (points)", s, -1.03, two_dates("own", "paired_estimate"), 2)
  check("E.9", "  lower end of its interval", s, -3.25, two_dates("own", "paired_lo"), 2)
  check("E.9", "  upper end of its interval", s, 1.15, two_dates("own", "paired_hi"), 2)
  s <- "exceeds the two-date estimate by 0.67 points ($+0.02$ to $+1.31$)"
  check("E.9", "reweighted less two dates, all own time", s, 0.67, two_dates("own", "aligned_minus_paired_estimate"), 2)
  check("E.9", "  lower end of its interval", s, 0.02, two_dates("own", "aligned_minus_paired_lo"), 2)
  check("E.9", "  upper end of its interval", s, 1.31, two_dates("own", "aligned_minus_paired_hi"), 2)

  s <- "gives $-0.105$ (SE $0.019$), and dropping them from the first reported change of employer gives $-0.109$ (SE $0.017$)."
  check("F.1", "same employer, tenure never resets", s, -0.105, employer("employer tenure never resets")$est, 3)
  check("F.1", "  its standard error", s, 0.019, employer("employer tenure never resets")$se, 3)
  check("F.1", "same employer, no reported change", s, -0.109, employer("no job change since the birth")$est, 3)
  check("F.1", "  its standard error", s, 0.017, employer("no job change since the birth")$se, 3)

  # Holm over the six outcomes of tab:multiple_testing and neither.
  holm7 <- function() {
    six <- tab(file.path(PROJ_ROOT, "output", "multiple_testing", "multiple_testing.csv"))
    p7 <- 2 * stats::pnorm(-abs(key("v10.state.sa.neither.pp") / key("v10.state.sa.neither.se.pp")))
    stats::p.adjust(c(num(six$p_raw), p7), "holm")[nrow(six) + 1L]
  }
  check("E.7", "neither below 0.001 in the Holm set of seven (1 = yes)",
        "The additional seven-outcome Holm calculation gives an adjusted $p$-value below 0.001 for neither and its complement.",
        1, as.numeric(holm7() < 0.001))
  se_ratio <- function(k) {
    p <- tab(td_out("diagnostics", "identification", "F_paths.csv")); p <- p[p$outcome == "paid-time training", ]
    p$se[p$event_time == k] / p$se[p$event_time == 0]
  }
  check("E.1", "last year with a standard error under three times year 0",
        "On the training series, this holds through $k=+9$", 9, {
          r <- vapply(0:10, se_ratio, 0); max(which(cumprod(r < 3) == 1)) - 1 })
  # Online Appendix E.4 names the lead with the largest yearly change, says how precise
  # that lead is, and gives in words the one breakdown point that is zero.
  lead_path <- function(o) {
    p <- tab(td_out("diagnostics", "identification", "F_paths.csv")); p <- p[p$outcome == o, ]
    p[match(-8:-2, p$event_time), ]
  }
  largest_from <- function(o) (-8:-2)[which.max(abs(diff(c(lead_path(o)$gap, 0))))]
  s <- "The largest yearly change before the birth is the one from $k=-8$ to $k=-7$"
  check("E.4", "largest yearly change before the birth, from k =", s, -8, largest_from("paid-time training"))
  check("E.4", "  the same for any workplace training", s, -8, largest_from("any workplace training"))
  s <- paste("Only parents with a first birth in Wave~20 or later are observed at $k=-8$,",
             "and the standard errors there exceed four points.")
  check("E.4", "earliest first birth with a person-wave at k = -8", s, 20,
        8 + min(num(ev$wave)[ev$treated %in% 1 & ev$k %in% -8]))
  check("E.4", "both standard errors there above four points (1 = yes)", s, 1,
        as.numeric(100 * min(lead_path("paid-time training")$se[1],
                             lead_path("any workplace training")$se[1]) > 4))
  s <- paste("the interval for any workplace training over all post-birth years",
             "includes zero even for a straight line")
  check("E.4", "breakdown point of M for it, leads from k = -5", s, 0,
        key("idn.rr.any.avg.four.sd.break"), 2)
  check("F.11", "mothers' person-waves at the cap, eleven bands", "which binds for fewer than five of mothers'", NA,
        key("npc.cap.b11.mo.n"), few = TRUE)

  # The panel from Wave 7. wave7_panel.R writes this run's values.
  w7 <- "wave7: "
  s <- "the static estimate is $-0.106$ (SE 0.013) and the Sun--Abraham average $-0.073$ (SE 0.020)"
  q <- "static estimate, employed"
  check("C.5", paste0(w7, q), s, -0.106, wave7(q), 3)
  check("C.5", "  its standard error", s, 0.013, wave7(c(q, 1)), 3)
  q <- "Sun-Abraham average"
  check("C.5", paste0(w7, q), s, -0.073, wave7(q), 3)
  check("C.5", "  its standard error", s, 0.020, wave7(c(q, 1)), 3)
  check("C.5", "  joint test of the leads, p", "The joint test of the leads gives $p = 0.22$ on the longer panel", 0.22,
        wave7(c(q, 2)), 2)
  s <- "The main panel's cohorts give $-0.094$ on the longer panel, while births in Waves 8--12, which carry 41 percent of the post-birth weight, give $-0.043$ (SE 0.035); the difference between the two, 0.051 (SE 0.040), is not significant."
  check("C.5", paste0(w7, "the main panel's cohorts"), s, -0.094, wave7("Sun-Abraham average, the main panel's cohorts"), 3)
  q <- "Sun-Abraham average, births in Waves 8 to 12"
  check("C.5", paste0(w7, "births in Waves 8 to 12"), s, -0.043, wave7(q), 3)
  check("C.5", "  its standard error", s, 0.035, wave7(c(q, 1)), 3)
  check("C.5", "  their share of the weight (%)", s, 41, wave7(c(q, 2)))
  check("C.5", paste0(w7, "new less old cohorts"), s, 0.051, wave7("new less old cohorts"), 3)
  check("C.5", "  its standard error", s, 0.040, wave7(c("new less old cohorts", 1)), 3)
  s <- "Without Wave~11 it gives $p = 0.84$, and the average is $-0.075$ (SE 0.021)."
  q <- "average without Wave 11 and without births in Wave 12"
  check("C.5", paste0(w7, "without Wave 11"), s, -0.075, wave7(q), 3)
  check("C.5", "  its standard error", s, 0.021, wave7(c(q, 1)), 3)
  check("C.5", "  joint test of the leads, p", s, 0.84, wave7(c(q, 2)), 2)
  # The same estimates in the main text, in E.6 and in Table 14.
  births <- "Sun-Abraham average, births in Waves 8 to 12"
  later  <- "Sun-Abraham average, the main panel's cohorts"
  s <- "4.3 points (SE 3.5) against about 9.4 for the later births"
  check("5.2", paste0(w7, "births in Waves 8 to 12 (points)"), s, 4.3, -100 * wave7(births), 1)
  check("5.2", "  its standard error", s, 3.5, 100 * wave7(c(births, 1)), 1)
  check("5.2", paste0(w7, "later births (points)"), s, 9.4, -100 * wave7(later), 1)
  s <- "$-0.043$ (SE 0.035) against $-0.094$ for the later cohorts"
  check("E.6", paste0(w7, "births in Waves 8 to 12"), s, -0.043, wave7(births), 3)
  check("E.6", "  its standard error", s, 0.035, wave7(c(births, 1)), 3)
  check("E.6", paste0(w7, "later cohorts"), s, -0.094, wave7(later), 3)
  s <- "Panel from Wave~7 & $-0.073$ (0.020) & $-0.106$ (0.013)"
  check("E.6", paste0(w7, "Sun-Abraham average, Table 14"), s, -0.073, wave7("Sun-Abraham average"), 3)
  check("E.6", "  its standard error", s, 0.020, wave7(c("Sun-Abraham average", 1)), 3)
  check("E.6", paste0(w7, "static estimate, Table 14"), s, -0.106, wave7("static estimate, employed"), 3)
  check("E.6", "  its standard error", s, 0.013, wave7(c("static estimate, employed", 1)), 3)
  check("C.5", paste0(w7, "top-up sample never asked (%)"),
        "Sixty-three percent of the employed respondents first interviewed in that wave were never asked the module", 63,
        wave7("employed and first seen in Wave 11, never asked the module (%)"))

  res <- do.call(rbind, rows)

  # ------------------------------------------------------- the software named
  rule("The software named in Section 4.3")
  s <- "We estimate the models in R 4.5.2 with version 0.14.2 of the fixest package."
  here <- c(R = as.character(getRversion()), fixest = as.character(utils::packageVersion("fixest")))
  cat("  the paper names R 4.5.2 and fixest 0.14.2; this session has R ", here[["R"]], " and fixest ",
      here[["fixest"]], if (identical(unname(here), c("4.5.2", "0.14.2"))) "  agrees" else "  *** DIFFERS", "\n", sep = "")

  # ------------------------------------------------------------- in the text?
  named <- get0("MANUSCRIPT", ifnotfound = file.path(PROJ_ROOT, "Motherhood_training.tex"))
  tex <- list.files(dirname(named), "^Motherhood_training_v[0-9.]+\\.tex$", full.names = TRUE)
  draft <- numeric_version(sub("^.*_v([0-9.]+)\\.tex$", "\\1", basename(tex)))
  tex <- tex[order(draft, decreasing = TRUE)]
  have_tex <- length(tex) > 0L
  if (have_tex) tex <- tex[1]
  if (have_tex) {
    src <- paste(readLines(tex, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    held <- !nzchar(res$text) | vapply(res$text, grepl, NA, x = src, fixed = TRUE)
    res$verdict[!held] <- "NOT IN THE TEXT"
    if (!grepl(s, src, fixed = TRUE)) cat("  *** the paper no longer holds the sentence on R and fixest\n")
  }

  rule("Each typed number against this run")
  cat(if (have_tex) paste0("  text: ", basename(tex), if (basename(tex) != basename(named))
        paste0(" (00_contract.R names ", basename(named), ")"), "\n\n") else
    "  The LaTeX source is not on disk, so only the numbers are compared.\n\n")
  for (i in seq_len(nrow(res)))
    cat(sprintf("  %-7s%-58s%9s %10s  %s%s\n", res$where[i], res$what[i], res$paper[i], res$this_run[i],
                if (res$verdict[i] == "agrees") "agrees" else paste("***", res$verdict[i]),
                if (nzchar(res$note[i])) paste0(" (", res$note[i], ")") else ""))
  utils::write.csv(res[c("where", "what", "paper", "this_run", "verdict", "note")],
                   file.path(out_dir, "text_numbers_against_the_run.csv"), row.names = FALSE)

  rule("The files read, and when they were written")
  panel <- newest(file.path(PROJ_ROOT, "hilda_panel_data_W12_W24_slim.rds"))
  if (length(panel)) cat("  the panel on disk: ", format(file.mtime(panel), "%Y-%m-%d %H:%M"), "\n", sep = "")
  for (f in sort(used))
    cat("  ", format(file.mtime(f), "%Y-%m-%d %H:%M"), "  ",
        sub(paste0(normalizePath(PROJ_ROOT, winslash = "/"), "/"), "", normalizePath(f, winslash = "/"), fixed = TRUE),
        if (length(panel) && file.mtime(f) < file.mtime(panel)) "   *** OLDER THAN THE PANEL" else "", "\n", sep = "")

  # Comments, spacing and line endings do not count, so two copies of a script get
  # the same fingerprint whenever they hold the same code.
  rule("The scripts in this folder, with a fingerprint of each one's code")
  scripts <- sort(list.files(PROJ_ROOT, pattern = "\\.[Rr]$"))
  prints <- vapply(file.path(PROJ_ROOT, scripts), function(f) tryCatch({
    d <- utils::getParseData(parse(f, keep.source = TRUE, encoding = "UTF-8"))
    t <- tempfile(); on.exit(unlink(t))
    writeLines(enc2utf8(d$text[d$terminal & d$token != "COMMENT"]), t, useBytes = TRUE, sep = "\n")
    x <- readBin(t, "raw", file.size(t)); writeBin(x[x != as.raw(13L)], t)
    substr(unname(tools::md5sum(t)), 1, 8)
  }, error = function(e) "no parse"), "")
  cells <- sprintf("  %s %-38s", prints, scripts)
  for (i in seq(1, length(cells), by = 2)) cat(paste(cells[i:min(i + 1, length(cells))], collapse = ""), "\n", sep = "")

  rule("Verdict")
  n <- table(factor(res$verdict, c("agrees", "DIFFERS", "NOT CHECKED", "NOT IN THE TEXT")))
  cat(sprintf("  %d of %d typed numbers agree with this run.\n", n[["agrees"]], nrow(res)))
  if (n[["DIFFERS"]]) cat("  *** ", n[["DIFFERS"]], " differ. Correct the paper or find out why.\n", sep = "")
  if (n[["NOT CHECKED"]]) cat("  *** ", n[["NOT CHECKED"]], " could not be checked: ",
                              paste(unique(res$note[res$verdict == "NOT CHECKED"]), collapse = "; "), ".\n", sep = "")
  if (n[["NOT IN THE TEXT"]]) cat("  *** ", n[["NOT IN THE TEXT"]],
                                  " belong to passages that the paper no longer holds. Update this script.\n", sep = "")
  if (n[["agrees"]] == nrow(res)) cat("  ALL AGREE\n")
  invisible(NULL)
})

if (exists("td_log_close", mode = "function")) td_log_close()
