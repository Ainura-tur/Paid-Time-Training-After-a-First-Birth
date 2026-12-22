# =============================================================================
# wave7_panel.R fits the main estimates on a panel that starts in Wave 7. It is
# the source of the numbers in Online Appendix C.5 (sec:oa_w07) and of the row
# "Panel from Wave 7" in tab:robustness. The paper types those numbers, so the
# script compares each of them with its own result and says whether they agree.
#
# THE PANEL. The training module begins in Wave 7 and the paper's panel in Wave
# 12. The script copies the loader, 01_build_panel.R, changes six passages of the
# copy and runs the copy in its own R process and its own folder, wave7/. The
# loader, the main panel and its outputs stay as they are. The six changes:
#   1  WAVES covers 7 to 24;
#   2  the wage index covers Waves 7 to 11 too. Those five values are back-cast
#      from published growth rates. They change real wages in levels only, and
#      no estimate here uses wages;
#   3  the wealth module waves gain Wave 10;
#   4  the wave checkpoints get their own folder;
#   5  the panel gets its own file name;
#   6  so does the loader's closing message.
# Each passage must match exactly once, or the script stops. It reads all
# eighteen waves of the raw release, so the first build is slow. Later runs use
# the file again.
#
# THE FITS copy CS_event_study.R (Sun-Abraham by sex, common cohort weights) and
# 03a (the static difference-in-differences). The main panel comes first and
# must reproduce the published average. Parents with a first birth in Waves 8 to
# 12 are new to the longer panel; the main panel leaves them out because they
# are already parents when it starts. Both groups come from one fit, so their
# difference has an exact standard error.
#
# TWO CHECKS ON WAVE 11. Most of the top-up sample that joined in Wave 11 was
# never asked the training module, and a person never asked is coded as no
# training. The first check leaves those person-waves out; the paper does not
# quote it. The second leaves out Wave 11, and Online Appendix C.5 reports it. It
# must also leave out parents with a first birth in Wave 12: Wave 11 is their
# reference year, and without it their coefficients are not defined, although the
# software still prints some.
#
# Inputs: the frame (td_frame()), and the raw release when the panel has to be
#   built (HILDA_DATA_DIR, as the loader reads it).
# Outputs: output/diagnostics/wave7/ (two csvs of aggregates) and a log.
# Settings:
#   W07_PANEL    a panel on Waves 7 to 24 that already exists
#   W07_REBUILD  1 builds the panel again
# The work runs inside local(), so nothing stays in the session.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(fixest)
})

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

if (!exists("td_frame", mode = "function")) source("00_contract.R")
if (exists("td_log_open", mode = "function"))
  try(td_log_open("wave7_panel.R"), silent = TRUE)
if (!exists("sa_cells", mode = "function") || !exists("sa_common_gap", mode = "function"))
  source("sa_common_weights.R")

# A sealed helper changed before this script ran: restart R and run it again.
td_check_seals("an earlier step in this R session (restart R, then run this script again)")

local({
  out_dir <- td_out("diagnostics", "wave7")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  rule <- function(label) cat("\n", strrep("=", 76), "\n", label, "\n", strrep("=", 76), "\n", sep = "")
  big  <- function(n) format(n, big.mark = ",")
  LEADS <- -8:-2                      # as in the paper's joint test
  FIRST_OLD <- 13                     # the main panel's first birth cohort
  TOPUP <- 11                         # the wave of HILDA's top-up sample

  # The numbers as the paper prints them (v10.23), with their decimals.
  PAPER <- list(
    static_est = c(-0.107, 3), static_se = c(0.013, 3),
    sa_est     = c(-0.075, 3), sa_se     = c(0.020, 3), leads_p = c(0.23, 2),
    old_est    = c(-0.095, 3),
    new_est    = c(-0.046, 3), new_se    = c(0.035, 3), new_weight = c(41, 0),
    diff_est   = c( 0.050, 3), diff_se   = c(0.040, 3),
    no11_est   = c(-0.077, 3), no11_se   = c(0.021, 3), no11_p = c(0.83, 2),
    never_asked = c(63, 0))
  LABEL <- c(
    static_est = "static estimate, employed", static_se = "  its standard error",
    sa_est = "Sun-Abraham average", sa_se = "  its standard error",
    leads_p = "  joint test of the leads, p",
    old_est = "Sun-Abraham average, the main panel's cohorts",
    new_est = "Sun-Abraham average, births in Waves 8 to 12", new_se = "  its standard error",
    new_weight = "  their share of the post-birth weight (%)",
    diff_est = "new less old cohorts", diff_se = "  its standard error",
    no11_est = "average without Wave 11 and without births in Wave 12",
    no11_se = "  its standard error", no11_p = "  joint test of the leads, p",
    never_asked = "employed and first seen in Wave 11, never asked the module (%)")

  # ------------------------------------------------------------- the panel
  rule("The panel on Waves 7 to 24")
  FILE <- "hilda_panel_data_W07_W24_slim.rds"
  home <- file.path(PROJ_ROOT, "wave7")
  rebuild <- identical(Sys.getenv("W07_REBUILD"), "1")
  named <- Sys.getenv("W07_PANEL")
  if (nzchar(named) && !file.exists(named))
    stop("W07_PANEL names a file that does not exist: ", named, call. = FALSE)
  # sandbox_w07/ is where the authors' first build of October 2026 lies.
  have <- c(if (nzchar(named)) named, file.path(home, FILE), file.path(PROJ_ROOT, "sandbox_w07", FILE))
  have <- have[file.exists(have)]
  path <- if (length(have) && !rebuild) have[1] else {
    if (identical(tolower(Sys.getenv("DATA_MODE")), "synthetic"))
      stop("The Wave 7 panel needs the raw HILDA release, so this stage has no synthetic mode.",
           call. = FALSE)
    loader <- c("01_build_panel.R", file.path(PROJ_ROOT, "01_build_panel.R"))
    loader <- loader[file.exists(loader)]
    if (!length(loader)) stop("01_build_panel.R not found from ", getwd(), call. = FALSE)
    x <- sub("\r$", "", readLines(loader[1], warn = FALSE, encoding = "UTF-8"))
    change <- list(
      waves = c("WAVES <- 12:24   # full analysis window; wave 12 = 2012",
                "WAVES <- 7:24   # wave7_panel.R: Waves 7 to 24"),
      index_waves = c("  wave     = 12:24,", "  wave     = 7:24,"),
      index_values = c("  deflator = 149.6 / c(110.9, 114.6, 117.6,                       # W12-14: ABS-confirmed",
                       "  deflator = 149.6 / c(92.3, 96.1, 100.0, 103.1, 107.0,         # W7-11: back-cast",
                       "                       110.9, 114.6, 117.6,                       # W12-14: ABS-confirmed"),
      wealth = c("WEALTH_MODULE_WAVES          <- c(14L, 18L, 22L)",
                 "WEALTH_MODULE_WAVES          <- c(10L, 14L, 18L, 22L)"),
      checkpoints = c("  temp_dir <- file.path(data_dir, \"wave_checkpoints\")",
                      "  temp_dir <- file.path(data_dir, \"wave_checkpoints_w07\")"),
      file = c(".pan_out <- .out_path(\"hilda_panel_data_W12_W24_slim.rds\")",
               paste0(".pan_out <- .out_path(\"", FILE, "\")")))
    hits <- vapply(change, function(ch) sum(x == ch[1]), integer(1))
    if (any(hits != 1L))
      stop("The loader has changed: ", paste(names(change)[hits != 1L], collapse = ", "),
           " must match exactly once. Nothing was run.", call. = FALSE)
    for (ch in change) { i <- which(x == ch[1]); x <- c(x[seq_len(i - 1L)], ch[-1], x[-seq_len(i)]) }
    x <- gsub("Saved hilda_panel_data_W12_W24_slim.rds:", paste0("Saved ", FILE, ":"), x, fixed = TRUE)
    dir.create(home, showWarnings = FALSE, recursive = TRUE)
    copy <- file.path(home, "01_build_panel_W07.R")
    writeLines(c("# Written by wave7_panel.R from 01_build_panel.R. Do not edit.", x), copy, useBytes = TRUE)
    invisible(parse(file = copy, keep.source = FALSE, encoding = "UTF-8"))
    if (identical(Sys.getenv("W07_DRY_RUN"), "1")) {
      cat("  W07_DRY_RUN is 1: the copy of the loader is written and parses. Nothing was run.\n")
      return(invisible(NULL))
    }
    cat("  building; this reads eighteen waves of the raw release\n")
    # A fresh process without the contract, so the loader writes to wave7/.
    rs <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
    cap <- file.path(home, "build_console.log")
    t0 <- Sys.time()
    code <- system2(rs, c("--no-save", "--no-restore", "-e",
                          shQuote(sprintf("setwd(\"%s\"); source(\"01_build_panel_W07.R\")",
                                          normalizePath(home, winslash = "/")))),
                    stdout = cap, stderr = cap)
    if (!identical(as.integer(code), 0L) || !file.exists(file.path(home, FILE)))
      stop("The build failed. See ", cap, call. = FALSE)
    cat(sprintf("  built in %.0f minutes\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
    file.path(home, FILE)
  }
  cat("  panel: ", normalizePath(path, winslash = "/"), "\n  written: ",
      format(file.mtime(path), "%Y-%m-%d %H:%M"), "\n", sep = "")

  # ------------------------------------------- the event sample, as CS builds it
  clean_num <- function(x) { x <- unclass(x); attributes(x) <- NULL
    if (is.numeric(x)) x else suppressWarnings(as.numeric(as.character(x))) }
  NEED <- c("person_id", "wave", "female", "ever_parent", "employed", "jttpewt_any",
            "training_module_asked")
  event_sample <- function(fr, label) {
    miss <- setdiff(NEED, names(fr))
    if (length(miss)) stop(label, " lacks ", paste(miss, collapse = ", "), call. = FALSE)
    p <- data.frame(lapply(stats::setNames(NEED, NEED), function(v) fr[[v]]),
                    stringsAsFactors = FALSE, check.names = FALSE)
    for (v in setdiff(NEED, "person_id")) p[[v]] <- clean_num(p[[v]])
    g <- p %>% group_by(person_id) %>% arrange(wave) %>%
      summarise(first = first(ever_parent), last = last(ever_parent), first_seen = min(wave),
                birth = { d <- diff(ever_parent); i <- which(!is.na(d) & d > 0)
                          if (length(i)) wave[i[1] + 1] else NA_real_ }, .groups = "drop") %>%
      mutate(cohort = case_when(!is.na(birth) ~ as.double(birth),
                                first == 0 & last == 0 ~ 10000, TRUE ~ NA_real_))
    ev <- p %>% inner_join(select(g, person_id, cohort, first_seen), by = "person_id") %>%
      filter(!is.na(cohort)) %>%
      mutate(treated = as.integer(cohort < 10000),
             post = as.integer(treated == 1 & wave >= cohort), post_f = post * female)
    cat(sprintf("  %s: Waves %d to %d, %s person-waves; event sample %s people, %s with a first birth\n",
                label, min(p$wave), max(p$wave), big(nrow(p)), big(n_distinct(ev$person_id)),
                big(n_distinct(ev$person_id[ev$treated == 1]))))
    as.data.frame(ev)
  }

  # ---------------------------------------------------------------- the fits
  fit <- function(ev) {
    e <- ev[ev$employed %in% 1 & !is.na(ev$jttpewt_any), , drop = FALSE]
    one <- function(sx) feols(jttpewt_any ~ sunab(cohort, wave) | person_id + wave,
                              data = e[e$female == sx, , drop = FALSE], cluster = ~person_id,
                              notes = FALSE, warn = FALSE)
    mw <- one(1); mm <- one(0)
    cw <- sa_cells(mw); cm <- sa_cells(mm)
    st <- feols(jttpewt_any ~ post + post_f | person_id + wave^female, data = e,
                cluster = ~person_id, notes = FALSE, warn = FALSE)
    ct <- fixest::coeftable(st)
    list(cw = cw, cm = cm, all = sa_common_gap(cw, cm), n = stats::nobs(mw) + stats::nobs(mm),
         static = c(est = unname(ct["post_f", 1]), se = unname(ct["post_f", 2])))
  }
  common <- function(r) inner_join(r$cw$cells, r$cm$cells, by = c("g", "k"), suffix = c("_w", "_m"))
  # The post-birth average over some birth cohorts, on the common weights.
  average <- function(r, cohorts = NULL) {
    b <- common(r); b <- b[b$k >= 0, , drop = FALSE]
    total <- sum(b$n_w + b$n_m)
    if (!is.null(cohorts)) b <- b[b$g %in% cohorts, , drop = FALSE]
    mass <- b$n_w + b$n_m; w <- mass / sum(mass)
    aw <- stats::setNames(numeric(nrow(r$cw$cells)), r$cw$cells$term); aw[b$term_w] <- w
    am <- stats::setNames(numeric(nrow(r$cm$cells)), r$cm$cells$term); am[b$term_m] <- w
    list(est = sum(w * (b$est_w - b$est_m)), share = sum(mass) / total, aw = aw, am = am)
  }
  se_of <- function(r, aw, am)
    sqrt(drop(t(aw) %*% r$cw$V %*% aw) + drop(t(am) %*% r$cm$V %*% am))
  leads_p <- function(r) {
    i <- which(r$all$k %in% LEADS)
    b <- r$all$g[i]; V <- r$all$V[i, i, drop = FALSE]
    stats::pchisq(drop(t(b) %*% solve(V, b)), length(i), lower.tail = FALSE)
  }

  rule("The two event samples")
  main <- td_frame(need_cols = NEED, context = "wave7_panel.R")
  long <- readRDS(path)
  tags <- c(main = attr(main, "build_tag"), long = attr(long, "build_tag"))
  if (length(tags) == 2 && !identical(tags[["main"]], tags[["long"]]))
    cat("  *** the panels carry different build tags: ", tags[["main"]], " and ", tags[["long"]],
        ". W07_REBUILD=1 builds the longer one again.\n", sep = "")
  ev12 <- event_sample(main, "main panel"); ev07 <- event_sample(long, "longer panel")
  rm(main, long)

  rule("The main panel must reproduce the published average")
  r12 <- fit(ev12)
  f <- td_out("results", "cs_post_period_att.csv")
  if (!file.exists(f)) stop("Run the master first: ", f, " is missing.", call. = FALSE)
  pub <- utils::read.csv(f, stringsAsFactors = FALSE)
  pub <- pub[pub$sex == "gap" & pub$outcome == "jttpewt_emp", ]
  cat(sprintf("  published %+.4f (SE %.4f), here %+.4f (SE %.4f) on %s person-waves\n",
              pub$att[1], pub$se[1], r12$all$post[["est"]], r12$all$post[["se"]], big(r12$n)))
  if (abs(pub$att[1] - r12$all$post[["est"]]) > 5e-4 || abs(pub$se[1] - r12$all$post[["se"]]) > 5e-4)
    stop("The main panel does not reproduce the published average, so the longer panel is not fitted.",
         call. = FALSE)
  cat("  REPRODUCED: the headline Sun-Abraham average\n")

  rule("The longer panel")
  r07 <- fit(ev07)
  cohorts <- sort(unique(common(r07)$g))
  new <- average(r07, cohorts[cohorts < FIRST_OLD]); old <- average(r07, cohorts[cohorts >= FIRST_OLD])
  whole <- average(r07)
  if (abs(whole$est - r07$all$post[["est"]]) > 1e-8)
    stop("The average rebuilt from the cells differs from sa_common_gap()'s.", call. = FALSE)
  asked <- fit(ev07[ev07$training_module_asked %in% 1, , drop = FALSE])
  r11   <- fit(ev07[ev07$wave != TOPUP & ev07$cohort != TOPUP + 1, , drop = FALSE])
  first11 <- ev07$wave == TOPUP & ev07$first_seen == TOPUP & ev07$employed %in% 1
  treated <- function(ev) n_distinct(ev$person_id[ev$treated == 1])
  got <- c(
    static_est = r07$static[["est"]], static_se = r07$static[["se"]],
    sa_est = r07$all$post[["est"]], sa_se = r07$all$post[["se"]], leads_p = leads_p(r07),
    old_est = old$est,
    new_est = new$est, new_se = se_of(r07, new$aw, new$am), new_weight = 100 * new$share,
    diff_est = new$est - old$est, diff_se = se_of(r07, new$aw - old$aw, new$am - old$am),
    no11_est = r11$all$post[["est"]], no11_se = r11$all$post[["se"]], no11_p = leads_p(r11),
    never_asked = 100 * mean(ev07$training_module_asked[first11] == 0))
  cat(sprintf("  parents with a first birth: %s, against %s on the main panel (%+.0f percent)\n",
              big(treated(ev07)), big(treated(ev12)), 100 * (treated(ev07) / treated(ev12) - 1)))

  # ------------------------------------------------------ two checks on Wave 11
  rule("Two checks on Wave 11")
  na <- average(asked, cohorts[cohorts < FIRST_OLD])
  cat(sprintf("  people never asked the module left out: %+.4f (SE %.4f), leads p = %.3f\n",
              asked$all$post[["est"]], asked$all$post[["se"]], leads_p(asked)))
  cat(sprintf("    births in Waves 8 to 12 only: %+.4f (SE %.4f)\n", na$est, se_of(asked, na$aw, na$am)))
  cat(sprintf("  without Wave 11 and without births in Wave 12: %+.4f (SE %.4f), leads p = %.3f\n",
              r11$all$post[["est"]], r11$all$post[["se"]], leads_p(r11)))

  # ------------------------------------------------------ against the paper
  rule("Each number in the paper against this run")
  tab <- data.frame(quantity = unname(LABEL[names(PAPER)]),
                    paper = vapply(PAPER, `[`, 0, 1), this_run = unname(got[names(PAPER)]),
                    digits = vapply(PAPER, `[`, 0, 2), row.names = NULL)
  tab$agrees <- is.finite(tab$this_run) &
    abs(tab$this_run - tab$paper) <= 0.5 * 10^-tab$digits + 1e-9
  for (i in seq_len(nrow(tab)))
    cat(sprintf("  %-62s %7.*f %10.*f  %s\n", tab$quantity[i], as.integer(tab$digits[i]), tab$paper[i],
                as.integer(tab$digits[i]) + 2L, tab$this_run[i], if (tab$agrees[i]) "agrees" else "*** DIFFERS"))
  utils::write.csv(tab[c("quantity", "paper", "this_run", "agrees")],
                   file.path(out_dir, "wave7_against_the_paper.csv"), row.names = FALSE)
  utils::write.csv(data.frame(
    panel = c("Waves 12 to 24", "Waves 7 to 24", "Waves 7 to 24, never asked left out",
              "Waves 7 to 24, no Wave 11 and no births in Wave 12"),
    static = c(r12$static[["est"]], r07$static[["est"]], asked$static[["est"]], r11$static[["est"]]),
    static_se = c(r12$static[["se"]], r07$static[["se"]], asked$static[["se"]], r11$static[["se"]]),
    sun_abraham = c(r12$all$post[["est"]], r07$all$post[["est"]], asked$all$post[["est"]], r11$all$post[["est"]]),
    sun_abraham_se = c(r12$all$post[["se"]], r07$all$post[["se"]], asked$all$post[["se"]], r11$all$post[["se"]]),
    leads_p = c(leads_p(r12), leads_p(r07), leads_p(asked), leads_p(r11)),
    n = c(r12$n, r07$n, asked$n, r11$n)),
    file.path(out_dir, "wave7_estimates.csv"), row.names = FALSE)
  cat("\n  ", if (all(tab$agrees)) "ALL AGREE: every Wave 7 number in the paper" else
    paste0("*** ", sum(!tab$agrees), " of ", nrow(tab), " numbers differ"), "\n", sep = "")
  cat("  wrote wave7_against_the_paper.csv and wave7_estimates.csv in ", out_dir, "\n", sep = "")
  invisible(NULL)
})

if (exists("td_log_close", mode = "function")) td_log_close()
