# =============================================================================
# w24_calendar_check.R: does HILDA's calendar count leave as time in a job?
#
# The paper uses the share of the last financial year that a person spent in a job
# (_capj) as time with an employer. That needs the calendar to count a spell of
# leave as time in a job. Wave 24 lets us check, because it is the only wave with a
# separate parental leave module. For people who took parental leave, and by days of
# leave in the last twelve months, the script reports the percent of the year spent
# in a job. Section 6.2 quotes two of the numbers: how many people took more than
# 180 days of leave, and their average.
#
# The leave items cover the twelve months before the interview, and xcapj covers the
# last financial year. The two overlap for most of the year but do not coincide.
#
# Input:   the raw Wave 24 file, Combined_x240c.dta, in the folder that
#   HILDA_DATA_DIR names, or the file that HILDA_W24_FILE names. Unweighted, all
#   respondents.
# Outputs: w24_calendar_check.csv in output/results, which holds aggregates only,
#   and a log.
# =============================================================================

suppressPackageStartupMessages({ library(haven); library(dplyr) })

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

if (!exists("td_out", mode = "function")) source("00_contract.R")

W24_FILE <- Sys.getenv("HILDA_W24_FILE",
                       file.path(Sys.getenv("HILDA_DATA_DIR", "dta_files"), "Combined_x240c.dta"))
if (!file.exists(W24_FILE))
  stop("Wave 24 file not found: ", W24_FILE, ". Set HILDA_DATA_DIR to the folder of the raw files, ",
       "or HILDA_W24_FILE to the path of Combined_x240c.dta.", call. = FALSE)
td_log_open("w24_calendar_check.R")

local({
  # xalop is days of paid maternity, paternity, bereavement, family and carer's
  # leave, and xalup days of unpaid leave. The last three say whether the person took
  # parental leave paid by the employer, paid by the government, or unpaid.
  items <- c("xcapj", "xalop", "xalup", "xalplemp", "xalplgov", "xalplupd")
  w24 <- haven::read_dta(W24_FILE, col_select = dplyr::any_of(items))
  gone <- setdiff(items, names(w24))
  if (length(gone)) stop("Missing from ", basename(W24_FILE), ": ", paste(gone, collapse = ", "), call. = FALSE)
  cat("  ", format(nrow(w24), big.mark = ","), " respondents. The items, as the file labels them:\n", sep = "")
  for (v in items) cat(sprintf("    %-9s %s\n", v, c(attr(w24[[v]], "label"), "(no label)")[1]))

  # Negative values are HILDA's codes for questions not asked or not answered.
  w24 <- as.data.frame(lapply(haven::zap_labels(w24), function(v) { v <- as.numeric(v); v[v < 0] <- NA; v }))
  if (any(w24$xcapj > 100, na.rm = TRUE))
    cat("  *** ", sum(w24$xcapj > 100, na.rm = TRUE), " value(s) of xcapj are above 100 percent.\n", sep = "")

  # A person with both leave items missing counts as zero days, which affects only the
  # row for zero days.
  days <- rowSums(w24[, c("xalop", "xalup")], na.rm = TRUE)
  took <- with(w24, xalplemp %in% 1 | xalplgov %in% 1 | xalplupd %in% 1)
  bins <- cut(days, c(-1, 0, 30, 90, 180, 400))
  by_group <- function(f) c(f(w24$xcapj[took]), as.numeric(tapply(w24$xcapj, bins, f)))
  tab <- data.frame(
    group       = c("took parental leave", paste("leave days", levels(bins))),
    persons     = c(sum(took), as.integer(table(bins))),
    with_capj   = as.integer(by_group(function(x) sum(!is.na(x)))),
    mean_capj   = round(by_group(function(x) mean(x, na.rm = TRUE)), 1),
    median_capj = round(by_group(function(x) stats::median(x, na.rm = TRUE)), 1),
    stringsAsFactors = FALSE)
  cat("\n  Percent of the last financial year in a job, by group:\n")
  print(tab, row.names = FALSE)
  cat("  ", format(sum(is.na(w24$xalop) & is.na(w24$xalup)), big.mark = ","),
      " people have both leave items missing and count as zero days.\n", sep = "")
  utils::write.csv(tab, td_out("results", "w24_calendar_check.csv"), row.names = FALSE)
  cat("  wrote w24_calendar_check.csv\n")

  long <- tab[tab$group == "leave days (180,400]", ]
  cat(sprintf("\n  More than 180 days of leave: %d people, in a job for %.1f percent of the year.\n",
              long$persons, long$mean_capj))
  cat(if (long$persons %in% 16 && isTRUE(abs(long$mean_capj - 96.5) < 0.05))
        "  both numbers in the paper agree\n" else
          "  *** the paper says 16 people and 96.5 percent\n")
})

td_check_seals("w24_calendar_check.R")
td_log_close()
