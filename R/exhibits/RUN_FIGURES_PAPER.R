# =============================================================================
# RUN_FIGURES_PAPER.R draws two of the paper's figures:
#   P4_wage_sample_selection  the share of parents' person-waves with a valid
#     hourly wage, by years from the birth (Online Appendix B.3);
#   SA_paid_own_contrast      paid-time less own-time training as an event study
#     (Online Appendix F), from the results of 06_inference.R.
# 07, the selection stage and the identification stage draw the others.
# The figures carry no title or note; the LaTeX floats hold them.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(ggplot2) })

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

if (!exists("td_frame", mode = "function")) source("00_contract.R")
td_log_open("RUN_FIGURES_PAPER.R")

local({
  theme_x <- theme_minimal(base_size = 9) +
    theme(panel.grid.minor = element_blank(), strip.text = element_text(size = 8, face = "bold"),
          legend.position = "bottom", legend.title = element_blank())
  # cairo_pdf embeds the fonts, which journal production needs.
  save_figure <- function(p, name) {
    f <- file.path(PAPER_FIGURES, paste0(name, ".pdf"))
    ggsave(f, p, width = 16 / 2.54, height = 10 / 2.54, dpi = 300, device = grDevices::cairo_pdf)
    cat("  wrote ", f, "\n", sep = "")
  }
  signed <- function(k) if (k == 0) "0" else sprintf("%+d", k)
  d <- td_frame(need_cols = c("person_id", "wave", "female", "ever_parent", "hourly_wage_clean"),
                context = "RUN_FIGURES_PAPER")

  # ---- the wage sample ---------------------------------------------------------
  cat("\n--- P4_wage_sample_selection ---\n")
  born <- d %>% filter(!is.na(ever_parent)) %>% arrange(person_id, wave) %>% group_by(person_id) %>%
    summarise(entry = ever_parent[which.min(wave)],
              birth = if (any(ever_parent == 1)) min(wave[ever_parent == 1]) else NA_real_,
              .groups = "drop") %>%
    filter(entry == 0, !is.na(birth))
  w <- d %>% inner_join(born, by = "person_id") %>%
    mutate(k = wave - birth, sex = ifelse(female == 1, "Women", "Men")) %>%
    filter(k >= -8, k <= 8) %>% group_by(sex, k) %>%
    summarise(n = n(), share = mean(!is.na(hourly_wage_clean)), .groups = "drop") %>%
    mutate(pct = 100 * share, se = 100 * sqrt(share * (1 - share) / n)) %>%
    filter(n >= 40)                           # a thinner point would show noise
  print(as.data.frame(w[c("sex", "k", "n", "pct")]), row.names = FALSE, digits = 3)
  colours <- c(Men = "#264653", Women = "#B2182B")
  save_figure(
    ggplot(w, aes(k, pct, colour = sex, fill = sex)) +
      geom_vline(xintercept = -0.5, linetype = "dotted", colour = "grey40") +
      geom_ribbon(aes(ymin = pct - 1.96 * se, ymax = pct + 1.96 * se), alpha = 0.15, colour = NA) +
      geom_line(linewidth = 0.7) + geom_point(size = 1.5) +
      scale_colour_manual(values = colours) + scale_fill_manual(values = colours) +
      scale_x_continuous(breaks = seq(-8, 8, 2)) +
      labs(x = "Years from first birth", y = "With a valid hourly wage (%)") + theme_x,
    "P4_wage_sample_selection")

  # ---- paid-time less own-time training -----------------------------------------
  # Drawn only if 06 reproduced the published estimate on this panel, from files
  # that have not changed since. paper_tables.R tests the same for \SADddATT.
  cat("\n--- SA_paid_own_contrast ---\n")
  path_file <- td_out("diagnostics", "paid_own_path.csv")
  sum_file  <- td_out("diagnostics", "inference_summary.csv")
  why_not <- function() {
    if (!file.exists(path_file) || !file.exists(sum_file)) return("06_inference.R has not run")
    s <- utils::read.csv(sum_file, stringsAsFactors = FALSE)
    r <- s[s$macro %in% "SADddATT", , drop = FALSE]
    if (nrow(r) != 1L) return("inference_summary.csv has no row for the contrast")
    if (!identical(r$status, "ok")) return(paste0("06 marked the contrast \"", r$status, "\""))
    bt <- attr(d, "build_tag")
    if (!is.null(bt) && !identical(as.character(r$build_tag), as.character(bt)))
      return(paste0("06 ran on build ", r$build_tag, ", and this panel is build ", bt))
    utc <- function(x) as.POSIXct(x, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC")
    f <- strsplit(as.character(r$files), "|", fixed = TRUE)[[1]]
    f <- f[!is.na(f) & nzchar(f) & !startsWith(f, "MISSING:")]
    if (!length(f) || any(!file.exists(f))) return("a file that 06 checked against is gone")
    if (any(file.mtime(f) > utc(r$checked)))
      return(paste(paste(basename(f[file.mtime(f) > utc(r$checked)]), collapse = " and "),
                   "changed after 06 checked against it"))
    if (file.mtime(path_file) < utc(r$written) - 1) return("paid_own_path.csv is older than 06's last run")
    ""
  }
  why <- why_not()
  if (nzchar(why)) {
    cat("  *** NOT DRAWN: ", why, ".\n      Run 06_inference.R (REV_BOOT_B=0 is enough), then this file.\n", sep = "")
  } else {
    x <- utils::read.csv(path_file, stringsAsFactors = FALSE) %>%
      transmute(k = as.integer(round(event_time)), est = gap, se = gap_se) %>%
      filter(k >= -8, k <= 9, is.finite(est), is.finite(se)) %>% arrange(k)
    # The window: an event time is drawn while its standard error stays under three
    # times its value at the birth wave (Online Appendix E.1).
    x$ratio <- x$se / x$se[x$k == 0]
    print(transform(x, t = round(est / se, 2), est = round(est, 4), se = round(se, 4), ratio = round(ratio, 2)),
          row.names = FALSE)
    if (any(x$ratio >= 3))
      cat("  *** past the rule for the window at k = ",
          paste(vapply(x$k[x$ratio >= 3], signed, ""), collapse = ", "), "\n", sep = "")
    # Each point is the change from k = -1, so the line passes through zero there.
    x <- rbind(x[c("k", "est", "se")], data.frame(k = -1L, est = 0, se = 0)) %>% arrange(k) %>%
      mutate(lo = est - 1.96 * se, hi = est + 1.96 * se, panel = "Paid-time less own-time training")
    minus <- function(v) gsub("-", "\u2212", format(v, trim = TRUE), fixed = TRUE)
    save_figure(
      ggplot(x, aes(k, est)) +
        geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
        geom_vline(xintercept = -0.5, linetype = 3, linewidth = 0.3) +
        geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#B2182B", alpha = 0.15, colour = NA) +
        geom_line(colour = "#B2182B", linewidth = 0.7) + geom_point(colour = "#B2182B", size = 1.5) +
        facet_wrap(~ panel) +
        scale_x_continuous(breaks = seq(-8, 9, 2), labels = minus) + scale_y_continuous(labels = minus) +
        coord_cartesian(xlim = c(-8, 9)) +
        labs(x = "Years from first birth", y = "Mothers minus fathers") + theme_x,
      "SA_paid_own_contrast")
  }
})

td_check_seals("RUN_FIGURES_PAPER.R")
td_log_close()
