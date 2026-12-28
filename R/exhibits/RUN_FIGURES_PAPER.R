# =============================================================================
# RUN_FIGURES_PAPER.R draws three of the paper's figures:
#   ch_training_path and selection_paths  the two panels of Figure 1, from the
#     paths that the identification and selection stages saved;
#   P4_wage_sample_selection  the share of parents' person-waves with a valid
#     hourly wage, by years from the birth (Online Appendix B.3);
#   SA_paid_own_contrast      paid-time less own-time training as an event study
#     (Online Appendix F), from the results of 06_inference.R.
# 07 and the identification stage draw the others.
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
  save_figure <- function(p, name, width = 16 / 2.54, height = 10 / 2.54) {
    f <- file.path(PAPER_FIGURES, paste0(name, ".pdf"))
    ggsave(f, p, width = width, height = height, dpi = 300, device = grDevices::cairo_pdf)
    cat("  wrote ", f, "\n", sep = "")
  }
  minus <- function(x) {                   # a true minus sign, and a comma in thousands
    out <- format(x, trim = TRUE, big.mark = ",", justify = "left")
    out[is.na(x)] <- NA
    gsub("-", "\u2212", out, fixed = TRUE)
  }
  signed <- function(k) if (k == 0) "0" else sprintf("%+d", k)

  # ---- Figure 1 ------------------------------------------------------------------
  # Panel (a) draws paid-time training (with a band) and any workplace training (with
  # bars) over own time only, from the identification stage. Panel (b) draws the main
  # paid-time path beside the two-date comparison, over the number of parents employed
  # at both dates, from the last run of the selection stage. The paper prints the two
  # files side by side, so they share one plot size, one scale and one layout, and every
  # axis stands at the same level.
  cat("\n--- ch_training_path and selection_paths: Figure 1 ---\n")
  figure_1 <- function() {
    mode <- if (identical(tolower(Sys.getenv("DATA_MODE")), "synthetic")) "synthetic" else "real"
    file_a <- td_out("diagnostics", "identification", "F_paths.csv")
    runs <- list.dirs(td_out("diagnostics", "selection"), recursive = FALSE)
    runs <- runs[file.exists(file.path(runs, "paths.csv")) &
                 file.exists(file.path(runs, "paired_counts_by_horizon.csv"))]
    runs <- runs[vapply(runs, function(r)
      identical(utils::read.csv(file.path(r, "paths.csv"), nrows = 1)$mode, mode), logical(1))]
    if (!file.exists(file_a) || !length(runs)) {
      cat("  *** NOT DRAWN: ", if (!file.exists(file_a)) "identification_checks.R" else
        "employment_selection_checks.R", " has not run.\n", sep = "")
      return(invisible(NULL))
    }
    run <- runs[which.max(file.mtime(file.path(runs, "paths.csv")))]
    cat("  panel (b) reads ", run, "\n", sep = "")

    small <- 7.2                                  # points, for legends and tick labels
    th <- theme_minimal(base_size = 9) +
      theme(panel.grid.minor = element_blank(), legend.position = "none",
            axis.text = element_text(size = small), plot.margin = margin(3, 2, 3, 2))
    years <- scale_x_continuous(breaks = seq(-8, 8, 2), labels = minus, limits = c(-8.6, 9.6),
                                expand = expansion(0))
    zero <- list(geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3),
                 geom_vline(xintercept = -0.5, colour = "grey60", linetype = "dotted", linewidth = 0.3))
    change <- list(years, scale_y_continuous(breaks = seq(-20, 20, 10), labels = minus),
                   coord_cartesian(ylim = c(-20, 20)),
                   labs(x = NULL, y = "Mothers minus fathers\n(percentage points)"), th)
    # Each line is the change from k = -1, where it is zero by construction. The fits
    # leave that year out, so this puts it back.
    with_ref <- function(x, name) {
      x <- x[x$series == name & x$k != -1 & is.finite(x$y), c("k", "y", "lo", "hi")]
      x <- rbind(x, data.frame(k = -1, y = 0, lo = 0, hi = 0))
      x[order(x$k), ]
    }
    path <- function(x, colour, line, shape, wide = 0.6, size = 1.3) list(
      geom_line(data = x, colour = colour, linetype = line, linewidth = wide),
      geom_point(data = x, colour = colour, shape = shape, size = size))
    band <- function(x) geom_ribbon(data = x, aes(ymin = lo, ymax = hi), fill = "grey85", alpha = 0.8)
    # The legend is a row of its own, with room for three lines in both panels.
    key <- function(label, colour, line, shape) {
      y <- 3.5 - seq_along(label)
      ggplot() +
        annotate("segment", x = 0, xend = 0.09, y = y, yend = y, colour = colour, linetype = line,
                 linewidth = 0.6) +
        annotate("point", x = 0.045, y = y, colour = colour, shape = shape, size = 1.3) +
        annotate("text", x = 0.115, y = y, label = label, hjust = 0, size = small / ggplot2::.pt) +
        coord_cartesian(xlim = c(0, 1), ylim = c(0, 3), expand = FALSE, clip = "off") +
        theme_void() + theme(plot.margin = margin(2, 2, 0, 2))
    }
    panel <- function(legend, upper, lower, name)
      save_figure(patchwork::wrap_plots(legend, upper, lower, ncol = 1, widths = unit(2.38, "in"),
                                        heights = unit(c(1, 1.85, 0.92), c("null", "in", "in"))),
                  name, width = 3.1, height = 4.15)

    a <- utils::read.csv(file_a, stringsAsFactors = FALSE)
    a <- a[a$event_time %in% -8:9, ]
    a <- data.frame(series = a$outcome, k = a$event_time, y = 100 * a$gap,
                    lo = 100 * (a$gap - 1.96 * a$se), hi = 100 * (a$gap + 1.96 * a$se))
    paid <- with_ref(a, "paid-time training")
    own  <- with_ref(a, "own time only")
    # Any workplace training stands beside the paid-time line, so that its intervals show.
    whole <- transform(with_ref(a, "any workplace training"), k = k + 0.24)
    panel(
      key(c("Paid-time training", "Any workplace training"), c("black", "#257de0"), c("solid", "dashed"),
          c(16, 1)),
      ggplot(paid, aes(k, y)) + zero + band(paid) +
        geom_linerange(data = whole, aes(ymin = lo, ymax = hi), colour = "#257de0", linewidth = 0.3,
                       alpha = 0.7) +
        path(whole, "#257de0", "dashed", 1) + path(paid, "black", "solid", 16) + change,
      ggplot(own, aes(k, y)) + zero + band(own) + path(own, "black", "solid", 16) + years +
        scale_y_continuous(breaks = seq(-10, 10, 5), labels = minus) + expand_limits(y = c(-5, 5)) +
        labs(x = "Years from first birth", y = "Own time\nonly") + th,
      "ch_training_path")

    b <- utils::read.csv(file.path(run, "paths.csv"), stringsAsFactors = FALSE)
    b <- b[b$k %in% -8:8, ]
    b <- data.frame(series = b$series, k = b$k, y = 100 * b$point, lo = 100 * b$lo, hi = 100 * b$hi)
    n <- utils::read.csv(file.path(run, "paired_counts_by_horizon.csv"), stringsAsFactors = FALSE)
    n <- n[n$k %in% -8:8, ]
    s <- data.frame(series = c("headline", "reaggregated", "paired"),
                    label = c("Main Sun\u2013Abraham path", "Main path on the two-date cells and weights",
                              "Two dates: parents employed at k = \u22121 and at k"),
                    colour = c("black", "#f47230", "#00b894"), line = c("solid", "dashed", "dotted"),
                    shape = c(16, 17, 15), shift = c(-0.24, 0, 0.24))
    # The three lines stand side by side at each year, so that their intervals show.
    paths <- lapply(seq_len(nrow(s)), function(i) transform(with_ref(b, s$series[i]), k = k + s$shift[i]))
    bars  <- lapply(seq_len(nrow(s)), function(i)
      geom_linerange(data = paths[[i]], aes(ymin = lo, ymax = hi), colour = s$colour[i], linewidth = 0.3,
                     alpha = 0.7))
    lines <- lapply(seq_len(nrow(s)), function(i)
      path(paths[[i]], s$colour[i], s$line[i], s$shape[i], wide = 0.5, size = 1))
    count <- function(v, side, fill) geom_rect(data = n, inherit.aes = FALSE, fill = fill,
      aes(xmin = k + side[1], xmax = k + side[2], ymin = 0, ymax = .data[[v]]))
    top <- max(pretty(c(0, n$mothers, n$fathers), n = 3))
    panel(
      key(s$label, s$colour, s$line, s$shape),
      ggplot(paths[[1]], aes(k, y)) + zero + bars + lines + change,
      ggplot(n) + zero + years +
        count("mothers", c(-0.36, -0.02), "#4D4D4D") + count("fathers", c(0.02, 0.36), "#ADADAD") +
        annotate("rect", xmin = 5.1, xmax = 5.7, ymin = top * c(0.87, 0.70), ymax = top * c(0.97, 0.80),
                 fill = c("#4D4D4D", "#ADADAD")) +
        annotate("text", x = 6.0, y = top * c(0.92, 0.75), label = c("Mothers", "Fathers"), hjust = 0,
                 size = small / ggplot2::.pt) +
        scale_y_continuous(breaks = pretty(c(0, top), n = 3), labels = minus, limits = c(0, top),
                           expand = expansion(c(0, 0.03))) +
        labs(x = "Years from first birth", y = "Parents employed\nat both dates") + th,
      "selection_paths")
  }
  figure_1()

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
