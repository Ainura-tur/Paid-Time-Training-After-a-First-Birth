# =============================================================================
# training_event_study.R: the event study of Sun and Abraham (2021) of training,
# by sex, for everyone asked and for employed person-waves, with the
# mother-father differences on common cohort weights.
#
# Outcomes: paid-time and own-time training at the workplace (jttpewt_any,
# jttpeot_any), the same at any place (training_paid_time, training_own_time),
# any training, and the numbers of courses and of training days.
#
# It writes, to output/results:
#   training_event_study_results.rds  the paths by sex and their differences
#   training_post_att.csv             the post-birth averages
#   training_window_att.csv           the averages over years one to three, also
#     as a share of each sex's own rate in the three waves before the birth
#
# MASTER_training_y.R sources this file. It reads the analysis frame `panel`.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(fixest) })

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

TR_OUTCOMES <- c("training_paid_time", "training_own_time", "any_training",
                 "jttpewt_any", "jttpeot_any", "total_courses_z", "total_training_days_z")
TR_WINDOW   <- 1:3       # years after the birth, of which the paper reports the average
TR_PRE      <- -3:-1     # the waves before the birth that give each sex's own rate

if (!exists("td_frame", mode = "function")) source("00_contract.R")
if (!exists("sa_common_gap", mode = "function")) source("sa_common_weights.R")
if (!exists("panel") || !is.data.frame(panel))
  panel <- td_frame(need_cols = c("person_id", "wave", "female", "ever_parent", "employed",
                                  TR_OUTCOMES), context = "training_event_study")

# ---- the sample ----------------------------------------------------------------
# The birth wave is the first wave in which ever_parent turns on, as in
# CS_event_study.R. People who are parents when first observed are left out.
g_tbl <- panel %>% group_by(person_id) %>% arrange(wave) %>%
  summarise(ep_first = first(ever_parent), ep_last = last(ever_parent),
            trans = { d_ep <- diff(ever_parent)
            idx  <- which(!is.na(d_ep) & d_ep > 0)
            if (length(idx)) wave[idx[1] + 1] else NA_integer_ },
            .groups = "drop") %>%
  mutate(cohort = case_when(
    !is.na(trans)                ~ as.double(trans),
    ep_first == 0 & ep_last == 0 ~ 10000,
    TRUE                         ~ NA_real_))

clean_num <- function(x) { x <- unclass(x); attributes(x) <- NULL
if (is.numeric(x)) x else suppressWarnings(as.numeric(as.character(x))) }
cs <- panel %>%
  select(all_of(c("person_id", "wave", "female", "employed", TR_OUTCOMES))) %>%
  inner_join(select(g_tbl, person_id, cohort), by = "person_id") %>%
  filter(!is.na(cohort))
for (v in setdiff(names(cs), c("person_id", "cohort"))) cs[[v]] <- clean_num(cs[[v]])
cs <- cs %>% mutate(id = as.integer(factor(person_id)),
                    wave = as.double(wave), cohort = as.double(cohort)) %>%
  as.data.frame()

# The training questions are in every wave used here. A wave in which nobody
# reports training would mean that the panel lost them.
.seen <- tapply(rowSums(cs[TR_OUTCOMES] > 0, na.rm = TRUE) > 0, cs$wave, any)
if (!all(.seen))
  stop("no training is recorded in wave(s) ", paste(names(.seen)[!.seen], collapse = ", "), ".", call. = FALSE)
rm(.seen)
cat(sprintf("Sample: %d persons (%d never-treated, %d treated); waves %d-%d\n",
            n_distinct(cs$id), n_distinct(cs$id[cs$cohort == 10000]),
            n_distinct(cs$id[cs$cohort < 10000]),
            as.integer(min(cs$wave)), as.integer(max(cs$wave))))

# ---- the estimator -------------------------------------------------------------
# Every event time has its own coefficient; the wave before the birth is the
# reference.
fit <- function(d, y)
  feols(as.formula(paste0(y, " ~ sunab(cohort, wave) | id + wave")), data = d, cluster = ~ id)
es_tab <- function(m) {
  ct <- coef(m); s <- se(m); nm <- names(ct)
  rt <- suppressWarnings(as.numeric(sub(".*::(-?\\d+).*", "\\1", nm)))
  k <- !is.na(rt) & grepl("::", nm)
  data.frame(event_time = rt[k], att = round(unname(ct[k]), 6),
             se = round(unname(s[k]), 6))[order(rt[k]), ]
}
att_overall <- function(m) {
  a <- summary(m, agg = "att")$coeftable
  a[grep("ATT|att", rownames(a))[1], 1:2]
}
# The average over TR_WINDOW, by the aggregation that att_overall() applies to all
# post-birth event times: cohort-by-event-time cells weighted by their size, with
# their joint covariance.
att_window <- function(m)
  aggregate(m, c(window = paste0("wave::[", paste(TR_WINDOW, collapse = ""), "]:cohort")))[1, 1:2]

# ---- the fits ------------------------------------------------------------------
res <- list(); .post <- list(); .win <- list(); .cells <- list()
for (.frame in c("unconditional", "employed_only")) for (.sx in c("women", "men"))
  for (.y in TR_OUTCOMES) {
    d <- cs[cs$female == as.numeric(.sx == "women"), , drop = FALSE]
    if (.frame == "employed_only") d <- d[d$employed %in% 1, , drop = FALSE]
    m <- fit(d, .y)
    .tag <- paste(.frame, .sx, .y); a <- att_overall(m); w <- att_window(m)
    .cells[[.tag]] <- sa_cells(m)
    res[[.tag]]    <- es_tab(m)
    .post[[.tag]]  <- data.frame(frame = .frame, sex = .sx, outcome = .y,
                                 att = unname(a[1]), se = unname(a[2]), stringsAsFactors = FALSE)
    k <- d$wave - d$cohort
    b <- d[[.y]][d$cohort < 10000 & k %in% TR_PRE & !is.na(d[[.y]])]
    .win[[.tag]] <- data.frame(frame = .frame, sex = .sx, outcome = .y,
                               k_lo = min(TR_WINDOW), k_hi = max(TR_WINDOW),
                               att = unname(w[1]), se = unname(w[2]),
                               base = mean(b), n_base = length(b), stringsAsFactors = FALSE)
    cat("\n== ", .tag, " ==\n", sprintf("post-birth average = %.4f (SE %.4f)\n", a[1], a[2]), sep = "")
    print(res[[.tag]], row.names = FALSE)
  }
rm(d, m, a, w, k, b)

# ---- the mother-father differences ---------------------------------------------
# Formed inside the cohort-by-event-time cells and averaged on the pooled cell
# counts (sa_common_weights.R). gap_separate differences the two sexes' own
# averages instead, and must reproduce fixest's.
for (.frame in c("unconditional", "employed_only")) for (.y in TR_OUTCOMES) {
  cw <- .cells[[paste(.frame, "women", .y)]]; cm <- .cells[[paste(.frame, "men", .y)]]
  g  <- sa_common_gap(cw, cm)
  res[[paste(.frame, "gap", .y)]] <- data.frame(event_time = g$k, gap = round(g$g, 6),
                                                se = round(g$path$se, 6))
  s   <- sa_schemes(cw, cm)
  own <- .post[[paste(.frame, "women", .y)]]$att - .post[[paste(.frame, "men", .y)]]$att
  if (abs(s$att[s$sex == "gap_separate"] - own) > 1e-5)
    stop("the difference rebuilt from the cells is not fixest's for ", .frame, " ", .y, call. = FALSE)
  .post[[paste(.frame, "gap", .y)]] <- data.frame(frame = .frame, sex = s$sex, outcome = .y,
                                                  att = s$att, se = s$se, stringsAsFactors = FALSE)
}
rm(cw, cm, g, s, own)
saveRDS(res, td_out("results", "training_event_study_results.rds"))
cat("\n  wrote training_event_study_results.rds: ", length(res), " paths\n", sep = "")

.pa <- do.call(rbind, .post); rownames(.pa) <- NULL
.pa$att <- round(.pa$att, 6); .pa$se <- round(.pa$se, 6)
utils::write.csv(.pa, td_out("results", "training_post_att.csv"), row.names = FALSE)
cat("  wrote training_post_att.csv\n")
print(.pa[.pa$sex == "gap", ], row.names = FALSE)

# ---- the average over years one to three ---------------------------------------
# pct is the change as a percentage of the sex's own rate before the birth. Its
# interval treats that rate, a mean over n_base person-waves, as known.
.wa <- do.call(rbind, .win); rownames(.wa) <- NULL
for (v in c("att", "se", "base")) .wa[[v]] <- round(.wa[[v]], 6)
.wa$base_pct <- round(100 * .wa$base, 4)
.wa$pct      <- 100 * .wa$att / .wa$base
.wa$pct_se   <- 100 * .wa$se / .wa$base
.wa$pct_lo   <- .wa$pct - stats::qnorm(0.975) * .wa$pct_se
.wa$pct_hi   <- .wa$pct + stats::qnorm(0.975) * .wa$pct_se
utils::write.csv(.wa, td_out("results", "training_window_att.csv"), row.names = FALSE)
cat("  wrote training_window_att.csv\n")
