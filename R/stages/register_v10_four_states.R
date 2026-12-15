# register_v10_four_states.R
# Registers the four-group results of estimate_v10() (HILDA_four_states.R) as
# paper numbers, with the proportional contrast between the paid-time and
# own-time margins on the Sun-Abraham estimator. Run it from the project folder
# after estimate_v10() has written its results, then run paper_tables.R.
#
#   source("register_v10_four_states.R")     # reads the folder v10_real_01
#
# To read another run folder, set it first:
#   Sys.setenv(V10_RUN_DIR = "v10_real_02")
# The stage four_states.R runs estimate_v10() and this script in one step, and
# sets V10_RUN_DIR and V10_MODE ("real" unless set) for it.
#
# The proportional contrast divides each margin's Sun-Abraham average by its
# pre-birth rate among future mothers and takes the difference. Its standard
# error treats the two rates as known. The covariance of the two averages comes
# from the contrast fitted directly: the three fits share rows, weights and
# clusters, so Var(paid - own) = Var(paid) + Var(own) - 2 Cov(paid, own).
#
# The work runs inside local(), so the script adds nothing to the global
# environment and cannot shadow a helper that 00_contract.R seals, such as gap().
# The seal check runs before and after the work.

library(dplyr)
# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

if (!exists("td_get", mode = "function")) source("00_contract.R")
if (!exists("pn_register", mode = "function")) source("paper_numbers.R")

# A sealed helper changed before this script ran: restart R and run it again.
td_check_seals("an earlier step in this R session (restart R, then run this script again)")

local({
  run_dir <- Sys.getenv("V10_RUN_DIR", "v10_real_01")
  want <- Sys.getenv("V10_MODE", "real")
  read_run <- function(name) {
    f <- file.path(run_dir, paste0(name, ".csv"))
    if (!file.exists(f))
      stop("Cannot find ", f, ". Run estimate_v10() first, or set V10_RUN_DIR.", call. = FALSE)
    x <- utils::read.csv(f, stringsAsFactors = FALSE)
    if (!all(x$mode == want)) stop(f, " does not come from a ", want, "-data run.", call. = FALSE)
    x
  }
  av  <- read_run("averages")
  st  <- read_run("static")
  smp <- read_run("sample")
  tst <- read_run("tests")

  states   <- c("paid_only", "own_only", "both", "neither")
  outcomes <- c(states, "paid", "own", "contrast")
  for (x in list(av, st, tst))
    if (!all(outcomes %in% x$outcome))
      stop("A results file lacks one of: ", paste(outcomes, collapse = ", "), call. = FALSE)
  pick <- function(x, col) setNames(x[[col]], x$outcome)[outcomes]
  sa   <- pick(av, "estimate"); sa_se <- pick(av, "se")
  sx   <- pick(st, "estimate"); sx_se <- pick(st, "se")
  base <- pick(st, "pre")

  # The four groups must add up within each estimator.
  misfit <- function(b) max(abs(c(sum(b[states]),
                                  b[["paid_only"]] + b[["both"]] - b[["paid"]],
                                  b[["own_only"]] + b[["both"]] - b[["own"]],
                                  b[["paid_only"]] - b[["own_only"]] - b[["contrast"]])))
  if (misfit(sa) > 1e-6 || misfit(sx) > 1e-6)
    stop("The four groups do not add up. Check the run before registering.", call. = FALSE)
  if (smp$event_n != av$n[av$outcome == "paid"] || !isTRUE(as.logical(smp$event_drops_only_singletons)))
    warning("The event-study rows are not the employed roster less its singletons. Check sample.csv.",
            call. = FALSE)

  # The proportional contrast on the Sun-Abraham estimator, pre-birth rates as known.
  bp <- base[["paid"]]; bo <- base[["own"]]
  cov_po  <- (sa_se[["paid"]]^2 + sa_se[["own"]]^2 - sa_se[["contrast"]]^2) / 2
  prop    <- sa[["paid"]] / bp - sa[["own"]] / bo
  prop_se <- sqrt(sa_se[["paid"]]^2 / bp^2 + sa_se[["own"]]^2 / bo^2 - 2 * cov_po / (bp * bo))

  # The build tag comes from the event-study frame, as in 07_channels.R.
  tag <- attr(td_get("ev"), "build_tag")
  pn_begin("register_v10_four_states.R", build_tag = if (is.null(tag)) NA_character_ else as.character(tag))
  for (y in states) {
    pn_register(paste0("v10.state.base.", y, ".pct"), base[[y]], digits = 1, scale = 100,
                note = paste("pre-birth share, employed future mothers:", y))
    pn_register(paste0("v10.state.sa.", y, ".pp"), sa[[y]], digits = 2, scale = 100, sign = TRUE,
                note = paste("Sun-Abraham average over k >= 0, mothers less fathers:", y))
    pn_register(paste0("v10.state.sa.", y, ".se.pp"), sa_se[[y]], digits = 2, scale = 100)
    pn_register(paste0("v10.state.static.", y, ".pp"), sx[[y]], digits = 2, scale = 100, sign = TRUE,
                note = paste("static difference-in-differences, mothers less fathers:", y))
    pn_register(paste0("v10.state.static.", y, ".se.pp"), sx_se[[y]], digits = 2, scale = 100)
    tr <- tst[tst$outcome == y, ]
    if (is.finite(tr$lead_p))
      pn_register(paste0("v10.state.sa.", y, ".lead_p"), tr$lead_p, digits = 2,
                  note = "joint test of the leads, k = -8 to -2")
    if (is.finite(tr$recovery) && is.finite(tr$recovery_se)) {
      pn_register(paste0("v10.state.sa.", y, ".recovery.pp"), tr$recovery, digits = 2, scale = 100,
                  sign = TRUE, note = "mean over k = 5 to 8 less mean over k = 2 to 4")
      pn_register(paste0("v10.state.sa.", y, ".recovery_se.pp"), tr$recovery_se, digits = 2, scale = 100)
    }
  }
  pn_register("v10.state.sa.paid_only.pp1", sa[["paid_only"]], digits = 1, scale = 100,
              note = "paid time only, one decimal")
  pn_register("v10.state.sa.n", smp$event_n, digits = 0, note = "rows in the Sun-Abraham fits")
  pn_register("v10.state.static.n", smp$static_retained_n, digits = 0, note = "rows in the static fits")
  pn_register("v10.sample.singletons", smp$singletons, digits = 0,
              note = "people observed in employment once")
  pn_register("v10.prop.sa.est", prop, digits = 3,
              note = "paid less own, each Sun-Abraham average over its pre-birth rate")
  pn_register("v10.prop.sa.se", prop_se, digits = 3, note = "pre-birth rates treated as known")
  pn_register("v10.prop.sa.paid.pct", sa[["paid"]] / bp, digits = 0, scale = 100,
              note = "paid-time change as a percent of its pre-birth rate")
  pn_register("v10.prop.sa.own.pct", sa[["own"]] / bo, digits = 0, scale = 100,
              note = "own-time change as a percent of its pre-birth rate")
  pn_flush()
  cat(sprintf("  proportional contrast, Sun-Abraham: %+.3f (SE %.3f, pre-birth rates as known)\n",
              prop, prop_se))
})

td_check_seals("register_v10_four_states.R")
cat("  Next: source(\"paper_tables.R\"), then compile the paper.\n")
