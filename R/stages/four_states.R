# four_states.R
# Stage four_states: Table 2, and the proportional contrast in Online Appendix F.8.
# Each employed person-wave belongs to one of four annual groups of workplace
# training: paid time only, own time only, both schedules, or neither. This
# stage runs estimate_v10() from HILDA_four_states.R on the event roster,
# writes its results to output/diagnostics/four_states/<date-time>/, and
# registers them as paper numbers with register_v10_four_states.R.
#
# In the authors' folder the two steps can also run by hand:
#   source("HILDA_four_states.R")
#   res <- estimate_v10(td_get("ev"), "v10_real_01", "real")
#   source("register_v10_four_states.R")

library(dplyr)
# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

if (!exists("td_get", mode = "function")) source("00_contract.R")
if (!exists("sa_common_gap", mode = "function")) source("sa_common_weights.R")
if (!exists("estimate_v10", mode = "function")) source("HILDA_four_states.R")

local({
  logged <- exists("td_log_open", mode = "function") &&
    !inherits(try(td_log_open("four_states.R"), silent = TRUE), "try-error")
  done <- FALSE
  on.exit(if (logged) try(td_log_close(if (done) "completed" else "stopped"), silent = TRUE), add = TRUE)
  mode <- if (identical(tolower(Sys.getenv("DATA_MODE")), "synthetic")) "synthetic" else "real"
  out <- td_out("diagnostics", "four_states", format(Sys.time(), "%Y%m%d_%H%M%S"))
  td_require("ev", context = "four_states.R")
  estimate_v10(td_get("ev"), out, mode)
  Sys.setenv(V10_RUN_DIR = out, V10_MODE = mode)
  source("register_v10_four_states.R", local = new.env())
  done <- TRUE
})
