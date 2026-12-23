# =====================================================================
# 03_logging.R opens the transcript for whichever 03 module is running. 03a and
# 03b source it before 03_common.R.
# =====================================================================

.t_module_defaulted <- !exists("TD03_MODULE")
.t_allow_unnamed <- isTRUE(get0("TD03_ALLOW_UNNAMED", ifnotfound = FALSE))
if (.t_module_defaulted && !.t_allow_unnamed)
  stop("03_logging.R was sourced without TD03_MODULE set.\n",
       "  Source a module rather than this file or 03_common.R directly:\n",
       "    03a_design_audit.R or 03b_fee_descriptives.R\n",
       "  Each sets TD03_MODULE on its first line and sources this file on\n",
       "  the second, and each will rebuild the 03_common prelude by itself;\n",
       "  nothing needs warming by hand, and a loader run in this session\n",
       "  clears the flag that says otherwise.\n",
       "  For a deliberate scratch transcript: TD03_ALLOW_UNNAMED <- TRUE.",
       call. = FALSE)

if (.t_module_defaulted) TD03_MODULE <- "03_unnamed_caller.R"

# If a caller already has a sink open, leave it and write into it.
if (!exists("td_log_open", mode = "function")) {
  for (.b in c("00_contract.R", "00compat.R")) {
    if (exists("td_log_open", mode = "function")) break
    if (file.exists(.b)) source(.b)
  }
  if (exists(".b")) rm(.b)
}
if (!exists("td_log_open", mode = "function"))
  stop("03_logging.R needs td_log_open() and could not find it.\n",
       "  Tried 00_contract.R and 00compat.R in ", getwd(), ".\n",
       "  Source the file that defines it before the module, or run from\n",
       "  the project root where those live.", call. = FALSE)

.t_sink_out_before <- sink.number()
.t_sink_msg_before <- sink.number(type = "message")
.t_owns_sink <- (.t_sink_out_before == 0L)

if (.t_owns_sink) {
  td_log_open(TD03_MODULE)
  if (.t_module_defaulted) {
    cat("\n  TD03_MODULE WAS NOT SET when this transcript opened, so it is\n")
    cat("  not named for the module that produced the output below. That\n")
    cat("  happens when 03_logging.R or\n")
    cat("  03_common.R is sourced directly. Whatever module runs after this\n")
    cat("  point writes into THIS file; check the finisher's header at the\n")
    cat("  foot for which one it was.\n")
    cat("  Source 03a_design_audit.R or 03b_fee_descriptives.R instead; each\n")
    cat("  sets the name on line one.\n\n")
  }
  # The contract records the path it chose; read it rather than
  # reconstructing the timestamp, which would race across a second
  # boundary and produce a name that does not exist.
  .t_log_file <- tryCatch(get("file", envir = .TD_LOG),
                          error = function(e) NA_character_)
  # Where 03_finish.R copies it once the sink is closed, beside the ledger.
  .t_companion <- file.path(
    OUTDIR, paste0(tools::file_path_sans_ext(basename(TD03_MODULE)),
                   "_log.txt"))
  cat("  companion copy on close: ", basename(.t_companion), "\n", sep = "")
} else {
  .t_log_file  <- NA_character_
  .t_companion <- NA_character_
  cat(sprintf(paste0("Log: inheriting the caller's sink (%d output). This ",
                     "module writes no\n  separate log, so the run stays in ",
                     "one record.\n"), .t_sink_out_before))
  # NAME MISMATCH, ANNOUNCED WHERE IT HAPPENS.
  .t_open_as <- tryCatch(get("script", envir = .TD_LOG),
                         error = function(e) NA_character_)
  if (!is.na(.t_open_as) && !identical(.t_open_as, TD03_MODULE)) {
    cat("\n  TRANSCRIPT NAME MISMATCH. This module is ", TD03_MODULE,
        ",\n  but the open transcript was created for ", .t_open_as,
        ".\n", sep = "")
    cat("  Everything below is filed under the earlier name, in both the\n")
    cat("  archive and the companion copy in the designs directory.\n")
    cat("  In a fresh session, source(\"", TD03_MODULE, "\") on its own:\n",
        sep = "")
    cat("  it sources this file on line one and the names then match.\n\n")
  }
  rm(.t_open_as)
}

# =====================================================================
# PER-MODULE ACCUMULATORS
if (exists("TD03_LEDGER_MODULE", envir = globalenv()))
  rm("TD03_LEDGER_MODULE", envir = globalenv())

.blind  <- list()
.ledger <- list()
.decide <- character(0)
cat("  accumulators reset for ", TD03_MODULE, "\n", sep = "")
