# =====================================================================
# 03_logging.R opens the transcript for whichever 03 module is running. 03a,
# 03b and 03c source it before 03_common.R.
# =====================================================================

# THE NOTICE IS RECORDED, NOT JUST PRINTED. v3 warned here, before
# td_log_open() had opened anything, so the warning went to the console and NOT
# into the transcript.
.t_module_defaulted <- !exists("TD03_MODULE")
.t_allow_unnamed <- isTRUE(get0("TD03_ALLOW_UNNAMED", ifnotfound = FALSE))
if (.t_module_defaulted && !.t_allow_unnamed)
  stop("03_logging.R was sourced without TD03_MODULE set.\n",
       "  Source a module rather than this file or 03_common.R directly:\n",
       "    03a_design_audit.R, 03b_fee_descriptives.R, 03c_experience_units.R\n",
       "  Each sets TD03_MODULE on its first line and sources this file on\n",
       "  the second, and each will rebuild the 03_common prelude by itself;\n",
       "  nothing needs warming by hand, and a loader run in this session\n",
       "  clears the flag that says otherwise.\n",
       "  For a deliberate scratch transcript: TD03_ALLOW_UNNAMED <- TRUE.",
       call. = FALSE)

if (.t_module_defaulted) TD03_MODULE <- "03_unnamed_caller.R"

# THE OWNERSHIP TEST COMES FIRST, before anything can open a sink. v23's two
# rules are unchanged and this is what they turn on: If a caller already has a
# sink, LEAVE IT.
if (!exists("td_log_open", mode = "function")) {
  for (.b in c("00_contract.R", "paths.R", "00compat.R")) {
    if (exists("td_log_open", mode = "function")) break
    if (file.exists(.b)) source(.b)
  }
  if (exists(".b")) rm(.b)
}
if (!exists("td_log_open", mode = "function"))
  stop("03_logging.R needs td_log_open() and could not find it.\n",
       "  Tried 00_contract.R, paths.R and 00compat.R in ", getwd(), ".\n",
       "  Source the file that defines it before the module, or run from\n",
       "  the project root where those live.", call. = FALSE)

.t_sink_out_before <- sink.number()
.t_sink_msg_before <- sink.number(type = "message")
.t_owns_sink <- (.t_sink_out_before == 0L)

if (.t_owns_sink) {
  td_log_open(TD03_MODULE)
  if (.t_module_defaulted) {
    cat("\n  TD03_MODULE WAS NOT SET when this transcript opened, so it is\n")
    cat("  named for the old single file rather than for the module that\n")
    cat("  produced the output below. That happens when 03_logging.R or\n")
    cat("  03_common.R is sourced directly. Whatever module runs after this\n")
    cat("  point writes into THIS file; check the finisher's header at the\n")
    cat("  foot for which one it was.\n")
    cat("  Source 03a_design_audit.R, 03b_fee_descriptives.R or\n")
    cat("  03c_experience_units.R instead; each sets the name on line one.\n\n")
  }
  # The contract records the path it chose; read it rather than
  # reconstructing the timestamp, which would race across a second
  # boundary and produce a name that does not exist.
  .t_log_file <- tryCatch(get("file", envir = .TD_LOG),
                          error = function(e) NA_character_)
  # Where 03_finish.R copies it once the sink is closed. The companion is
  # what a reader opens next to the ledger, and 04's OUTDIR validator
  # uses a *_log.txt in the designs directory as its marker, so this is
  # not decoration.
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
    # The unnamed opener is the worse case and is worth separating.
    if (identical(.t_open_as, "03_unnamed_caller.R")) {
      cat("  THE OPEN TRANSCRIPT IS THE UNNAMED ONE, so no companion is\n")
      cat("  written for ", TD03_MODULE, " and its *_log.txt marker in\n",
          sep = "")
      cat("  the designs directory keeps whatever date it already had.\n")
      cat("  04's OUTDIR validator reads that marker. Restart in a fresh\n")
      cat("  session rather than trusting the run below.\n")
    }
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