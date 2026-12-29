# =============================================================================
# 00compat.R: checks on how a script uses the panel. Each guard stops or warns when
# a column is used in a way that the panel cannot support. 03_common.R sources it,
# and so does any script that needs one of its functions.
#
#   compat_panel_check()              the build of the panel, and its constants
#   event_col()                       the birth item or the pregnancy item
#   assert_training_gate()            zeros for people who were never asked
#   assert_training_gate_position()   the questions' new position from Wave 20
#   assert_not_entrant_only()         items asked of new respondents only
#   assert_study_comparable()         study items across the Wave 24 refresher
# =============================================================================

if (!exists("td_frame", mode = "function")) {
  if (!file.exists("00_contract.R"))
    stop("00_contract.R not found. It defines the dplyr aliases, mde(), the ",
         "registry and td_frame().", call. = FALSE)
  source("00_contract.R")
}
suppressPackageStartupMessages(library(dplyr))

# ---- constants ------------------------------------------------------------------
# The panel carries the loader's own values, and compat_panel_check() compares the
# two. The paper's numbers come from build v21.51, and build v21.53 gives the same ones.
# Earlier builds count employed people whose usual hours are unknown as out of work.
COMPAT_MIN_PANEL_TAG              <- "v21.51"
TRAINING_GATE_POSITION_BREAK_WAVE <- 20L   # the training questions change position
STUDY_ITEM_BREAK_WAVE             <- 24L   # the sample refresher

# Build tags do not sort as text: "v21.33" comes before "v21.6".
.tag_num <- function(tag) {
  m <- regmatches(tag, regexec("^v(\\d+)\\.(\\d+)([a-z]*)$", tag))[[1]]
  if (length(m) < 4) return(NA_real_)
  as.numeric(m[2]) * 1e6 + as.numeric(m[3]) * 1e3 +
    if (nchar(m[4])) sum(utf8ToInt(m[4]) - 96L) else 0
}

# ---- messages --------------------------------------------------------------------
# To the console and, where a log is open, to the log.
.compat_say <- function(...) {
  msg <- paste0(...)
  message(msg)
  if (sink.number() > 0L) cat(msg, "\n", sep = "")
  invisible(msg)
}
.compat_stop <- function(...) {
  msg <- paste0(...)
  if (sink.number() > 0L) cat("\n*** STOPPED BY A CHECK IN 00compat.R ***\n", msg, "\n\n", sep = "")
  stop(msg, call. = FALSE)
}
.compat_ctx <- function(context)
  if (is.null(context) || !nzchar(context)) "" else paste0(" [", context, "]")

# ---- the panel ---------------------------------------------------------------------
# Columns that the loader no longer writes, and what replaced them.
COMPAT_DEPRECATED <- c(
  event_birth         = "event_pregnancy (leprg) or event_child (lebth)",
  had_birth_this_wave = "had_pregnancy_this_wave or had_child_this_wave")

compat_panel_check <- function(data, quiet = FALSE) {
  stopifnot(is.data.frame(data))
  tag <- attr(data, "build_tag")
  if (is.null(tag) || is.na(.tag_num(tag))) {
    warning("compat: the panel carries no build tag. Rebuild it with 01_build_panel.R.", call. = FALSE)
  } else if (.tag_num(tag) < .tag_num(COMPAT_MIN_PANEL_TAG))
    warning("compat: the panel is build ", tag, ", older than ", COMPAT_MIN_PANEL_TAG,
            ", the build the paper uses. Rebuild it with 01_build_panel.R.", call. = FALSE)
  k <- attr(data, "restriction_constants")
  if (!is.null(k$study_item_break_wave) &&
      !isTRUE(all.equal(k$study_item_break_wave, STUDY_ITEM_BREAK_WAVE)))
    .compat_stop("compat: the panel dates the refresher to Wave ", k$study_item_break_wave,
                 " and 00compat.R to Wave ", STUDY_ITEM_BREAK_WAVE, ".")
  gone <- intersect(names(data), names(COMPAT_DEPRECATED))
  if (length(gone))
    .compat_stop("compat: the panel carries column(s) that the loader replaced: ",
                 paste(sprintf("%s, now %s", gone, COMPAT_DEPRECATED[gone]), collapse = "; "), ".")
  if (!quiet)
    cat(sprintf("compat: panel %s rows, waves %d-%d, build_tag %s\n",
                format(nrow(data), big.mark = ","), min(data$wave, na.rm = TRUE),
                max(data$wave, na.rm = TRUE), if (is.null(tag)) "ABSENT" else tag))
  invisible(data)
}

# ---- the pregnancy item and the birth item --------------------------------------------
# leprg asks about a pregnancy and fires in the wave before a first birth as well as in
# the birth wave; lebth asks about a birth or an adoption. The caller says which.
EVENT_RENAME <- list(
  event_birth         = c(pregnancy = "event_pregnancy", birth = "event_child"),
  had_birth_this_wave = c(pregnancy = "had_pregnancy_this_wave", birth = "had_child_this_wave"))
event_col <- function(old_name = c("event_birth", "had_birth_this_wave"), site,
                      want = c("pregnancy", "birth")) {
  EVENT_RENAME[[match.arg(old_name)]][[match.arg(want)]]
}

# ---- the training questions -------------------------------------------------------------
# These four columns read 0 for a person who was never asked the questions, as well as
# for one who was asked and did not train. The _obs columns are NA for the first.
TRAINING_GATED_ALT <- c(jttpewt_any = "jttpewt_obs", jttpeot_any = "jttpeot_obs",
                        training_own_time = "training_own_time_obs",
                        training_paid_time = "training_paid_time_obs")
training_gate_cols <- function(data = NULL)
  sort(unique(c(names(TRAINING_GATED_ALT),
                if (!is.null(data)) attr(data, "training_gate_cols"))))
# What the loader measured about those zeros when it built the panel.
training_gate_facts <- function(data) attr(data, "training_gate_facts")

assert_training_gate <- function(vars, context = NULL, allow_structural_zero = FALSE,
                                 employed_frame = FALSE, data = NULL) {
  hit <- intersect(vars, training_gate_cols(data))
  if (!length(hit)) return(invisible(TRUE))
  if (allow_structural_zero) {
    note <- training_gate_facts(data)$structural_zero_note
    .compat_say("compat: ", paste(hit, collapse = ", "), .compat_ctx(context),
                ": a person who was never asked counts as not trained, as the caller declares.",
                if (!is.null(note) && nzchar(note)) paste0(" The loader measured this zero: ", note))
    return(invisible(TRUE))
  }
  if (employed_frame) {
    .compat_say("compat: ", paste(hit, collapse = ", "), .compat_ctx(context),
                ": the frame holds employed person-waves, of whom nearly all were asked;",
                " training_module_asked counts the rest.")
    return(invisible(TRUE))
  }
  .compat_stop("compat: ", paste(hit, collapse = ", "), .compat_ctx(context),
               " read a person-wave that was never asked as one without training. Use ",
               paste(stats::na.omit(TRAINING_GATED_ALT[hit]), collapse = ", "),
               ", which are NA there, or declare allow_structural_zero = TRUE or employed_frame = TRUE.")
}

# The first training question is E1 of the person questionnaire in Waves 7 to 19 and E6
# from Wave 20, which is also 2020, so nothing on the panel separates the two changes.
assert_training_gate_position <- function(vars, context = NULL, data = NULL,
                                          allow_pooled_regime = FALSE) {
  hit <- intersect(vars, c(training_gate_cols(data), "any_training", "total_training_hours",
                           "total_training_hours_z", "training_any_reported"))
  if (!length(hit) || is.null(data) ||
      length(unique(data$wave < TRAINING_GATE_POSITION_BREAK_WAVE)) < 2L) return(invisible(TRUE))
  msg <- paste0("compat: ", paste(hit, collapse = ", "), .compat_ctx(context), " pool waves before and after Wave ",
                TRAINING_GATE_POSITION_BREAK_WAVE, ", when the training questions changed position.")
  if (allow_pooled_regime) message(msg, " The caller declares this.") else warning(msg, call. = FALSE)
  invisible(allow_pooled_regime)
}

# ---- items asked of new respondents only ------------------------------------------------
# edcqen and the field-of-study items are on the new-person questionnaire, so they are
# missing for almost all person-waves. The loader measures the list.
ENTRANT_ONLY_VARS <- c("enrolled_in_course", "enrolled_in_course_yes", "enrolled_in_course_comparable")
entrant_only_cols <- function(data = NULL)
  sort(unique(c(ENTRANT_ONLY_VARS, if (!is.null(data)) attr(data, "entrant_only_cols"))))
assert_not_entrant_only <- function(vars, context = NULL, data = NULL) {
  hit <- intersect(vars, entrant_only_cols(data))
  if (length(hit))
    .compat_stop("compat: ", paste(hit, collapse = ", "), .compat_ctx(context),
                 " come from the new-person questionnaire, so a rate computed on them is about new ",
                 "respondents. For enrolment use full_time_student_yes.")
  invisible(TRUE)
}

# ---- study items and the Wave 24 refresher ------------------------------------------------
# A level compared across Wave 24 compares two samples. Person and wave effects absorb a
# common shift, and a caller whose design has them says so with allow_span = TRUE.
STUDY_RAW_VARS <- c("enrolled_in_course", "full_time_student", "enrolled_in_course_yes",
                    "full_time_student_yes")
assert_study_comparable <- function(data, context = NULL, vars = STUDY_RAW_VARS, allow_span = FALSE) {
  vars <- intersect(vars, names(data))
  late <- data$wave >= STUDY_ITEM_BREAK_WAVE
  if (!length(vars) || !any(late, na.rm = TRUE) || all(late, na.rm = TRUE)) return(invisible(TRUE))
  seen <- vars[vapply(vars, function(v) any(!is.na(data[[v]][which(late)])), logical(1))]
  if (!length(seen)) return(invisible(TRUE))
  if (!allow_span)
    .compat_stop("compat: ", paste(seen, collapse = ", "), .compat_ctx(context), " cover Wave ",
                 STUDY_ITEM_BREAK_WAVE, " and earlier waves. That wave has a sample refresher, so a ",
                 "level compared across it compares two samples.")
  .compat_say("compat: ", paste(seen, collapse = ", "), .compat_ctx(context), " kept across Wave ",
              STUDY_ITEM_BREAK_WAVE, ": the caller declares that the design absorbs the refresher.")
  invisible(TRUE)
}
