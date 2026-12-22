# =============================================================================
# synthetic_mark.R marks the output of a synthetic run, so that a figure or a
# table taken out of run/ still says that it holds no HILDA estimate.
#
# run_all.R sources it in synthetic mode only. No stage reads it, and real mode
# never loads it.
#
#   mark_synthetic_figures()  runs in each stage's process before the stage. It
#       prints SYNTHETIC_MARK under every figure, whether ggsave() or base
#       graphics draws it.
#   mark_synthetic_tables()   runs after the last stage. It adds a comment line
#       to every .tex file, and it defines \SyntheticData in paper_numbers.tex,
#       which makes the manuscript print a notice on its first page.
#   mark_synthetic_run()      writes a note into run/. Real mode stops when it
#       finds the note, so the two kinds of output cannot mix.
# =============================================================================

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

SYNTHETIC_MARK <- "Synthetic data: not a result"
SYNTHETIC_NOTE <- "SYNTHETIC_DATA.txt"

mark_synthetic_figures <- function() {
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    add <- bquote(if (inherits(plot, "ggplot"))
      plot <- plot + ggplot2::labs(caption = .(SYNTHETIC_MARK)) +
        ggplot2::theme(plot.caption = ggplot2::element_text(colour = "red")))
    # trace() adds this line to ggsave() itself, before the stage loads ggplot2,
    # so ggsave() and ggplot2::ggsave() both carry it.
    invisible(utils::capture.output(suppressMessages(
      trace("ggsave", tracer = add, print = FALSE, where = asNamespace("ggplot2")))))
  }
  setHook("plot.new", function(...)
    graphics::mtext(SYNTHETIC_MARK, side = 1, line = -1, outer = TRUE, adj = 0.01, cex = 0.55, col = "red"))
  invisible(TRUE)
}

mark_synthetic_tables <- function(folders) {
  line <- paste0("% ", toupper(SYNTHETIC_MARK), ". Written by a synthetic run of the replication package.")
  marked <- 0L
  for (f in list.files(folders[dir.exists(folders)], pattern = "\\.tex$", full.names = TRUE)) {
    if (grepl("^Motherhood_training", basename(f))) next
    x <- readLines(f, warn = FALSE, encoding = "UTF-8")
    if (line %in% x) next
    # After the file's own header, which paper_tables.R reads for the build.
    head <- which(!startsWith(x, "%"))[1] - 1L
    if (is.na(head)) head <- length(x)
    x <- append(x, line, after = min(head, 2L))
    if (basename(f) == "paper_numbers.tex") x <- c(x, "\\gdef\\SyntheticData{}%")
    writeLines(x, f, useBytes = TRUE)
    marked <- marked + 1L
  }
  marked
}

mark_synthetic_run <- function() {
  writeLines(c("Every panel, figure, table and number in this folder comes from synthetic data.",
               "None of them is a result of the paper. Real mode needs a new run/ folder:",
               "delete this one, or move it out of the repository."), SYNTHETIC_NOTE)
}
