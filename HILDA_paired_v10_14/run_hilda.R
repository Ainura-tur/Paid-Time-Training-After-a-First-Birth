# Source from the repository root.
# Calling the function is explicit. No records are loaded on sourcing.
run_training_pairs <- function(ev, out, checks = "HILDA_paired_v10_14",
                               B = 1999L, seed = 20261218L, threads = 1L,
                               transitions = FALSE, make_tex = TRUE, resume = FALSE) {
  module <- new.env(parent=environment(run_training_pairs))
  sys.source(file.path(checks,"paired_four.R"),envir=module)
  result <- module$run_paired_four(ev=ev,out=out,mode="hilda",B=B,seed=seed,
    helpers=file.path(checks,"sa_common_weights.R"),threads=threads,
    transitions=transitions,make_tex=make_tex,resume=resume)
  cat("Benchmark mismatches:",sum(!result$benchmarks$pass),"\n")
  print(subset(result$pooled,outcome %in% c(module$pf_states,"any_workplace","paid","own") &
      comparison %in% c("main","aligned","paired","main_minus_paired","aligned_minus_paired")),
      row.names=FALSE)
  print(result$joint_comparisons,row.names=FALSE)
  print(result$joint_outcomes,row.names=FALSE)
  invisible(result)
}

# Example in the approved session, with the full event roster already available.
# source("HILDA_paired_v10_14/run_hilda.R")
# ev <- td_get("ev")
# pilot <- run_training_pairs(ev, "run/output/two_dates/pilot", B=19L, make_tex=FALSE)
# subset(pilot$benchmarks, !pass)
# result <- run_training_pairs(ev, "run/output/two_dates/final")
