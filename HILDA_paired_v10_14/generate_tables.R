# Run from the repository root. No actions on source().
# HILDA Release 24 only. Keep all inputs and outputs inside the approved environment.
generate_paired_tables <- function(
    ev = NULL,
    roster = file.path("run","handoff","ev.rds"),
    checks = "HILDA_paired_v10_14",
    run_dir = file.path("run","output","two_dates",
                        format(Sys.time(),"%Y%m%d_%H%M%S")),
    threads = 1L, resume = FALSE) {
  if (!all(file.exists(file.path(checks,c("run_hilda.R","paired_four.R","sa_common_weights.R")))))
    stop("Cannot find the three R scripts. Run from the folder containing HILDA_paired_v10_14/.")
  for (pkg in c("fixest","dplyr"))
    if (!requireNamespace(pkg,quietly=TRUE)) stop("Missing required project package: ",pkg)
  if (is.null(ev)) {
    if (!file.exists(roster)) stop("No event roster at ",roster,
       ". See START_HERE.md or pass the full event roster as ev.")
    ev <- readRDS(roster)
  }
  if (isTRUE(attr(ev,"synthetic"))) stop("The supplied object is marked synthetic.")
  needed <- c("person_id","wave","female","treated","k","employed",
              "training_module_asked","jttpewt_any","jttpeot_any")
  miss <- setdiff(needed,names(ev))
  if (length(miss)) stop("Missing roster fields: ",paste(miss,collapse=", "))
  if (!is.data.frame(ev) || nrow(ev)!=68361L || length(unique(ev$person_id))!=10902L)
    stop("Expected the full Release 24 roster of 68,361 rows and 10,902 people. Check the release and the cohort rules.")
  if (!resume && file.exists(run_dir)) stop("Choose a fresh run_dir. Existing runs are preserved.")
  api <- new.env(parent=environment(generate_paired_tables))
  sys.source(file.path(checks,"run_hilda.R"),envir=api)
  pilot_dir <- file.path(run_dir,"pilot")
  final_dir <- file.path(run_dir,"final")
  if(resume) {
    if(!file.exists(file.path(pilot_dir,"benchmark_checks.csv")) ||
       !file.exists(file.path(final_dir,"checkpoints","draws_000001.rds")))
      stop("No completed pilot and final-run checkpoint here.")
    if(!isTRUE(all(read.csv(file.path(pilot_dir,"benchmark_checks.csv"))$pass)))
      stop("Pilot did not pass.")
  } else {
  message("Pilot directory: ",pilot_dir)
  pilot <- api$run_training_pairs(ev,pilot_dir,checks=checks,B=19L,
    seed=20261218L,threads=threads,transitions=FALSE,make_tex=FALSE)
  if (!isTRUE(all(pilot$benchmarks$pass))) {
    print(subset(pilot$benchmarks,!pass | is.na(pass)),row.names=FALSE)
    stop("Resolve pilot mismatches. See ",file.path(pilot_dir,"benchmark_checks.csv"))
  }
  }
  message("Pilot passed. Running 1,999 draws in ",final_dir)
  ans <- api$run_training_pairs(ev,final_dir,checks=checks,B=1999L,
    seed=20261218L,threads=threads,transitions=FALSE,make_tex=TRUE,resume=resume)
  files <- file.path(final_dir,c("paired_four.tex","paired_multiplicity.tex"))
  fams <- c("main7","paired4","aligned_difference4")
  if (!isTRUE(all(ans$benchmarks$pass)) ||
      !isTRUE(all(is.finite(ans$multiplicity$p_rw[ans$multiplicity$family %in% fams]))) ||
      !all(file.exists(files)) || !all(file.size(files)>0))
    stop("Incomplete output. Inspect run.txt, benchmark_checks.csv and multiplicity.csv in ",final_dir)
  files <- normalizePath(files,winslash="/",mustWork=TRUE)
  message("Both tables written. Review them inside the secure environment before release.")
  print(files)
  invisible(files)
}

# Print the comparison from the CSV files of a completed final run: the two-date
# estimates for the four groups and overall participation, and their
# differences from the main estimates on common weights. Reads files only.
review_paired_results <- function(run_dir) {
  final_dir <- file.path(run_dir,"final")
  rd <- function(name) {
    f <- file.path(final_dir,paste0(name,".csv"))
    if (!file.exists(f)) stop("Missing ",f,". Complete generate_paired_tables() first.")
    utils::read.csv(f,stringsAsFactors=FALSE)
  }
  checks <- rd("benchmark_checks"); x <- rd("comparison_pp")
  pooled <- rd("pooled"); w <- rd("joint_comparisons")
  if (!isTRUE(all(checks$pass))) stop("Some benchmark checks failed. See benchmark_checks.csv.")
  src <- unique(x$source)
  B <- unique(pooled$total)
  rownames(x) <- x$outcome
  ys <- c("paid_only","own_only","both","neither","any_workplace","paid","own")
  f2 <- function(v) { r <- round(v,2); ifelse(r==0,"0.00",sprintf("%+.2f",r)) }
  iv <- function(key,m) paste0("[",f2(x[key,paste0(m,"_lo")]),", ",f2(x[key,paste0(m,"_hi")]),"]")
  g <- function(key,m,s="estimate") x[key,paste0(m,"_",s)]
  cat("Source: ",paste(src,collapse=", "),".  Bootstrap draws: ",paste(B,collapse=", "),
      ".  Benchmark checks passed: ",sum(checks$pass)," of ",nrow(checks),".\n\n",sep="")
  cat("Mother-father differences in changes, percentage points. Two dates = employed at k=-1 and at k.\n")
  cat("Reweighted = main coefficients on the two-date cells and weights (common weights).\n\n")
  print(data.frame(row.names=NULL,outcome=x[ys,"outcome"],main=f2(g(ys,"main")),
    reweighted=f2(g(ys,"aligned")),two_dates=f2(g(ys,"paired")),two_dates_95=iv(ys,"paired"),
    reweighted_minus_two=f2(g(ys,"aligned_minus_paired")),
    reweighted_minus_two_95=iv(ys,"aligned_minus_paired"),
    main_minus_two=f2(g(ys,"main_minus_paired")),main_minus_two_95=iv(ys,"main_minus_paired")))
  cat("\nJoint Wald tests of equality (three independent contrasts):\n")
  for (k in c("aligned_minus_paired","main_minus_paired"))
    cat(sprintf("  %-22s p = %s\n",k,
                format(round(w$wald_p[w$comparison==k],3),nsmall=3)))
  gap <- g("any_workplace","aligned_minus_paired")-g("paid","aligned_minus_paired")-
    g("own_only","aligned_minus_paired")
  cat(sprintf("\nIdentity check: overall difference - paid-time difference - own-only difference = %.2e\n",gap))

  # Prompts tied to the places in the paper that rest on the main estimates. Each
  # REVIEW names the places to reread. OK means the prompt did not fire.
  flag <- function(fire,text,where) cat(sprintf("  [%s] %s\n         Concerns: %s\n",
    if (isTRUE(fire)) "REVIEW" else "OK", text, where))
  incl0 <- function(key,m) round(g(key,m,"lo"),2)<=0 && round(g(key,m,"hi"),2)>=0
  fifth <- function(key) abs(g(key,"aligned_minus_paired"))>=abs(g(key,"main"))/5
  share <- function(m) g("paid_only",m)/g("paid",m)
  cat("\nFraming prompts (the paper's yardstick for a material move is about a fifth, Section 5.2):\n")
  flag(sign(g("any_workplace","paired"))!=sign(g("any_workplace","main")) || incl0("any_workplace","paired"),
       sprintf("Overall participation, two dates: %s %s (main %s).",f2(g("any_workplace","paired")),
               iv("any_workplace","paired"),f2(g("any_workplace","main"))),
       "the fall in overall participation: abstract, Introduction, Section 5.1, Conclusion")
  flag(!incl0("any_workplace","aligned_minus_paired") || fifth("any_workplace"),
       sprintf("Overall participation, reweighted minus two dates: %s %s.",
               f2(g("any_workplace","aligned_minus_paired")),iv("any_workplace","aligned_minus_paired")),
       "the fall in overall participation and Section 5.3; the second paragraph of the Conclusion")
  flag(!incl0("own_only","paired") || !incl0("own_only","aligned_minus_paired"),
       sprintf("Own time only, two dates: %s %s; reweighted minus two dates: %s %s.",
               f2(g("own_only","paired")),iv("own_only","paired"),
               f2(g("own_only","aligned_minus_paired")),iv("own_only","aligned_minus_paired")),
       "own time only: Section 5.1 ('little evidence of a net offset', 'allow a modest offset'), Section 5.4, Conclusion")
  flag(!is.finite(share("paired")) || share("paired")<0.5,
       sprintf("Share of the paid-time change in paid time only: two dates %.0f%%, main %.0f%%.",
               100*share("paired"),100*share("main")),
       "most of the fall is in paid time only: abstract, Introduction, Section 5.1, Conclusion")

  # The paid-time row against the numbers that the paper prints (registry keys sel.post.*).
  printed <- c(main=-9.76,reweighted=-9.74,two_dates=-10.12,
               reweighted_minus_two=0.37,main_minus_two=0.36)
  now <- round(c(g("paid","main"),g("paid","aligned"),g("paid","paired"),
                 g("paid","aligned_minus_paired"),g("paid","main_minus_paired")),2)
  cat("\nPaid-time row against the values that the paper prints (Section 5.3 and Online Appendix E.9):\n")
  print(data.frame(row.names=NULL,quantity=names(printed),printed=sprintf("%+.2f",printed),
                   this_run=sprintf("%+.2f",now),match=abs(now-printed)<0.005))
  invisible(x)
}

# Rewrite the two table files from the CSV files of a completed final run,
# without new estimation.
rebuild_paired_tables <- function(run_dir, out_dir = file.path(run_dir,"final","tables_v10_14"),
                                  checks = "HILDA_paired_v10_14") {
  if (!file.exists(file.path(checks,"paired_four.R")))
    stop("Cannot find ",file.path(checks,"paired_four.R"),". Run from the project root.")
  if (file.exists(out_dir) && length(list.files(out_dir,all.files=TRUE,no..=TRUE)))
    stop("Choose an empty out_dir. Existing tables are preserved.")
  module <- new.env(parent=globalenv())
  sys.source(file.path(checks,"paired_four.R"),envir=module)
  result <- module$pf_read_final(file.path(run_dir,"final"))
  B <- unique(result$pooled$total)
  if (length(B)!=1L) stop("The pooled results mix runs with different numbers of draws.")
  dir.create(out_dir,recursive=TRUE,showWarnings=FALSE)
  module$pf_fragments(result,out_dir,B)
  files <- normalizePath(file.path(out_dir,c("paired_four.tex","paired_multiplicity.tex")),
                         winslash="/",mustWork=TRUE)
  message("Both tables rewritten. Review them inside the secure environment before release.")
  print(files)
  invisible(files)
}
