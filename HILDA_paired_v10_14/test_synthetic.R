# Run with Rscript --vanilla test_synthetic.R from this directory.
# Synthetic records only. All generated files go to a temporary directory.
source("paired_four.R")
source("fixture.R")
stopifnot(requireNamespace("fixest",quietly=TRUE),requireNamespace("dplyr",quietly=TRUE))
fixest::setFixest_nthreads(1L)
h <- new.env(); sys.source("sa_common_weights.R",envir=h)
must_fail <- function(e) stopifnot(inherits(try(force(e),silent=TRUE),"try-error"))
near <- function(x,y,tol=1e-7) stopifnot(length(x)==length(y),all(abs(x-y)<tol))
# Hand example: g=14, k=1. Worker 1 goes paid only -> both after a gap.
# Worker 2 (control woman) changes neither -> own only. The father's
# and control man's histories are constant. Controls observed on a single
# date and a parent from a different birth cohort must be excluded.
x <- expand.grid(person_id=1:7,wave=12:15)
x$female <- as.integer(x$person_id %in% c(1L,2L,5L,7L))
x$treated <- as.integer(x$person_id %in% c(1L,3L,7L))
x$k <- ifelse(x$treated==0,NA,x$wave-ifelse(x$person_id==7L,13L,14L))
x$employed <- as.integer(!(x$person_id==1L & x$wave==14L |
              x$person_id==5L & x$wave==13L | x$person_id==6L & x$wave==15L))
x$training_module_asked <- 1
x$jttpewt_any <- as.integer(x$person_id==1L)
x$jttpeot_any <- as.integer(x$person_id %in% c(1,2) & x$wave==15)
d <- pf_frame(x)
cs <- data.frame(g=14,k=c(1,0,-2))
q <- pf_pairs(d,cs,flows=TRUE)
stopifnot(all(q$n[1,]==1),q$keep[1],!q$keep[2],q$keep[3])
near(q$w[1,]-q$m[1,],c(-1,-1,1,1))
near(q$flows$mothers[q$flows$from=="paid_only" & q$flows$to=="both"],1)
# Skipped routing is zero in the main analysis and excluded in the asked-both check.
ix <- x$person_id==3 & x$wave==13
x$training_module_asked[ix] <- 0
x$jttpewt_any[ix] <- NA
d2 <- pf_frame(x)
stopifnot(pf_pairs(d2,cs)$keep[1],!pf_pairs(d2,cs,asked=TRUE)$keep[1])
must_fail(pf_frame(rbind(x,x[1,])))
bad <- x; bad$jttpewt_any[ix] <- 1; must_fail(pf_frame(bad))
bad <- x; bad$k[1] <- 99; must_fail(pf_frame(bad))
bad <- x; bad$female[1] <- 0; must_fail(pf_frame(bad))
bad <- x; bad$employed[1] <- NA; must_fail(pf_frame(bad))
bad <- x; bad$jttpeot_any[1] <- NA; must_fail(pf_frame(bad))

# Unbalanced panel, singletons, returners, duplicated bootstrap histories,
# and one cohort with no mothers eligible as pairs at +2.
ev <- make_test()
ev$employed[ev$female==1 & ev$k %in% 2 & ev$wave==22 &
            ev$person_id %in% ev$person_id[ev$wave==19 & ev$employed==1]] <- 0L
d <- pf_frame(ev)
b <- pf_path(d,h,transitions=TRUE)
stopifnot(b$coverage$paired_cells[1]<b$coverage$main_cells[1],
          b$coverage$mass_covered[1]<1,nrow(b$flows)==16L)
check <- pf_sampler(d)()
stopifnot(!anyDuplicated(check[c("id","wave")]),all(table(check$id)==13L))
# Independent reference calculation using an inner join for each calendar pair.
# Check the entire pooled four-state gap and the paid-total estimates.
a <- subset(d,worked)
z <- pf_fit(a,"paid",h)
cells <- z$cell[z$cell$k>=0,]
s <- matrix(NA_real_,nrow(cells),6L)
for(i in seq_len(nrow(cells))) {
  g <- cells$g[i]; k <- cells$k[i]
  l <- a[a$wave==g-1,c("id",pf_states)]
  r <- a[a$wave==g+k & (a$treated==0|a$cohort==g),c("id","female","treated",pf_states)]
  p <- merge(l,r,by="id")
  groups <- factor(p$female*2+p$treated,levels=0:3)
  if(any(table(groups)==0L)) next
  ch <- as.matrix(p[paste0(pf_states,".y")])-as.matrix(p[paste0(pf_states,".x")])
  mu <- sapply(split(seq_len(nrow(ch)),groups),function(ii) colMeans(ch[ii,,drop=FALSE]))
  s[i,] <- c(mu[,4]-mu[,3]-mu[,2]+mu[,1],sum(p$treated),cells$b[i])
}
s <- s[complete.cases(s),,drop=FALSE]
near(b$est[1,pf_states,"paired"],apply(s[,1:4],2,weighted.mean,w=s[,5]))
near(b$est[1,"paid","aligned"],weighted.mean(s[,6],s[,5]))
near(b$est[1,"paid","main"],z$post["est"])
stopifnot(!all(pf_benchmarks(d,b)$pass))
# All four outcomes have common draws, joint covariance and consistent contrasts.
out <- tempfile("pf-")
seed_before <- .Random.seed
have_digest <- requireNamespace("digest",quietly=TRUE)
ans <- run_paired_four(ev,out,"synthetic",B=19L,seed=27L,transitions=TRUE,
    checkpoint_every=if(have_digest) 8L else 0L)
if(have_digest) {
  # Simulate an interruption after draw 16 in a fresh test directory.
  partial <- tempfile("pf-resume-")
  dir.create(file.path(partial,"checkpoints"),recursive=TRUE)
  fs <- list.files(file.path(out,"checkpoints"),pattern="rds$",full.names=TRUE)
  stopifnot(length(fs)==3L,all(file.copy(fs[1:2],file.path(partial,"checkpoints"))))
  resumed <- run_paired_four(ev,partial,"synthetic",B=19L,seed=27L,transitions=TRUE,
      resume=TRUE,checkpoint_every=8L)
  stopifnot(identical(ans$pooled,resumed$pooled),identical(ans$paths,resumed$paths),
            identical(ans$draw_support,resumed$draw_support))
  must_fail(run_paired_four(ev,partial,"synthetic",B=19L,seed=42L,resume=TRUE,checkpoint_every=8L))
}
stopifnot(identical(seed_before,.Random.seed),length(list.files(out,pattern="\\.tex$"))==0L)
must_fail(run_paired_four(ev,out,"synthetic",B=2L))
p <- ans$pooled
stopifnot(all(p$draws==19L),all(is.finite(p$se)),all(p$lo<=p$hi),
          nrow(ans$joint_comparisons)==2L,all(ans$joint_comparisons$rank==3L))
for(m in pf_metrics) {
  a <- p[p$comparison==m,]
  v <- setNames(a$estimate,a$outcome)
  near(sum(v[pf_states]),0); near(v["paid"],v["paid_only"]+v["both"])
  near(v["own"],v["own_only"]+v["both"]); near(v["any_workplace"],-v["neither"])
  near(v["paid_own"],v["paid_only"]-v["own_only"])
  near(a$se[a$outcome=="any_workplace"],a$se[a$outcome=="neither"])
}
for(t in split(ans$multiplicity,ans$multiplicity$family)) {
  near(t$p_holm,p.adjust(t$p_raw,"holm"))
  stopifnot(all(t$p_rw>=1/20),all(t$p_rw<=1),
            all(diff(t$p_rw[order(abs(t$estimate/t$se_boot),decreasing=TRUE)])>=0))
}
stopifnot(sum(pf_displayed_holm()$holm_approx<.001)==4L)
# The incremental change in workplace participation must be own time alone.
for(m in pf_metrics) {
  a <- p[p$comparison==m,]
  z <- setNames(a$estimate,a$outcome)
  near(z["any_workplace"]-z["paid"],z["own_only"])
}
j <- subset(ans$joint_outcomes,sample=="full_roster")
z <- setNames(j$estimate,j$outcome)
near(z["working_any"]-z["working_paid"],z["working_own_only"])
stopifnot(length(unique(j$fitted))==1L,all(j$fitted>sum(ev$employed)),
          all(ans$draw_support$main_cells>=ans$draw_support$paired_cells),
          nrow(ans$draw_support)==19L)
m <- ans$comparison_pp
near(m$paired_estimate,100*subset(p,comparison=="paired")$estimate[match(m$outcome,subset(p,comparison=="paired")$outcome)])
near(m$main_minus_paired_estimate,m$main_estimate-m$paired_estimate)
near(m$aligned_minus_paired_estimate,m$aligned_estimate-m$paired_estimate)
near(sum(as.matrix(ans$paired_covariance[,-1])),0)
check_extra <- pf_extra_checks(b,ans$joint_outcomes)
stopifnot(nrow(check_extra)==9,any(!check_extra$pass))
must_fail(run_paired_four(ev,tempfile(),"hilda",B=2L))
source("generate_tables.R")
must_fail(generate_paired_tables(ev=ev,checks="."))
# An independent two-date run with missing interviews, not coded as zero.
drop <- ev[!(ev$wave==18 & ev$person_id%%9==0),]
dd <- pf_frame(drop)
q2 <- pf_pairs(dd,cs=data.frame(g=18,k=c(0,1)))
stopifnot(q2$n[1,1]==length(intersect(
 dd$id[dd$cohort==18 & dd$female==1 & dd$wave==17 & dd$worked],
 dd$id[dd$cohort==18 & dd$female==1 & dd$wave==18 & dd$worked])))
# Synthetic typesetting is marked and does not use either production filename.
tmp <- tempfile(); dir.create(tmp)
must_fail(pf_fragments(ans,tmp,19L))
pf_fragments(ans,tmp,19L,preview=TRUE)
for(fn in c("paired_four.tex","paired_multiplicity.tex")) {
  stopifnot(!file.exists(file.path(tmp,fn)))
  tex <- readLines(file.path(tmp,paste0("TEST_",fn)))
  stopifnot(any(grepl("SYNTHETIC TEST ONLY",tex,fixed=TRUE)))
}
# Every row of the exported table carries the two-date estimate and the
# reweighted-minus-two-dates difference on common weights, with intervals.
tex <- readLines(file.path(tmp,"TEST_paired_four.tex"))
cp <- ans$comparison_pp; rownames(cp) <- cp$outcome
nums <- function(s) as.numeric(regmatches(s,gregexpr("[-+]?[0-9]+\\.[0-9]{2}",s))[[1]])
fmt <- function(v) { r <- round(v,2); ifelse(r==0,"0.00",sprintf("%+.2f",r)) }
cols <- c("main_estimate","aligned_estimate","paired_estimate","paired_lo","paired_hi",
          "aligned_minus_paired_estimate","aligned_minus_paired_lo","aligned_minus_paired_hi")
for(key in c(pf_states,"any_workplace","paid","own")) {
  line <- tex[startsWith(tex,paste0(pf_labels[[key]]," & "))]
  stopifnot(length(line)==1L)
  near(nums(line),unname(round(unlist(cp[key,cols]),2)),1e-9)
}
stopifnot(any(grepl("Reweighted minus two dates",tex,fixed=TRUE)),
          !any(grepl("Main minus paired",tex,fixed=TRUE)))
# The sentences for Section 5.4 and the conclusion give overall participation and
# own time only, with their common-weight differences and intervals.
for(macro in c("PairedWorkSummary","PairedWorkConclusion")) {
  s <- tex[startsWith(tex,paste0("\\newcommand{\\",macro,"}"))]
  stopifnot(length(s)==1L)
  for(key in c("any_workplace","own_only")) {
    v <- fmt(unlist(cp[key,c("paired_estimate","aligned_minus_paired_estimate",
                             "aligned_minus_paired_lo","aligned_minus_paired_hi")]))
    stopifnot(all(vapply(paste0("$",v,"$"),grepl,logical(1),x=s,fixed=TRUE)))
  }
}
s <- tex[startsWith(tex,"\\newcommand{\\PairedWorkSummary}")]
stopifnot(grepl(paste0("$",fmt(cp["paid","aligned_minus_paired_estimate"]),"$"),s,fixed=TRUE),
          sum(grepl("Both intervals include zero.|Both intervals exclude zero.|excludes zero.",s))==1L)
# Panel C of the test table is the common-weight family.
mt <- readLines(file.path(tmp,"TEST_paired_multiplicity.tex"))
i <- grep("C. Reweighted main minus two dates",mt,fixed=TRUE)
stopifnot(length(i)==1L)
m <- subset(ans$multiplicity,family=="aligned_difference4")
for(r in seq_len(4)) {
  stopifnot(grepl(pf_labels[[m$outcome[r]]],mt[i+r],fixed=TRUE))
  near(nums(gsub("$-$","-",mt[i+r],fixed=TRUE))[1:2],round(100*c(m$estimate[r],m$se_normal[r]),2),1e-9)
}
# Rebuilding from saved CSV files gives the same tables as the in-memory result.
fin <- tempfile("pf-final-"); dir.create(fin)
for(f in list.files(out,pattern="\\.csv$",full.names=TRUE)) {
  z <- read.csv(f,stringsAsFactors=FALSE); z$source <- "hilda"
  write.csv(z,file.path(fin,basename(f)),row.names=FALSE,na="")
}
must_fail(pf_read_final(fin))
write.csv(data.frame(metric="stub",observed=1,target=1,tolerance=0,pass=TRUE),
          file.path(fin,"benchmark_checks.csv"),row.names=FALSE)
rb <- pf_read_final(fin)
t1 <- tempfile(); t2 <- tempfile(); dir.create(t1); dir.create(t2)
pf_fragments(ans,t1,19L,preview=TRUE); pf_fragments(rb,t2,19L,preview=TRUE)
for(fn in c("TEST_paired_four.tex","TEST_paired_multiplicity.tex"))
  stopifnot(identical(readLines(file.path(t1,fn)),readLines(file.path(t2,fn))))
must_fail(pf_read_final(out))
must_fail(pf_fragments(rb,t2,19L))
# The review prints the requested comparison and four framing prompts.
rv <- tempfile("pf-review-"); dir.create(file.path(rv,"final"),recursive=TRUE)
stopifnot(all(file.copy(list.files(fin,full.names=TRUE),file.path(rv,"final"))))
txt <- capture.output(review_paired_results(rv))
stopifnot(any(grepl("reweighted_minus_two_95",txt,fixed=TRUE)),
          sum(grepl("^  \\[(OK|REVIEW)\\]",txt))==4L,any(grepl("Identity check",txt,fixed=TRUE)))
must_fail(rebuild_paired_tables(rv,out_dir=tempfile(),checks="."))
cat("PASS: synthetic endpoints, routing, sample restrictions, independent weights, annual identities, joint outcomes, paired differences, covariance, adjusted tests, common-weight tables, rebuild from saved files, review, release checks and marked preview.\n")
