# Four workplace attendance outcomes around first birth. HILDA Release 24.
pf_frame <- function(ev) {
  vars <- c("person_id","wave","female","treated","k","employed",
            "training_module_asked","jttpewt_any","jttpeot_any")
  if (!is.data.frame(ev)) stop("Pass the event roster from td_get('ev').")
  miss <- setdiff(vars,names(ev))
  if (length(miss)) stop("Missing roster columns: ",paste(miss,collapse=", "))
  d <- as.data.frame(ev)[,vars,drop=FALSE]
  if (!nrow(d) || anyNA(d$person_id) || any(!nzchar(trimws(as.character(d$person_id)))) || anyDuplicated(d[c("person_id","wave")]))
    stop("Missing ID or duplicate person-wave.")
  binary <- function(x) {
    if (is.factor(x)) x <- as.character(x)
    if (!is.logical(x) && !all(is.na(x) | x %in% 0:1))
      stop("Use the replication package's cleaned binary indicators.")
    as.integer(x)
  }
  for (nm in setdiff(vars,c("person_id","wave","k"))) d[[nm]] <- binary(d[[nm]])
  if (anyNA(d[c("female","treated","wave","training_module_asked")]) ||
      !is.numeric(d$wave) || !all(d$wave %in% 12:24) || !is.numeric(d$k) ||
      anyNA(d$k[d$treated==1])) stop("Check wave, sex, treatment, routing and event time.")
  d$id <- match(d$person_id,unique(d$person_id))
  d$person_id <- NULL
  d$k[d$treated==0] <- NA_real_
  if (any(!((d$wave[d$treated==1]-d$k[d$treated==1]) %in% 13:24))) stop("Invalid cohort.")
  d$cohort <- ifelse(d$treated==1,d$wave-d$k,10000L)
  if (!all(d$cohort %in% c(13:24,10000L)) ||
      anyDuplicated(unique(d[c("id","cohort","female")])$id))
    stop("Check the birth clock and within-person consistency of cohort and sex.")
  d$asked <- d$training_module_asked
  d$paid <- d$jttpewt_any
  d$own <- d$jttpeot_any
  if (any(d$asked==0 & (d$paid %in% 1 | d$own %in% 1)))
    stop("Training reported in an unasked module. Review the routing variables.")
  d$paid[d$asked==0] <- 0L
  d$own[d$asked==0] <- 0L
  d$worked <- d$employed %in% 1
  if (any(d$worked & (is.na(d$paid) | is.na(d$own))))
    stop("Employed responses are missing. Reconcile both workplace items before pooling.")
  # The published roster has no unknown employment status.
  if (anyNA(d$employed)) stop("Employment missing on the roster. Resolve without treating missing as non-employment.")

  d$both <- d$paid*d$own
  d$paid_only <- d$paid-d$both
  d$own_only <- d$own-d$both
  d$neither <- 1-d$paid_only-d$own_only-d$both
  d$paid_own <- d$paid-d$own
  d$paid_only_both <- d$paid_only-d$both
  d$any_workplace <- 1-d$neither
  d$post <- d$treated==1 & d$k>=0
  d$ref <- d$treated==1 & d$k==-1
  d$idx <- seq_len(nrow(d))
  stopifnot(all(rowSums(d[d$worked,c("paid_only","own_only","both","neither")])==1L))
  d[order(d$id,d$wave),]
}

# Rows retained by each sex-specific regression. Model objects never leave this function.
pf_fit <- function(d,y,h,boot=FALSE) {
  arm <- function(s) {
    a <- d[d$female==s & is.finite(d[[y]]),,drop=FALSE]
    a$resp <- a[[y]]
    if (!boot) {
      fit <- fixest::feols(resp ~ sunab(cohort,wave,ref.p=-1) | id + wave,
           data=a,cluster=~id,data.save=TRUE,fixef.rm="singleton",notes=FALSE)
    } else {
      fit <- fixest::feols(resp ~ sunab(cohort,wave,ref.p=-1) | id + wave,
           data=a,vcov="iid",data.save=TRUE,fixef.rm="singleton",notes=FALSE)
    }
    list(c=h$sa_cells(fit,need_V=!boot,check=!boot),
         used=a$idx[fixest::obs(fit)],n=stats::nobs(fit))
  }
  f <- arm(1); m <- arm(0)
  gap <- h$sa_common_gap(f$c,m$c,scheme="pooled")
  cells <- as.data.frame(gap$weights)
  key <- function(x) paste(x$g,x$k,sep="/")
  lookup <- function(a) a$c$cells$est[match(key(cells),key(a$c$cells))]
  cells$b <- lookup(f)-lookup(m)
  cells$mass <- cells$n_w+cells$n_m
  if (any(!is.finite(cells$b)) || any(cells$mass<=0)) stop("Invalid cohort support.")
  rows <- sort(c(f$used,m$used))
  stopifnot(length(rows)==f$n+m$n, !anyDuplicated(rows))
  list(k=gap$k,b=as.numeric(gap$g),V=gap$V,post=gap$post,cell=cells,rows=rows,
       nf=f$n,nm=m$n)
}


pf_states <- c("paid_only","own_only","both","neither")
pf_family <- c(pf_states,"paid","own","paid_own")
pf_ys <- c(pf_family,"any_workplace","paid_only_both")
pf_metrics <- c("main","aligned","paired","main_minus_paired","aligned_minus_paired",
                "paired_mothers","paired_fathers","asked_both")
# Row labels follow the paper's tables tab:states, tab:training_main and tab:multiple_testing.
pf_labels <- c(paid_only="Paid time only",own_only="Own time only",both="Both",
               neither="Neither",paid="Paid-time training",own="Own-time training",
               paid_own="Paid less own time",any_workplace="Paid or own time",
               paid_only_both="Paid time only less both")

# Linear combinations apply to changes, so the change in a complement changes sign.
pf_expand <- function(m) {
  m <- as.matrix(m[,pf_states,drop=FALSE])
  stopifnot(all(is.finite(m)),max(abs(rowSums(m)))<1e-6)
  a <- m[,1]; b <- m[,2]; cc <- m[,3]
  cbind(m,paid=a+cc,own=b+cc,paid_own=a-b,any_workplace=-m[,4],paid_only_both=a-cc)
}

# Fit every state directly, including neither, in all draws. The original
# sample also checks every derived contrast against a separate regression.
pf_main <- function(d,h,boot=FALSE) {
  a <- d[d$worked,,drop=FALSE]
  ys <- if (boot) pf_states else pf_ys
  fs <- setNames(lapply(ys,function(y) pf_fit(a,y,h,boot)),ys)
  ref <- fs[[1L]]; cs <- ref$cell[c("g","k","mass")]
  for (z in fs) {
    if (!identical(z$rows,ref$rows) || !identical(z$cell[c("g","k","mass")],cs))
      stop("Outcome-specific estimation sample or support.")
  }
  b <- do.call(cbind,lapply(fs,function(z) z$cell$b))
  expanded <- pf_expand(b)
  if (max(abs(expanded[,ys]-b))>1e-6) stop("Cell-level identity failed.")
  post <- cs$k>=0
  stopifnot(any(post),all(cs$k != -1),!anyDuplicated(cs[c("g","k")]))
  est <- vapply(fs,function(z) z$post[["est"]],numeric(1))
  se <- vapply(fs,function(z) z$post[["se"]],numeric(1))
  chk <- drop(crossprod(cs$mass[post]/sum(cs$mass[post]),b[post,,drop=FALSE]))
  if (max(abs(est-chk))>1e-6) stop("Pooled coefficients use different weights.")
  list(cells=cs,b=expanded,n=length(ref$rows),se=se)
}

# Look up each person's two observations at the exact corresponding waves.
# Row indices and histories remain in memory. Intervening employment is unrestricted.
pf_pairs <- function(d,cs,asked=FALSE,flows=FALSE) {
  ok <- d$worked & (!asked | d$asked==1L)
  loc <- matrix(NA_integer_,max(d$id),13L)
  loc[cbind(d$id[ok],d$wave[ok]-11L)] <- which(ok)
  y <- as.matrix(d[pf_states])
  n <- matrix(0L,nrow(cs),4L,dimnames=list(NULL,c("mothers","women","fathers","men")))
  w <- m <- matrix(NA_real_,nrow(cs),4L,dimnames=list(NULL,pf_states))
  if(flows) {
    state <- max.col(y[ok,,drop=FALSE],ties.method="first")
    st <- rep(NA_integer_,nrow(d)); st[ok] <- state
    flow_sum <- matrix(0,4,16); total <- 0
  }
  for (j in seq_len(nrow(cs))) {
    g <- cs$g[j]; k <- cs$k[j]
    ib <- loc[,g-1L-11L]; it <- loc[,g+k-11L]
    use <- which(!is.na(ib) & !is.na(it) & (d$cohort[it]==g | d$treated[it]==0L))
    if(!length(use)) next
    ib <- ib[use]; it <- it[use]
    arm <- 1L + 2L*(1L-d$female[it]) + (1L-d$treated[it])
    n[j,] <- tabulate(arm,nbins=4L)
    if (any(n[j,]==0L)) next
    dy <- y[it,,drop=FALSE]-y[ib,,drop=FALSE]
    mu <- rowsum(dy,arm,reorder=TRUE)/n[j,]
    w[j,] <- mu[1,]-mu[2,]; m[j,] <- mu[3,]-mu[4,]
    if(flows && k>=0) {
      code <- 4L*(st[ib]-1L)+st[it]
      f <- matrix(tabulate((arm-1L)*16L+code,nbins=64L),4,16,byrow=TRUE)/n[j,]
      mass <- n[j,1]+n[j,3]
      flow_sum <- flow_sum+mass*f; total <- total+mass
    }
  }
  keep <- rowSums(n>0)==4L
  result <- list(n=n,keep=keep,weights=n[,1]+n[,3],w=w,m=m)
  if(flows && total>0) {
    f <- flow_sum/total
    stopifnot(max(abs(rowSums(f)-1))<1e-9)
    result$flows <- data.frame(from=rep(pf_states,each=4),to=rep(pf_states,4),
      mothers=f[1,],women=f[2,],fathers=f[3,],men=f[4,],
      difference=f[1,]-f[2,]-f[3,]+f[4,])
  }
  result
}

pf_mean <- function(x,idx,w) drop(crossprod(w[idx]/sum(w[idx]),x[idx,,drop=FALSE]))
pf_path <- function(d,h,boot=FALSE,transitions=FALSE) {
  f <- pf_main(d,h,boot)
  cs <- f$cells
  a <- pf_pairs(d,cs,flows=transitions && !boot)
  b <- pf_pairs(d,cs,asked=TRUE)
  if(!any(a$keep & cs$k>=0) || !any(b$keep & cs$k>=0)) stop("No paired post-birth cells.")
  horizons <- c("pooled",as.character(sort(unique(cs$k))))
  arr <- array(NA_real_,c(length(horizons),length(pf_ys),length(pf_metrics)),
    dimnames=list(horizons,pf_ys,pf_metrics))
  sizes <- vector("list",length(horizons))
  for (r in seq_along(horizons)) {
    keep <- if (r==1L) cs$k>=0 else cs$k==as.integer(horizons[r])
    u <- a$keep & keep; v <- b$keep & keep
    arr[r,,"main"] <- pf_mean(f$b,keep,cs$mass)
    if (any(u)) {
      mat <- rbind(aligned=pf_mean(f$b,u,a$weights)[pf_states],
        paired_mothers=pf_mean(a$w,u,a$weights),paired_fathers=pf_mean(a$m,u,a$weights))
      res <- t(pf_expand(mat))
      arr[r,,colnames(res)] <- res
      arr[r,,"paired"] <- res[,"paired_mothers"]-res[,"paired_fathers"]
      arr[r,,"main_minus_paired"] <- arr[r,,"main"]-arr[r,,"paired"]
      arr[r,,"aligned_minus_paired"] <- res[,"aligned"]-arr[r,,"paired"]
    }
    if (any(v)) arr[r,,"asked_both"] <- pf_expand(rbind(pf_mean(b$w-b$m,v,b$weights)))[1,]
    sizes[[r]] <- data.frame(horizon=horizons[r],main_cells=sum(keep),paired_cells=sum(u),
      paired_cohorts=length(unique(cs$g[u])),mass_covered=sum(cs$mass[u])/sum(cs$mass[keep]),
      asked_cells=sum(v),asked_parent_pairs=sum(b$weights[v]),
      as.list(colSums(a$n[u,,drop=FALSE])))
  }
  stopifnot(all(is.finite(arr[1,,])), max(abs(colSums(arr[1,pf_states,])))<1e-6)
  if (!is.null(a$flows)) {
    flow <- matrix(a$flows$difference,4,4,byrow=TRUE)
    stopifnot(max(abs(colSums(flow)-rowSums(flow)-arr[1,pf_states,"paired"]))<1e-7)
  }
  # Any workplace attendance minus paid time is own time only, in
  # each sample, weighting scheme, horizon and bootstrap replicate.
  check_gap <- arr[,"any_workplace",]-arr[,"paid",]-arr[,"own_only",]
  stopifnot(max(abs(check_gap),na.rm=TRUE)<1e-6)
  list(est=arr,coverage=do.call(rbind,sizes),n=f$n,se=f$se,flows=a$flows)
}


# Sample complete roster histories, stratifying by sex and ever-parent status.
# Assign fresh IDs to repeated selections so the fixed effects and matching agree.
pf_sampler <- function(d) {
  index <- split(seq_len(nrow(d)),factor(d$id,levels=seq_len(max(d$id))))
  people <- d[match(seq_along(index),d$id),]
  strata <- split(people$id,interaction(people$female,people$treated,drop=TRUE))
  if(length(strata)!=4L) stop("Need parents and never-treated controls of both sexes.")
  function() {
    picked <- unlist(lapply(strata,function(z) z[sample.int(length(z),length(z),TRUE)]),
                     use.names=FALSE)
    rows <- index[picked]
    a <- d[unlist(rows,use.names=FALSE),,drop=FALSE]
    a$id <- rep(seq_along(rows),lengths(rows)); a$idx <- seq_len(nrow(a))
    a
  }
}

# Pooled benchmarks in native probability units. Tolerances reflect display rounding.
pf_benchmarks <- function(d,base) {
  p <- base$est["pooled",,]
  n <- base$coverage[1L,]
  roster <- c(person_waves=nrow(d),people=length(unique(d$id)),
    parents=length(unique(d$id[d$treated==1])),employed=sum(d$worked),
    skipped_employed=sum(d$worked & d$asked==0),fitted=base$n,
    post_cells=n$paired_cells,cohorts=n$paired_cohorts,mass=n$mass_covered)
  effects <- c(p[pf_states,"main"],paid=p["paid","main"],own=p["own","main"],
    contrast=p["paid_own","main"],paired_paid=p["paid","paired"],
    aligned_paid=p["paid","aligned"],asked_paid=p["paid","asked_both"])
  target <- c(68361,10902,2708,57271,8,55121,78,12,1,
              -.0902,.0030,-.0074,.0946,-.0976,-.004,-.0931,-.1012,-.0974,-.1010)
  values <- c(roster,effects)
  tol <- rep(0.000051,length(values)); tol[seq_along(roster)] <- 1e-9
  tol[names(values)=="own"] <- .00051
  data.frame(metric=names(values),observed=unname(values),target=target,tolerance=tol,
    pass=abs(unname(values)-target)<=tol)
}

# Two-sided centred bootstrap max-|t|, scaled with one bootstrap SD per outcome.
# Keep all outcomes on the same set of draws, with the same step-down ordering.
pf_tests <- function(est,draws,se=NULL,group) {
  stopifnot(identical(names(est),colnames(draws)),all(is.finite(draws)))
  sb <- apply(draws,2,stats::sd)
  if(is.null(se)) se <- sb
  ok <- all(is.finite(sb) & sb>0 & is.finite(se) & se>0)
  rw <- raw <- rep(NA_real_,length(est))
  if(ok) {
    raw <- 2*stats::pnorm(-abs(est/se))
    z <- abs(est/sb); o <- order(z,decreasing=TRUE)
    zstar <- abs(sweep(sweep(draws,2,est,"-"),2,sb,"/"))
    for(j in seq_along(o)) {
      m <- apply(zstar[,o[j:length(o)],drop=FALSE],1,max)
      rw[o[j]] <- (1+sum(m>=z[o[j]]))/(1+nrow(draws))
    }
    rw[o] <- cummax(rw[o])
  }
  data.frame(family=group,outcome=names(est),estimate=unname(est),se_normal=unname(se),
    se_boot=unname(sb),p_raw=unname(raw),p_holm=unname(stats::p.adjust(raw,"holm")),
    p_rw=rw,draws=nrow(draws),row.names=NULL)
}

pf_infer <- function(base,sims) {
  a <- base$est; B <- dim(sims)[4]
  idx <- expand.grid(horizon=dimnames(a)[[1]],outcome=pf_ys,comparison=pf_metrics,
                     stringsAsFactors=FALSE)
  z <- matrix(sims,nrow=length(a))
  count <- rowSums(is.finite(z)); good <- count==B
  stats <- matrix(NA_real_,nrow(z),3L)
  stats[good,] <- t(apply(z[good,,drop=FALSE],1,function(v)
    c(stats::sd(v),stats::quantile(v,c(.025,.975),names=FALSE))))
  path <- data.frame(idx,estimate=as.vector(a),se=stats[,1],lo=stats[,2],hi=stats[,3],
                     draws=count,total=B,row.names=NULL)
  pooled <- path[path$horizon=="pooled",]
  test <- function(metric,ys,tag,se=NULL) {
    draws <- t(sims["pooled",ys,metric,])
    pf_tests(a["pooled",ys,metric],draws,se,tag)
  }
  tests <- rbind(test("main",pf_family,"main7",base$se[pf_family]),
    test("main",setdiff(pf_family,"neither"),"original6",base$se[setdiff(pf_family,"neither")]),
    test("paired",pf_states,"paired4"),
    test("main_minus_paired",pf_states,"difference4"),
    test("aligned_minus_paired",pf_states,"aligned_difference4"))
  leads <- as.character(-8:-2)
  wald <- do.call(rbind,lapply(c(pf_states,"paid","own","any_workplace"),function(y) {
    p <- NA_real_
    if(all(leads %in% dimnames(a)[[1]]) && B>length(leads)) {
      m <- t(sims[leads,y,"paired",])
      b <- a[leads,y,"paired"]
      if(all(is.finite(m)) && all(is.finite(b))) {
        V <- stats::cov(m)
        if(qr(V)$rank==length(b))
          p <- stats::pchisq(drop(crossprod(b,solve(V,b))),length(b),lower.tail=FALSE)
      }
    }
    data.frame(outcome=y,first=-8,last=-2,paired_wald_p=p)
  }))
  # Four shares sum to one, so use three independent dimensions for a joint
  # Wald comparison. All four remain in the individual step-down tests.
  equality <- do.call(rbind,lapply(c("main_minus_paired","aligned_minus_paired"),function(k) {
    keys <- pf_states[1:3]
    b <- a[1,keys,k]
    V <- stats::cov(t(sims[1,keys,k,]))
    r <- qr(V)$rank
    chi <- if(r==3L) drop(crossprod(b,solve(V,b))) else NA_real_
    data.frame(comparison=k,rank=r,statistic=chi,df=3L,
               wald_p=stats::pchisq(chi,3,lower.tail=FALSE))
  }))
  list(pooled=pooled,paths=path,paired_leads=wald,multiplicity=tests,
       joint_comparisons=equality)
}

# Diagnostic from the printed numbers, independent of the microdata bootstrap.
pf_displayed_holm <- function() {
  b <- c(-9.02,.30,-.74,9.46,-9.76,-.4,-9.31)
  s <- c(2.12,.65,.94,2.21,2.19,1.1,2.27)
  p <- 2*stats::pnorm(-abs(b/s))
  data.frame(outcome=pf_family,pp=b,se_pp=s,p_approx=p,holm_approx=stats::p.adjust(p,"holm"))
}


# Separate full-roster outcomes. Zero outside employment, even if training
# was reported earlier in the reference year. Do not drop skipped modules.
pf_joint <- function(d,h) {
  d$working_paid <- ifelse(d$worked,d$paid,0)
  d$working_any <- ifelse(d$worked,d$any_workplace,0)
  d$working_own_only <- ifelse(d$worked,d$own_only,0)
  ys <- c("employed","working_paid","working_any","working_own_only")
  fits <- setNames(lapply(ys,function(y) pf_fit(d,y,h)),ys)
  ref <- fits[[1]]
  for(f in fits) {
    stopifnot(identical(ref$rows,f$rows),
      identical(ref$cell[c("g","k","mass")],f$cell[c("g","k","mass")]))
  }
  stopifnot(max(abs(fits$working_any$cell$b-fits$working_paid$cell$b-
                      fits$working_own_only$cell$b))<1e-6)
  b <- vapply(fits,function(x) x$post[["est"]],numeric(1))
  s <- vapply(fits,function(x) x$post[["se"]],numeric(1))
  stopifnot(all(is.finite(b)),all(is.finite(s)))
  mid <- data.frame(sample="full_roster",outcome=ys,estimate=b,se=s,
    lo=b-stats::qnorm(.975)*s,hi=b+stats::qnorm(.975)*s,
    fitted=length(ref$rows),row.names=NULL)
  # Repeat after omitting only the employed interviews without the module.
  dr <- d[!d$worked | d$asked==1,]
  sensitivity <- do.call(rbind,lapply(ys[-1],function(y) {
    f <- pf_fit(dr,y,h)
    b <- f$post[["est"]]; s <- f$post[["se"]]
    data.frame(sample="omit_employed_skips",outcome=y,estimate=b,se=s,
      lo=b-stats::qnorm(.975)*s,hi=b+stats::qnorm(.975)*s,
      fitted=length(f$rows),row.names=NULL)
  }))
  rbind(mid,sensitivity)
}

# Values in percentage points for reading alongside Tables 3 and 4.
pf_comparison <- function(pooled) {
  ys <- c(pf_states,"any_workplace","paid","own","paid_only_both","paid_own")
  x <- data.frame(outcome=ys,label=unname(pf_labels[ys]))
  for (metric in pf_metrics) {
    p <- pooled[pooled$comparison==metric,]
    stopifnot(!anyDuplicated(p$outcome),setequal(p$outcome,ys))
    p <- p[match(ys,p$outcome),]
    for (nm in c("estimate","se","lo","hi"))
      x[[paste(metric,nm,sep="_")]] <- 100*p[[nm]]
  }
  x
}

# Compare published point estimates and sample counts only. No unpublished
# four-category paired effect is imposed or used to choose a specification.
pf_extra_checks <- function(base,joint) {
  j <- joint[joint$sample=="full_roster",]
  cv <- base$coverage[1,]
  x <- c(pairs_mothers=cv$mothers, pairs_fathers=cv$fathers,
    full_fitted=j$fitted[1], emp=j$estimate[j$outcome=="employed"],
    working_paid=j$estimate[j$outcome=="working_paid"],
    main_paid_only_se=base$se[["paid_only"]],main_own_only_se=base$se[["own_only"]],
    main_both_se=base$se[["both"]],main_neither_se=base$se[["neither"]])
  target <- c(5345,6376,66089,-.1455,-.1055,.0212,.0065,.0094,.0221)
  tol <- c(rep(0,3),rep(.000051,6))
  data.frame(metric=names(x),observed=unname(x),target=target,
             tolerance=tol,pass=is.finite(x)&abs(x-target)<=tol,row.names=NULL)
}

# These files contain only aggregate results and remain subject to review.
# Preview mode is for the test suite, carries visible warnings and uses different filenames.
# The text and Table pf_four compare the reweighted main estimate with the two-date
# estimate on common cohort and horizon weights (aligned_minus_paired). Terms and
# number formats follow the paper: tab:states for pf_four, tab:multiple_testing for the tests.
pf_fragments <- function(result,out,B,preview=FALSE) {
  if (!preview && (is.null(result$benchmarks) || !isTRUE(all(result$benchmarks$pass)) ||
                   B<999L || !all(result$pooled$total==B)))
    stop("Final tables require a complete, benchmarked HILDA run.")
  put <- function(lines,name) {
    target <- if (preview) paste0("TEST_",name) else name
    writeLines(lines,file.path(out,target),useBytes=TRUE)
  }
  stamp <- if(preview) "\\textbf{SYNTHETIC TEST ONLY.} " else ""
  x <- result$comparison_pp
  x <- x[,setdiff(names(x),"source"),drop=FALSE]
  stopifnot(all(is.finite(as.matrix(x[,-(1:2)]))))
  rownames(x) <- x$outcome
  ys <- c(pf_states,"any_workplace","paid","own")
  stopifnot(all(ys %in% rownames(x)))
  d <- "aligned_minus_paired"
  draws <- format(B,big.mark="{,}",scientific=FALSE,trim=TRUE)
  # Signed points to two decimals, as tab:states prints them. A rounded zero has no sign.
  num <- function(v) { r <- round(v,2); ifelse(r==0,"0.00",sprintf("%+.2f",r)) }
  math <- function(v) paste0("$",num(v),"$")
  get <- function(key,metric,stat="estimate") x[key,paste(metric,stat,sep="_")]
  est <- function(key,metric="paired") math(get(key,metric))
  ci <- function(key,metric="paired")
    paste0("$[",num(get(key,metric,"lo")),", ",num(get(key,metric,"hi")),"]$")
  span <- function(key,metric="paired")
    paste0(math(get(key,metric,"lo"))," to ",math(get(key,metric,"hi")))
  # Judged on the printed values, so the sentence agrees with the numbers beside it.
  covers0 <- function(key,metric)
    round(get(key,metric,"lo"),2)<=0 && round(get(key,metric,"hi"),2)>=0
  zero <- c(any=covers0("any_workplace",d),own=covers0("own_only",d))
  zero_text <- if (all(zero)) "Both intervals include zero." else
    if (!any(zero)) "Both intervals exclude zero." else
    if (zero[["any"]]) "The interval for own time only excludes zero." else
    "The interval for overall participation excludes zero."

  summary <- paste0("\\newcommand{\\PairedWorkSummary}{",stamp,
    "We also split the two-date comparison of Section~\\ref{sec:estimand} into the four groups. ",
    "Among workers employed at both dates, the estimated change in overall workplace participation is ",
    est("any_workplace")," points (95 percent bootstrap interval ",span("any_workplace"),"). ",
    "For own time only it is ",est("own_only")," points (",span("own_only"),"), for paid time only ",
    est("paid_only")," points, and for both paid and own time ",est("both")," points. ",
    "On common cohort and horizon weights, the reweighted main estimate minus the two-date estimate is ",
    est("any_workplace",d)," points for overall participation (",span("any_workplace",d),") and ",
    est("own_only",d)," points for own time only (",span("own_only",d),"). ",zero_text," ",
    "The difference for overall participation equals the paid-time difference, ",est("paid",d),
    " points, plus the difference for own time only. ",
    "Online Appendix Table~\\ref{tab:pf_four} reports every row.}")
  conc <- paste0("\\newcommand{\\PairedWorkConclusion}{",stamp,
    "Among workers employed at both dates, the estimated change in overall workplace participation is ",
    est("any_workplace")," points, and the estimated change for own time only is ",est("own_only"),
    " points. On common weights, the reweighted main estimate minus the two-date estimate is ",
    est("any_workplace",d)," points for overall participation (95 percent bootstrap interval ",
    span("any_workplace",d),") and ",est("own_only",d)," points for own time only (",
    span("own_only",d),").}")
  j <- subset(result$joint_outcomes,sample=="full_roster" & outcome=="working_any")
  stopifnot(nrow(j)==1)
  joint <- paste0("\\newcommand{\\PairedAnyJoint}{\\par ",stamp,
    "Replacing paid-time training with workplace training in paid or own time in $J_{it}$ gives a change of ",
    math(100*j$estimate)," points (SE ",sprintf("%.2f",100*j$se),", ",
    format(j$fitted,big.mark="{,}",scientific=FALSE,trim=TRUE)," fitted person-waves).}")

  w <- result$joint_comparisons
  wp <- function(k) { p <- w$wald_p[w$comparison==k]; stopifnot(length(p)==1L); p }
  pfmt <- function(p) if (p<.001) "p<0.001" else paste0("p=",sprintf("%.3f",p))
  test <- if (all(is.finite(w$wald_p))) paste0(
     "Because the four changes sum to zero, each joint test uses three of them. ",
     "On common weights, the joint Wald test that the reweighted main and two-date estimates are equal gives $",
     pfmt(wp("aligned_minus_paired")),"$. Comparing the main and two-date estimates directly gives $",
     pfmt(wp("main_minus_paired")),"$. A large $p$-value does not show that the estimates are equal.") else
     "The bootstrap covariance matrix lacks full rank for at least one joint test, so no joint test is reported."
  row <- function(key) paste0(pf_labels[[key]]," & ",est(key,"main")," & ",est(key,"aligned"),
     " & ",est(key)," & ",ci(key)," & ",est(key,d)," & ",ci(key,d)," \\\\")
  rows <- vapply(ys,row,character(1),USE.NAMES=FALSE)
  put(c(summary,conc,joint,
    "\\newcommand{\\PairedStateTable}{%",
    "\\paragraph{Overall participation and the four groups}",
    paste0(stamp,"Table~\\ref{tab:pf_four} applies the two-date comparison to the four groups of Table~\\ref{tab:states}, ",
      "to overall participation and to the paid-time and own-time totals. ",
      "Every row uses the same workers, calendar dates, cells and weights. ",
      "In each of ",draws," joint bootstrap draws we refit the models, rebuild the eligible pairs, cells and weights, ",
      "and form each difference. The row for paid-time training repeats the estimates above; ",
      "its intervals come from these draws and can differ slightly. ",test),
    "\\begin{table}[!htbp]\\centering\\footnotesize\\singlespacing",
    paste0("\\caption{",stamp,"Paid Time Only, Own Time Only, Both or Neither: Workers Employed at Both Dates}\\label{tab:pf_four}"),
    "\\setlength{\\tabcolsep}{2.6pt}",
    "\\begin{tabular}{@{}lrrrcrc@{}}\\toprule",
    " & & & \\multicolumn{2}{c}{Two dates} & \\multicolumn{2}{c}{Reweighted minus two dates} \\\\",
    "\\cmidrule(lr){4-5}\\cmidrule(lr){6-7}",
    "Outcome & Main & Reweighted & Estimate & 95\\% interval & Estimate & 95\\% interval \\\\",
    "\\midrule",rows[1:4],"\\midrule",rows[5:7],"\\bottomrule\\end{tabular}\\par\\smallskip",
    "\\begin{minipage}{0.98\\linewidth}\\footnotesize",
    paste0("\\textit{Notes.} HILDA Waves 12--24. Mother--father differences in changes over $k\\geq0$, in percentage points. ",
      "Main: the Sun--Abraham averages in Tables~\\ref{tab:states} and~\\ref{tab:training_main}. ",
      "Reweighted: the main coefficients averaged over the cohorts and years of the two-date comparison, with its weights. ",
      "Two dates: parents and same-sex controls with no observed birth, employed in the wave before the birth and at the comparison date; ",
      "interruptions between the two dates are allowed. ",
      "The last two columns compare the reweighted and two-date estimates on these common weights. ",
      "The difference between Main and the two-date estimate also reflects the change in weights; ",
      "it equals Main minus Reweighted plus the difference reported here. ",
      "Intervals are bootstrap percentiles from ",draws," draws that resample whole person histories within sex and parent status ",
      "and form each difference within the draw. ",
      "The first four rows sum to zero. Neither includes workers who train only elsewhere. ",
      "Paid or own time is the complement of Neither, and its change equals the change in paid-time training ",
      "plus the change in own time only."),
    "\\end{minipage}\\end{table}}"),"paired_four.tex")

  tests <- result$multiplicity
  # The style of tab:multiple_testing: unsigned positives, text minus, SE in parentheses.
  tnum <- function(v) { r <- round(v,2); s <- sprintf("%.2f",abs(r)); ifelse(r<0,paste0("$-$",s),s) }
  pval <- function(p) ifelse(!is.finite(p),"---",ifelse(p<.001,"$<$0.001",sprintf("%.3f",p)))
  block <- function(fam,title) {
    m <- tests[tests$family==fam,]
    stopifnot(nrow(m)>0L,all(is.finite(m$p_rw)))
    c(paste0("\\multicolumn{6}{@{}l}{\\textit{",title,"}} \\\\"),
      paste0("\\quad ",pf_labels[m$outcome]," & ",tnum(100*m$estimate)," & (",
             sprintf("%.2f",100*m$se_normal),") & ",pval(m$p_raw)," & ",pval(m$p_holm),
             " & ",pval(m$p_rw)," \\\\"))
  }
  put(c(paste0(stamp,"Table~\\ref{tab:pf_multiplicity} adjusts the main estimates, the two-date estimates ",
      "and their differences on common weights, each as a separate family, with the step-down methods of ",
      "\\citet{Holm1979} and \\citet{RomanoWolf2005}. Panel~A adds Neither to the six outcomes of ",
      "Table~\\ref{tab:multiple_testing}, and its Romano--Wolf values use this run's draws, ",
      "so its adjusted $p$-values can differ from that table's."),
    "\\begin{table}[!htbp]",
    "\\centering",
    "\\small",
    paste0("\\caption{",stamp,"Adjusted $p$-Values: Main and Two-Date Estimates}"),
    "\\label{tab:pf_multiplicity}",
    "\\begin{tabular*}{\\textwidth}{@{\\extracolsep{\\fill}}lrrrrr@{}}",
    "\\toprule",
    " & Estimate & (SE) & \\multicolumn{3}{c}{$p$-value} \\\\",
    "\\cmidrule(l){4-6}",
    " & (points) & & Unadjusted & Holm & Romano--Wolf \\\\",
    "\\midrule",
    block("main7","A. Main estimates"),
    "\\addlinespace",
    block("paired4","B. Workers employed at both dates"),
    "\\addlinespace",
    block("aligned_difference4","C. Reweighted main minus two dates"),
    "\\bottomrule",
    "\\end{tabular*}",
    "\\begin{minipage}{0.95\\textwidth}\\footnotesize\\vspace{4pt}",
    paste0("\\textit{Notes}: Mothers minus fathers, HILDA Waves 12--24. Each panel is a separate family. ",
      "Panel~A uses person-clustered standard errors for the unadjusted and Holm $p$-values; ",
      "Panels~B and~C use bootstrap standard errors. ",
      "Panel~C compares the reweighted main and two-date estimates on common weights, as in Table~\\ref{tab:pf_four}. ",
      "Romano--Wolf is a step-down adjustment on the maximum absolute studentized statistic across ",draws,
      " bootstrap samples that resample whole histories of persons within sex and parent status and re-estimate every outcome. ",
      "Each resampled estimate is centred on its sample value and divided by its bootstrap standard deviation. ",
      "The test for Neither also applies to Paid or own time, its complement."),
    "\\end{minipage}",
    "\\end{table}"),"paired_multiplicity.tex")
}

# Inputs of pf_fragments() rebuilt from the CSV files of a completed final run.
pf_read_final <- function(dir) {
  rd <- function(name) {
    f <- file.path(dir,paste0(name,".csv"))
    if (!file.exists(f)) stop("Missing ",f)
    utils::read.csv(f,stringsAsFactors=FALSE)
  }
  parts <- c(benchmarks="benchmark_checks",pooled="pooled",comparison_pp="comparison_pp",
             joint_outcomes="joint_outcomes",joint_comparisons="joint_comparisons",
             multiplicity="multiplicity")
  result <- lapply(parts,rd)
  src <- unique(unlist(lapply(result[-1],function(z) z$source)))
  if (!identical(src,"hilda")) stop("These files are not from a HILDA run: ",paste(src,collapse=", "))
  lapply(result,function(z) z[,setdiff(names(z),"source"),drop=FALSE])
}

run_paired_four <- function(ev,out,mode,B=1999L,seed=20261218L,
                            helpers="sa_common_weights.R",transitions=FALSE,
                            threads=1L,make_tex=TRUE,resume=FALSE,
                            checkpoint_every=if(B>=999L && requireNamespace("digest",quietly=TRUE)) 50L else 0L) {
  stopifnot(length(mode)==1L,mode %in% c("hilda","synthetic"),length(out)==1L,
    is.character(out),nzchar(out),length(B)==1L,is.finite(B),B==as.integer(B),B>=2L,
    length(seed)==1L,is.finite(seed),length(threads)==1L,threads>=1L,
    is.logical(transitions),length(transitions)==1L,is.logical(make_tex),length(make_tex)==1L)
  if (!requireNamespace("fixest",quietly=TRUE) || !requireNamespace("dplyr",quietly=TRUE))
    stop("Need the replication environment with fixest and dplyr.")
  if(!file.exists(helpers)) stop("Specify the supplied sa_common_weights.R.")
  stopifnot(is.logical(resume),length(resume)==1L,!is.na(resume),
    length(checkpoint_every)==1L,checkpoint_every>=0,checkpoint_every==as.integer(checkpoint_every))
  cache <- file.path(out,"checkpoints")
  if(checkpoint_every>0 && !requireNamespace("digest",quietly=TRUE))
    stop("Checkpointing requires the optional digest package.")
  if(resume && (!dir.exists(cache) || checkpoint_every==0L ||
                any(file.exists(file.path(out,c("paired_four.tex","paired_multiplicity.tex"))))))
    stop("Resume only an unfinished run with checkpoints; otherwise choose a fresh directory.")
  if(!resume && dir.exists(out) && length(list.files(out,all.files=TRUE,no..=TRUE)))
    stop("Non-empty output directory. Choose a fresh run name.")
  h <- new.env(parent=environment(pf_fit))
  sys.source(helpers,envir=h)
  old_threads <- fixest::getFixest_nthreads()
  on.exit(fixest::setFixest_nthreads(old_threads),add=TRUE)
  fixest::setFixest_nthreads(threads)
  if(mode=="hilda" && isTRUE(attr(ev,"synthetic"))) stop("Synthetic input in HILDA mode.")
  d <- pf_frame(ev)
  base <- pf_path(d,h,transitions=transitions)
  joint <- pf_joint(d,h)
  checks <- if(mode=="hilda") rbind(pf_benchmarks(d,base),pf_extra_checks(base,joint)) else NULL
  if(!dir.exists(out) && !dir.create(out,recursive=TRUE)) stop("Cannot create output directory.")
  checkpoint <- function(j) file.path(cache,sprintf("draws_%06d.rds",j))
  if(checkpoint_every>0L) {
    # Compute the run signature in memory. No input records enter a checkpoint.
    run_key <- digest::digest(list(d,mode,B,seed,threads,checkpoint_every,RNGkind(),
      R.version.string,as.character(packageVersion("fixest")),as.character(packageVersion("dplyr")),
      unname(tools::md5sum(helpers)),base$est,
      lapply(list(pf_frame,pf_fit,pf_path,pf_sampler,pf_pairs,pf_main,pf_infer,pf_expand),body)),
      algo="sha256")
    if(!resume && !dir.create(cache)) stop("Could not create checkpoint directory.")
    if(resume) {
      if(!file.exists(checkpoint(1L))) stop("No complete checkpoint to resume.")
      if(!identical(readRDS(checkpoint(1L))$key,run_key))
        stop("Checkpoint mismatch: check roster, model, versions and run settings.")
    }
  }
  if(!is.null(checks)) {
    utils::write.csv(checks,file.path(out,"benchmark_checks.csv"),row.names=FALSE)
    if(!isTRUE(all(checks$pass))) stop("Benchmarks differ. Review benchmark_checks.csv. No table or bootstrap produced.")
  }
  banner <- if(mode=="hilda") "INTERNAL HILDA ANALYSIS - disclosure review needed" else
    "SYNTHETIC EXERCISE - NO HILDA ESTIMATES"
  logpath <- file.path(out,"run.txt")
  writeLines(c(banner,"Status: started",paste("Requested draws:",B),paste("Seed:",seed),
    paste("Threads:",threads),R.version.string,paste("fixest",packageVersion("fixest")),
    paste("dplyr",packageVersion("dplyr")),paste("Helper MD5",unname(tools::md5sum(helpers))),
    "Estimates, SEs and intervals use probabilities except comparison_pp.csv and displayed_holm.csv (points)."),logpath)
  had_seed <- exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
  if(had_seed) prior_seed <- get(".Random.seed",envir=.GlobalEnv)
  on.exit(if(had_seed) assign(".Random.seed",prior_seed,envir=.GlobalEnv) else
    if(exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)) rm(".Random.seed",envir=.GlobalEnv),add=TRUE)
  set.seed(seed)
  sampler <- pf_sampler(d)
  sims <- array(NA_real_,c(dim(base$est),B),dimnames=c(dimnames(base$est),list(NULL)))
  # Retain every draw for pooled statistics. Never discard a failed fit.
  support <- data.frame(draw=seq_len(B),main_cells=NA_integer_,paired_cells=NA_integer_,
    paired_cohorts=NA_integer_,mass_covered=NA_real_)
  chunk <- if(checkpoint_every>0L) as.integer(checkpoint_every) else as.integer(B)
  for(first in seq.int(1L,B,by=chunk)) {
    ids <- first:min(B,first+chunk-1L)
    file <- checkpoint(first)
    if(resume && file.exists(file)) {
      cp <- readRDS(file)
      if(!identical(cp$key,run_key) || !identical(cp$ids,ids)) stop("Incompatible checkpoint.")
      sims[,,,ids] <- cp$est
      support[ids,] <- cp$support
      assign(".Random.seed",cp$next_seed,envir=.GlobalEnv)
      message("Verified draws ",first," to ",max(ids))
      next
    }
    for(j in ids) {
    fit_j <- tryCatch(pf_path(sampler(),h,boot=TRUE),error=function(e) {
      cat("Stopped on draw ",j,". No final intervals.\n",file=logpath,append=TRUE)
      stop("Draw ",j," failed: ",conditionMessage(e),call.=FALSE)
    })
    support[j,-1] <- fit_j$coverage[1,names(support)[-1]]
    a <- fit_j$est
    sims[,,,j] <- a[match(dimnames(base$est)[[1]],dimnames(a)[[1]]),,,drop=FALSE]
    if(j%%50L==0L) message("Completed ",j," / ",B," joint draws.")
  }
    if(checkpoint_every>0L) {
      # An interrupted write leaves the last completed block intact.
      staging <- tempfile("writing-",tmpdir=cache)
      saveRDS(list(key=run_key,ids=ids,est=sims[,,,ids,drop=FALSE],
                   support=support[ids,,drop=FALSE],next_seed=get(".Random.seed",envir=.GlobalEnv)),
              staging,compress=FALSE)
      if(!file.rename(staging,file)) stop("Failed to finalise checkpoint.")
    }
  }
  stopifnot(all(is.finite(sims[1,,,])))
  results <- pf_infer(base,sims)
  results$coverage <- base$coverage
  results$joint_outcomes <- joint
  results$comparison_pp <- pf_comparison(results$pooled)
  results$paired_covariance <- data.frame(outcome=pf_states,
    stats::cov(t(sims[1,pf_states,"paired",])),row.names=NULL)
  results$draw_support <- support
  results$transitions <- base$flows
  if(mode=="hilda") results$displayed_holm <- pf_displayed_holm()
  for(nm in names(results)) {
    x <- results[[nm]]
    x$source <- mode
    utils::write.csv(x,file.path(out,paste0(nm,".csv")),row.names=FALSE,na="")
  }
  results$benchmarks <- checks
  can_tex <- mode=="hilda" && B>=999L && all(checks$pass) &&
             all(is.finite(results$multiplicity$p_rw[results$multiplicity$family=="main7"]))
  can_tex <- isTRUE(can_tex && all(is.finite(results$multiplicity$p_rw[
     results$multiplicity$family %in% c("paired4","aligned_difference4")])))
  if(make_tex && can_tex) pf_fragments(results,out,B)
  if(make_tex && !can_tex && mode=="hilda") message("No typeset tables for a pilot or incomplete inference.")
  cat("Completed draws:",B,"\nStatus: complete\nTable fragments:",make_tex && can_tex,
      "\n",file=logpath,append=TRUE)
  if(mode=="hilda" && B<999L) message("Pilot run. Increase B for final inference.")
  invisible(results)
}
