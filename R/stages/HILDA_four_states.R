# Companion for Motherhood_training_v10. Source from the replication package's R/ folder.
# The functions below read the event roster in memory and return aggregate estimates.
# For the paper's estimator source sa_common_weights.R before calling estimate_v10().
# The function never alters the project registry, the panel, or manuscript inputs.

estimate_v10 <- function(ev, out, mode, tol = 1e-7) {
  stopifnot(mode %in% c("synthetic", "real"), length(mode) == 1L,
            is.data.frame(ev), length(out) == 1L, nzchar(out))
  if (!exists("sa_cells", mode = "function") || !exists("sa_common_gap", mode = "function"))
    stop("Source the authors' sa_common_weights.R in the current session.")
  if (!requireNamespace("fixest", quietly = TRUE)) stop("Install fixest before running.")
  if (dir.exists(out) && length(list.files(out, all.files = TRUE, no.. = TRUE)))
    stop("Choose a new output folder for each run.")
  needed <- c("person_id","wave","female","treated","k","post","employed",
              "jttpewt_any","jttpeot_any","training_module_asked","hours_worked_clean")
  missing <- setdiff(needed, names(ev))
  if (length(missing)) stop("Rebuild the event roster with ", paste(missing, collapse = ", "))
  d <- as.data.frame(ev)[,needed]
  if (anyNA(d$person_id) || anyDuplicated(d[c("person_id","wave")]))
    stop("Missing identifier or repeated person-wave.")
  binary <- c("female","treated","post","employed","jttpewt_any","jttpeot_any","training_module_asked")
  for (j in binary) {
    if (is.logical(d[[j]])) d[[j]] <- as.integer(d[[j]])
    if (is.factor(d[[j]])) d[[j]] <- as.character(d[[j]])
    if (!all(is.na(d[[j]]) | d[[j]] %in% 0:1)) stop(j, " must be a cleaned indicator.")
    d[[j]] <- as.numeric(d[[j]])
  }
  stopifnot(!anyNA(d[c("wave","female","treated","post","training_module_asked")]),
            all(d$wave %in% 12:24), !anyNA(d$k[d$treated == 1]),
            all(d$post == as.integer(d$treated == 1 & d$k >= 0)))
  d$cohort <- ifelse(d$treated == 1, d$wave - d$k, 10000L)
  if (anyDuplicated(unique(d[c("person_id","cohort","female")])$person_id))
    stop("Sex or cohort varies within person. Reconcile the roster before fitting.")
  d$paid <- d$jttpewt_any
  d$own <- d$jttpeot_any
  d$asked <- d$training_module_asked
  d$recorded <- ifelse(d$asked == 0, 0, d$paid)
  d$post_f <- d$post*d$female
  eligible <- d$employed %in% 1
  a <- d[eligible & complete.cases(d[c("paid","own")]), ]
  if (any(a$asked == 0 & (a$paid != 0 | a$own != 0)))
    stop("Positive training in a skipped module. Audit coding before estimating.")
  a$both <- a$paid*a$own
  a$paid_only <- a$paid-a$both
  a$own_only <- a$own-a$both
  a$neither <- 1-a$paid_only-a$own_only-a$both
  a$contrast <- a$paid-a$own
  states <- c("paid_only","own_only","both","neither")
  outcomes <- c(states,"paid","own","contrast")
  stopifnot(all(rowSums(a[states]) == 1), all(a$contrast == a$paid_only-a$own_only))
  pre <- a$female == 1 & a$treated == 1 & a$k %in% -3:-1
  if (!any(pre)) stop("No pre-birth observations for future mothers.")
  # Retain singletons for the static decomposition, matching employer_profile_checks.R.
  static <- function(y, remove = "none") {
    form <- as.formula(paste(y,"~ post + post_f | person_id + wave^female"))
    fixest::feols(form, data = a, cluster = ~person_id, fixef.rm = remove, notes = FALSE)
  }
  pooled <- do.call(rbind,lapply(outcomes, function(y) {
    f <- static(y)
    data.frame(outcome=y, n=nobs(f), pre=mean(a[[y]][pre]), estimate=unname(coef(f)["post_f"]),
               se=unname(fixest::se(f)["post_f"]))
  }))
  # Estimate covariance-sensitive contrasts as outcomes, never by adding marginal SEs.
  audit <- function(x, context) {
    error <- max(abs(c(sum(x[states]), x["paid_only"]+x["both"]-x["paid"],
                       x["own_only"]+x["both"]-x["own"],
                       x["paid_only"]-x["own_only"]-x["contrast"],
                       x["paid"]-x["own"]-x["contrast"])))
    if (!is.finite(error) || error>tol) stop("Identity failure in ",context)
    error
  }
  static_error <- audit(setNames(pooled$estimate,outcomes),"static fits")
  # sa_cells() checks the fixest cohort weights against its own aggregation.
  # data.save prevents model.matrix() from re-evaluating a local data expression.
  fit <- function(dat,y) {
    arm <- function(sex) {
      sub <- dat[dat$female == sex & !is.na(dat[[y]]), , drop=FALSE]
      form <- as.formula(paste(y,"~ sunab(cohort, wave) | person_id + wave"))
      model <- fixest::feols(form, data = sub, cluster = ~person_id, data.save = TRUE, notes = FALSE)
      list(cells=sa_cells(model), n=nobs(model),
           kept=which(dat$female == sex & !is.na(dat[[y]]))[fixest::obs(model)])
    }
    w <- arm(1); m <- arm(0)
    g <- sa_common_gap(w$cells,m$cells,scheme="pooled")
    if (is.null(g) || !is.finite(g$post[["est"]]) || !is.finite(g$post[["se"]]))
      stop("No post-birth support for ",y)
    list(g=g, n=w$n+m$n, rows=sort(c(w$kept,m$kept)), w=w$cells, m=m$cells)
  }
  fitted <- setNames(lapply(outcomes,function(y) fit(a,y)),outcomes)
  ref <- fitted$paid
  for (obj in fitted) {
    if (!identical(obj$rows,ref$rows) || !identical(obj$g$k,ref$g$k) ||
        !isTRUE(all.equal(obj$g$weights,ref$g$weights, tolerance=tol)))
      stop("Different estimation rows, event times or weights across outcomes.")
  }
  average <- function(fits) do.call(rbind,lapply(names(fits),function(y) {
    f <- fits[[y]]
    data.frame(outcome=y,n=f$n,estimate=unname(f$g$post["est"]),se=unname(f$g$post["se"]))
  }))
  path <- function(fits) do.call(rbind,lapply(names(fits),function(y) {
    g <- fits[[y]]$g
    data.frame(outcome=y,k=g$k,estimate=g$g,se=sqrt(pmax(diag(g$V),0)))
  }))
  post <- average(fitted)
  post_error <- audit(setNames(post$estimate,outcomes),"post average")
  paths <- path(fitted)
  weights <- ref$g$weights
  support <- do.call(rbind,lapply(split(weights,weights$k),function(z) {
    data.frame(k=z$k[1],cohorts=nrow(z),women=sum(z$n_w),men=sum(z$n_m),
               pooled_post_weight=sum(z$w_post))
  }))
  support <- support[order(support$k),]
  path_error <- max(vapply(split(paths,paths$k),function(z)
    audit(setNames(z$estimate,z$outcome),"event time"),numeric(1)))
  ci <- function(z) {
    z$lo <- z$estimate-qnorm(.975)*z$se
    z$hi <- z$estimate+qnorm(.975)*z$se
    z
  }
  # Compare the actual rows removed with the singleton indicator rather than just counts.
  without <- static("paid","singleton")
  static_drop <- setdiff(seq_len(nrow(a)),fixest::obs(without))
  dynamic_drop <- setdiff(seq_len(nrow(a)),ref$rows)
  singles <- which(!duplicated(a$person_id) & !duplicated(a$person_id,fromLast=TRUE))
  flow <- data.frame(roster=nrow(d),people=length(unique(d$person_id)),
    parents=length(unique(d$person_id[d$treated==1])),employed=sum(eligible),
    missing_employment=sum(is.na(d$employed)),paired=nrow(a),skipped=sum(a$asked==0),
    singletons=length(singles), static_retained_n=pooled$n[1],static_trimmed_n=nobs(without),
    static_drops_only_singletons=setequal(static_drop,singles),event_n=ref$n,
    event_drops_only_singletons=setequal(dynamic_drop,singles),
    drop_agreement=setequal(static_drop,dynamic_drop))
  # Simultaneous pre-birth test and recovery using the full covariance of the path.
  comparisons <- do.call(rbind,lapply(outcomes,function(y) {
    g <- fitted[[y]]$g
    leads <- match(-8:-2,g$k)
    p <- diff <- se <- NA_real_
    if (!anyNA(leads)) {
      V <- g$V[leads,leads,drop=FALSE]
      z <- g$g[leads]
      if (all(is.finite(V)) && min(eigen(V,symmetric=TRUE,only.values=TRUE)$values)>1e-12)
        p <- pchisq(drop(crossprod(z,solve(V,z))),length(z),lower.tail=FALSE)
    }
    if (all(2:8 %in% g$k)) {
      v <- as.numeric(g$k %in% 5:8)/4-as.numeric(g$k %in% 2:4)/3
      diff <- sum(v*g$g)
      se <- sqrt(max(0,drop(crossprod(v,g$V%*%v))))
    }
    data.frame(outcome=y,lead_p=p,recovery=diff,recovery_se=se)
  }))
  # Alternative reference, as a linear transformation of the pooled path.
  rebase <- function(g) {
    j <- match(-3,g$k)
    if (is.na(j)) stop("Reference k=-3 missing.")
    A <- rbind(diag(length(g$k)),rep(0,length(g$k)))
    A[,j] <- A[,j]-1
    data.frame(k=c(g$k,-1), estimate=drop(A%*%g$g),se=sqrt(pmax(diag(A%*%g$V%*%t(A)),0)))
  }
  # Fixed composition among cohorts represented in both sexes in every year 2 to 8.
  # Set weights once from total pooled counts across the seven years.
  fixed <- function(obj,y) {
    h <- obj$g$weights
    h <- h[h$k %in% 2:8,,drop=FALSE]
    keep <- names(which(table(h$g)==7))
    h <- h[h$g %in% keep,,drop=FALSE]
    if (!nrow(h)) return(data.frame(outcome=y,cohorts=0,k=NA,estimate=NA_real_,se=NA_real_,recovery=NA_real_,recovery_se=NA_real_))
    mass <- tapply(h$n_w+h$n_m,as.character(h$g),sum)
    mass <- mass/sum(mass)
    aggregate_arm <- function(arm) {
      cc <- arm$cells
      W <- matrix(0,7,nrow(cc))
      j <- which(cc$g %in% keep & cc$k %in% 2:8)
      W[cbind(cc$k[j]-1, j)] <- mass[as.character(cc$g[j])]
      stopifnot(all(abs(rowSums(W)-1)<tol))
      list(b=drop(W%*%cc$est),V=W%*%arm$V[cc$term,cc$term,drop=FALSE]%*%t(W))
    }
    w <- aggregate_arm(obj$w); m <- aggregate_arm(obj$m)
    v <- c(rep(-1/3,3),rep(1/4,4))
    data.frame(outcome=y,cohorts=length(keep),k=2:8,estimate=w$b-m$b,
               se=sqrt(pmax(diag(w$V+m$V),0)), recovery=sum(v*(w$b-m$b)),
               recovery_se=sqrt(max(0,drop(crossprod(v,(w$V+m$V)%*%v)))))
  }
  stable <- do.call(rbind,lapply(outcomes,function(y) fixed(fitted[[y]],y)))
  if (all(stable$cohorts>0)) for (z in split(stable,stable$k))
    audit(setNames(z$estimate,z$outcome),"constant cohort weights")

  # Identical coding outside and inside employment for the routing comparison.
  checks <- list(employment=fit(d,"employed"), module_coverage=fit(d,"asked"),
                 recorded_paid=fit(d,"recorded"), paid_asked_employed=fit(a[a$asked==1,],"paid"),
                 paid_without_wave20=fit(a[a$wave!=20,],"paid"),
                 contrast_without_wave20=fit(a[a$wave!=20,],"contrast"))
  # Five-band support, balance and effective sample size. Cap follows 07_channels.R.
  hours <- a[is.finite(a$hours_worked_clean) & a$hours_worked_clean>0 & a$treated==1,]
  hours$band <- cut(hours$hours_worked_clean, c(0,15,24,34,44,Inf),labels=c("1-15","16-24","25-34","35-44","45+"))
  hours$group <- pmin(8,hours$k)
  htab <- do.call(rbind,lapply(0:1,function(sx) {
    sub <- hours[hours$female==sx,]
    pre <- table(sub$band[sub$k %in% -3:-1])
    if (!sum(pre)) stop("Missing pre-birth hours support.")
    target <- as.numeric(pre)/sum(pre)
    do.call(rbind,lapply(sort(unique(sub$group[sub$group>=0])),function(yr) {
      count <- as.numeric(table(sub$band[sub$group==yr]))
      observed <- count/sum(count)
      w <- ifelse(count>0,pmin(10,target/observed),0)
      weighted <- count*w
      if (sum(weighted)==0) stop("No common hours support.")
      data.frame(female=sx,k_topcoded_8=yr,band=levels(hours$band),n=count,
        target=target,observed=observed,achieved=weighted/sum(weighted),
        unsupported=target>0 & count==0,weight=ifelse(count>0,w,NA_real_),
        group_ess=sum(weighted)^2/sum(count*w^2))
    }))
  }))
  if (!nrow(htab)) stop("No post-birth hours.")
  estimates <- list(sample=flow,static=ci(pooled),averages=ci(post),paths=ci(paths),
    tests=comparisons, support=support,
    earlier_reference=ci(do.call(rbind,lapply(outcomes,function(y)
      data.frame(outcome=y,rebase(fitted[[y]]$g))))), fixed_cohorts=ci(stable),
    selection_and_sensitivity=ci(average(checks)),sensitivity_paths=ci(path(checks)),
    hours_support=htab,identity_errors=data.frame(static=static_error,average=post_error,path=path_error))
  if (mode=="real") {
    if (flow$roster != 68361 || flow$employed != 57271 || flow$people != 10902 ||
        flow$parents != 2708 || flow$skipped != 8 || flow$event_n != 55121)
      warning("Roster or fitted sample differs from v10. Reconcile before use.")
    if (abs(ref$g$post["est"]+.0976)>.000051 ||
        abs(fitted$contrast$g$post["est"]+.0931)>.000051 ||
        max(abs(pooled$estimate[1:3]-c(-.0941,-.0028,-.0160)))>.000051)
      warning("One or more estimates differ from rounded v10 values. Review sample and specification.")
  }
  if (!dir.exists(out) && !dir.create(out, recursive=TRUE)) stop("Cannot create output directory.")
  for (name in names(estimates)) {
    tab <- data.frame(mode=mode,estimates[[name]])
    write.csv(tab,file.path(out,paste0(name,".csv")),row.names=FALSE)
  }
  writeLines(c(paste("Mode supplied by analyst:",mode),paste("fixest",packageVersion("fixest")),
    paste("dplyr",packageVersion("dplyr")),R.version.string,
    "Effects and standard errors in probability units. No microdata exported.",
    "Review all diagnostics and disclosure requirements before sharing estimates."),
    file.path(out,"run.txt"))
  # The plot shows unbinned, pointwise estimates on a common scale. The fitted model
  # omits year -1. Insert a reference marker for display only, with no confidence band.
  pp <- subset(estimates$paths, outcome %in% states & k %in% -8:8)
  limits <- range(100*c(0,pp$lo,pp$hi),finite=TRUE)
  limits <- limits+c(-.05,.05)*max(diff(limits),1)
  grDevices::pdf(file.path(out,"four_state_paths.pdf"), height=7.3,width=10,useDingbats=FALSE)
  tryCatch({
    par(mfrow=c(2,2),mar=c(3.6,4.6,2.2,1),oma=c(2,0,3.3,0),las=1,mgp=c(2.4,.65,0),
        family="Helvetica",col.axis="#43566A",col.main="#16334C",col.lab="#233A51")
    for (i in seq_along(states)) {
      z <- pp[pp$outcome==states[i], ]
      plot(0,0,type="n",xlim=c(-8,8),ylim=limits,bty="n",xaxt="n",
           xlab="Years from first birth",ylab="Percentage points",
           main=c("Paid time only","Own time only","Both schedules","Neither schedule")[i])
      axis(1,at=seq(-8,8,2))
      abline(h=0,col="#A0B1BF"); abline(v=-.5,lty=3,col="#8195A3")
      segments(z$k,100*z$lo,z$k,100*z$hi,col="#578F9E",lwd=1.6)
      points(z$k,100*z$estimate,col="#006560",pch=16,cex=.95)
      points(-1,0,pch=1,col="#334B60",cex=.98)
    }
    mtext(if (mode=="synthetic") "Synthetic demonstration only | No HILDA estimates" else
          "Workplace training around first birth | Mothers minus fathers",outer=TRUE,side=3,
          line=1.1,font=2,cex=1.12,col="#17364F")
    mtext("Employed sample. Vertical bars give pointwise 95% intervals. The open circle marks the reference year.",
          outer=TRUE,side=1,line=.55,cex=.84,col="#43566A")
  }, finally=grDevices::dev.off())
  invisible(estimates)
}

# Exercise the estimator on invented observations. No data files are read.
demo_v10 <- function(out) {
  set.seed(18427)
  x <- expand.grid(person_id=1:1400,wave=12:24)
  x$female <- x$person_id %% 2
  cohort <- sample(c(13:24,rep(10000,10)),1400,replace=TRUE)[x$person_id]
  x$treated <- as.integer(cohort<10000)
  x$k <- ifelse(x$treated==1,x$wave-cohort,NA_integer_)
  x$post <- as.integer(x$treated==1 & x$k>=0)
  rn <- function(p) rbinom(nrow(x),1,p)
  x$employed <- rn(.89-.15*x$post*x$female)
  x$training_module_asked <- rn(ifelse(x$employed==1,.99,.58))
  x$jttpewt_any <- x$training_module_asked*rn(.31-.08*x$post*x$female)
  x$jttpeot_any <- x$training_module_asked*rn(.18+.1*x$jttpewt_any)
  x$hours_worked_clean <- ifelse(x$employed==1,sample(5:55,nrow(x),replace=TRUE),NA)
  x <- x[x$person_id>12 | x$wave==12,]
  ans <- estimate_v10(x,out,"synthetic")
  stopifnot(max(unlist(ans$identity_errors))<1e-7,all(ans$fixed_cohorts$cohorts>0),
            all(is.finite(ans$tests$lead_p)),all(ans$static$n==ans$sample$paired))
  message("Synthetic test passed. These are not HILDA estimates.")
  invisible(ans)
}

