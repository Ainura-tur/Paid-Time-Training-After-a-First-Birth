# Invented data for method tests only.
set.seed(40217)
make_test <- function(n=640L) {
  id <- seq_len(n)
  # Each of four cohorts includes mothers and fathers. Other workers have no birth.
  cohort <- rep(c(14L,14L,16L,16L,18L,18L,20L,20L,rep(10000L,8)),length.out=n)
  d <- expand.grid(person_id=id,wave=12:24)
  d$female <- d$person_id %% 2
  g <- cohort[d$person_id]
  d$treated <- as.integer(g<10000)
  d$k <- ifelse(d$treated==1,d$wave-g,NA_real_)
  post <- d$treated==1 & d$k>=0
  draw <- function(p) rbinom(nrow(d),1,p)
  d$employed <- draw(.87-.19*d$female*post)
  # Include a post-only worker, a returner, and singletons.
  d$employed[d$person_id==1] <- as.integer(d$wave[d$person_id==1]>=14)
  d$employed[d$person_id==3] <- as.integer(!d$wave[d$person_id==3] %in% 16:18)
  d$employed[d$person_id %in% c(5,6)] <- as.integer(d$wave[d$person_id %in% c(5,6)]==21)
  d$training_module_asked <- draw(ifelse(d$employed==1,.98,.42))
  d$jttpewt_any <- d$training_module_asked*draw(.29-.09*d$female*post)
  d$jttpeot_any <- d$training_module_asked*draw(.12+.12*d$jttpewt_any)
  attr(d,"synthetic") <- TRUE
  d
}
