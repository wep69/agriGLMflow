# Prospective complementary calibration. No change to the frozen scenarios.
# Results retain missing replicates in the denominator; no automatic release.
.release_mc_11b <- function(x, direction, tolerance, full, binary = TRUE) {
  n <- length(x); missing <- sum(!is.finite(x)); ok <- x[is.finite(x)]
  stopifnot(n > 0L, all(ok >= 0 & ok <= 1))
  # Distribution-free one-sided Hoeffding bounds for binary or fractional FDP.
  # Allocate 0.025 to each endpoint; missing outcomes are bounded by 0 and 1.
  eps <- sqrt(log(40)/(2*n))
  if(binary) stopifnot(all(ok %in% c(0,1)))
  low <- if(binary) stats::binom.test(sum(ok), n)$conf.int[1L] else max(0,sum(ok)/n-eps)
  high <- if(binary) stats::binom.test(sum(ok)+missing,n)$conf.int[2L] else min(1,(sum(ok)+missing)/n+eps)
  fail_upper <- stats::binom.test(missing,n)$conf.int[2L]
  fail_lower <- stats::binom.test(missing,n)$conf.int[1L]
  decision <- if(!full) "preliminary" else if(fail_lower > .05 || (direction=="upper" && low > tolerance) || (direction=="lower" && high < tolerance)) "fail" else if(fail_upper <= .05 && ((direction=="upper" && high <= tolerance) || (direction=="lower" && low >= tolerance))) "pass" else "inconclusive"
  data.frame(requested=n,valid=n-missing,missing=missing,metric_min=sum(ok)/n,metric_max=(sum(ok)+missing)/n,mc_lower=low,mc_upper=high,failure_upper=fail_upper,tolerance=tolerance,direction=direction,decision=decision)
}

run_contrast_calibration_11b <- function(nsim=2000L, blocks=c(3L,4L,6L,10L,20L), families=c("poisson","binomial"), block_effects=c("fixed","random"), partial=c(FALSE,TRUE), seed=110201L) {
  stopifnot(nsim>=1L,nsim==floor(nsim),all(blocks>=3L),requireNamespace("emmeans",quietly=TRUE))
  grid <- expand.grid(family=families,blocks=blocks,block_effect=block_effects,partial=partial,stringsAsFactors=FALSE)
  cfg <- rbind(data.frame(method="pairwise",adjust=c("tukey","bonferroni","mvt")),expand.grid(method=c("planned","dunnett"),adjust=c("holm","BH","BY","bonferroni","mvt"),stringsAsFactors=FALSE))
  set.seed(seed); seeds <- sample.int(.Machine$integer.max,nrow(grid)*nsim,replace=FALSE)
  rows <- vector("list",length(seeds)*nrow(cfg)); j <- 0L; pos <- 0L
  for(i in seq_len(nrow(grid))) for(r in seq_len(nsim)) {
    j <- j+1L; set.seed(seeds[j]); g <- grid[i,]
    d <- expand.grid(trt=factor(LETTERS[1:3]),block=factor(seq_len(g$blocks)),rep=1:2)
    d$n <- 40L; eta <- stats::setNames(if(g$family=="poisson") log(c(6,6,if(g$partial) 10 else 6)) else qlogis(c(.3,.3,if(g$partial) .5 else .3)),LETTERS[1:3])
    b <- if(g$block_effect=="random") rnorm(g$blocks,sd=.5) else rep(0,g$blocks)
    lin <- eta[as.character(d$trt)]+b[d$block]
    d$y <- if(g$family=="poisson") rpois(nrow(d),exp(lin)) else rbinom(nrow(d),d$n,plogis(lin))
    fit <- tryCatch(suppressWarnings(agriGLMflow::agri_model(d,response="y",denominator=if(g$family=="binomial") "n" else NULL,design=agriGLMflow::agri_design(d,"rcbd",treatment="trt",block="block",block_effect=g$block_effect),family=g$family,engine=if(g$block_effect=="random") "glmmTMB" else "stats")),error=identity)
    for(k in seq_len(nrow(cfg))) {
      pos <- pos+1L; method <- as.character(cfg$method[k]); adjust <- as.character(cfg$adjust[k]); warns <- character()
      C <- list(B_A=c(A=-1,B=1,C=0),C_A=c(A=-1,B=0,C=1))
      truth <- switch(method,pairwise=c("A - B"=eta[["A"]]-eta[["B"]],"A - C"=eta[["A"]]-eta[["C"]],"B - C"=eta[["B"]]-eta[["C"]]),dunnett=c("B - A"=eta[["B"]]-eta[["A"]],"C - A"=eta[["C"]]-eta[["A"]]),planned=vapply(C,function(v)sum(v*eta[names(v)]),numeric(1)))
      ans <- if(inherits(fit,"error")) fit else tryCatch(withCallingHandlers({
        z <- agriGLMflow::agri_simultaneous_contrasts(fit,"trt",method=method,coefficients=if(method=="planned") C else NULL,control=if(method=="dunnett") "A" else NULL,adjust=adjust,scale="link",seed=seeds[j])$table
        stopifnot(nrow(z)==length(truth),!anyDuplicated(z$contrast),setequal(as.character(z$contrast),names(truth)),all(is.finite(z$p.value.adj)))
        t <- unname(truth[as.character(z$contrast)]); null <- abs(t)<1e-12; rejected <- z$p.value.adj<.05
        lo <- intersect(c("lower.CL","asymp.LCL"),names(z)); hi <- intersect(c("upper.CL","asymp.UCL"),names(z))
        joint <- if(adjust %in% c("tukey","bonferroni","mvt")) {stopifnot(length(lo)==1L,length(hi)==1L,all(z$interval_adjustment==adjust),all(is.finite(z[[lo]])),all(is.finite(z[[hi]]))); as.numeric(all(z[[lo]]<=t & z[[hi]]>=t))} else NA_real_
        c(fwer=as.numeric(any(rejected & null)),fdp=sum(rejected & null)/max(1,sum(rejected)),joint=joint)
      },warning=function(w){warns<<-c(warns,conditionMessage(w));invokeRestart("muffleWarning")}),error=identity)
      bad <- inherits(ans,"error"); v <- if(bad) c(fwer=NA_real_,fdp=NA_real_,joint=NA_real_) else ans
      rows[[pos]] <- data.frame(scenario=i,g,replicate=r,seed=seeds[j],method=method,adjust=adjust,fwer=v[["fwer"]],fdp=v[["fdp"]],joint=v[["joint"]],error=if(bad)conditionMessage(ans) else "",warnings=paste(unique(warns),collapse=" | "))
    }
  }
  ledger <- do.call(rbind,rows); groups <- split(ledger,interaction(ledger$scenario,ledger$method,ledger$adjust,drop=TRUE))
  summary <- do.call(rbind,lapply(groups,function(x){
    a <- x$adjust[1L]; metric <- if(a %in% c("BH","BY")) "fdp" else "fwer"
    z <- cbind(metric=metric,.release_mc_11b(x[[metric]],"upper",.075,nsim>=2000L,binary=metric=="fwer" || !x$partial[1L]))
    if(a %in% c("tukey","bonferroni","mvt")) z <- rbind(z,cbind(metric="joint",.release_mc_11b(x$joint,"lower",.925,nsim>=2000L)))
    cbind(x[rep(1L,nrow(z)),c("scenario","family","blocks","block_effect","partial","method","adjust")],z)
  }))
  list(grid=grid,configuration=cfg,ledger=ledger,summary=summary,seed=seed,nsim=nsim)
}

run_cluster_calibration_11b <- function(nsim=2000L,B=2000L,blocks=c(3L,4L,6L,10L,20L),families=c("poisson","binomial"),seed=110202L) {
  stopifnot(nsim>=1L,nsim==floor(nsim),B>=1L,B==floor(B),all(blocks>=3L),requireNamespace("glmmTMB",quietly=TRUE))
  grid <- expand.grid(family=families,blocks=blocks,stringsAsFactors=FALSE)
  set.seed(seed); seeds <- sample.int(.Machine$integer.max,3L*nrow(grid)*nsim,replace=FALSE)
  rows <- list(); j <- 0L; pos <- 0L
  for(i in seq_len(nrow(grid))) for(r in seq_len(nsim)) {
    j <- j+1L; s <- seeds[3L*j-2L]; set.seed(s); g <- grid[i,]
    d <- expand.grid(trt=factor(c("A","B")),block=factor(seq_len(g$blocks)),rep=1:2)
    d$n <- 40L; eta <- if(g$family=="poisson") log(c(6,9)) else qlogis(c(.3,.5)); truth <- eta[2L]-eta[1L]
    lin <- eta[d$trt]+rnorm(g$blocks,sd=.6)[d$block]
    d$y <- if(g$family=="poisson") rpois(nrow(d),exp(lin)) else rbinom(nrow(d),d$n,plogis(lin))
    fit <- tryCatch(suppressWarnings(agriGLMflow::agri_model(d,response="y",denominator=if(g$family=="binomial") "n" else NULL,design=agriGLMflow::agri_design(d,"rcbd",treatment="trt",block="block",block_effect="random"),family=g$family,engine="glmmTMB")),error=identity)
    # Link-scale coefficient trtB, not a population-integrated mean.
    for(type in c("parametric","cluster")) {
      boot_seed <- seeds[3L*j-(if(type=="parametric") 1L else 0L)]
      boot <- if(inherits(fit,"error")) fit else tryCatch(suppressWarnings(agriGLMflow::agri_bootstrap(fit,R=B,type=type,statistic="coef",seed=boot_seed)),error=identity)
      for(method in if(type=="cluster" && g$blocks>=10L) c("percentile","bca") else "percentile") {
        pos <- pos+1L
        ans <- if(inherits(boot,"error")) boot else tryCatch({z <- agriGLMflow::agri_bootstrap_intervals(boot,method=method); z <- z[z$estimand=="trtB",,drop=FALSE];stopifnot(nrow(z)==1L);z},error=identity)
        bad <- inherits(ans,"error"); lower <- if(bad) NA_real_ else ans$lower.CL; upper <- if(bad) NA_real_ else ans$upper.CL
        rows[[pos]] <- data.frame(scenario=i,g,replicate=r,seed=s,bootstrap_seed=boot_seed,type=type,method=method,truth=truth,lower=lower,upper=upper,covered=if(is.finite(lower)&&is.finite(upper)) as.numeric(lower<=truth && upper>=truth) else NA_real_,success_rate=if(bad) NA_real_ else ans$success_rate,reason=if(bad)conditionMessage(ans) else ans$reason)
      }
    }
  }
  ledger <- do.call(rbind,rows); summary <- do.call(rbind,lapply(split(ledger,interaction(ledger$scenario,ledger$type,ledger$method,drop=TRUE)),function(x)cbind(x[1L,c("scenario","family","blocks","type","method")],.release_mc_11b(x$covered,"lower",.925,nsim>=2000L && B>=1000L))))
  list(grid=grid,ledger=ledger,summary=summary,seed=seed,B=B)
}
