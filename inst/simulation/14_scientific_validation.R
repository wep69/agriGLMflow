# Prospective supplement to the frozen A-L battery. No automatic model selection.
validation_mc <- function(x, limit, direction = c("upper", "lower"), bounded_mean = FALSE, min_reps = 2000L) {
  direction <- match.arg(direction)
  stopifnot(is.numeric(x) || is.logical(x), length(x) > 0L,
            all(is.na(x) | (is.finite(x) & x >= 0 & x <= 1)),
            length(limit) == 1L, is.finite(limit), limit >= 0, limit <= 1)
  n <- length(x); ok <- !is.na(x); k <- sum(ok)
  if (!bounded_mean && any(!x[ok] %in% c(0, 1))) stop("Binary metric required.")
  # Unknown outcomes are bounded, not silently counted as successes.
  lo <- hi <- as.numeric(x); lo[!ok] <- 0; hi[!ok] <- 1
  if (bounded_mean) {
    radius <- sqrt(log(2/.05)/(2*n))
    lower <- max(0, mean(lo)-radius); upper <- min(1, mean(hi)+radius)
  } else {
    lower <- stats::binom.test(sum(lo), n)$conf.int[1L]
    upper <- stats::binom.test(sum(hi), n)$conf.int[2L]
  }
  pass <- if (direction == "upper") upper <= limit else lower >= limit
  fail <- if (direction == "upper") lower > limit else upper < limit
  data.frame(attempted=n, available=k, missing=n-k,
    conditional_rate=if(k) mean(x[ok]) else NA_real_,
    conditional_mcse=if(k>1L) stats::sd(as.numeric(x[ok]))/sqrt(k) else NA_real_,
    empirical_lower=mean(lo), empirical_upper=mean(hi), mc_lower=lower, mc_upper=upper,
    limit=limit, direction=direction, interval=if(bounded_mean) "Hoeffding" else "Clopper-Pearson",
    gate=if(n<min_reps) "smoke_only" else if(!k) "blocked" else if(pass) "pass" else if(fail) "fail" else "inconclusive")
}

validation_pairs <- function(tab, truth) {
  pairs <- utils::combn(names(truth), 2L)
  labels <- paste(pairs[1L,], pairs[2L,], sep=" - ")
  if (!all(c("contrast", "p.value") %in% names(tab)) || nrow(tab)!=length(labels) ||
      anyDuplicated(tab$contrast) || !setequal(as.character(tab$contrast), labels)) stop("Incomplete pairwise family.")
  tab <- tab[match(labels, tab$contrast), , drop=FALSE]
  if (any(!is.finite(tab$p.value) | tab$p.value<0 | tab$p.value>1)) stop("Invalid pairwise P values.")
  list(table=tab, labels=labels, truth=unname(truth[pairs[1L,]]-truth[pairs[2L,]]), pairs=pairs)
}

validation_fdp <- function(p, truth, alpha=.05) {
  stopifnot(length(p)==length(truth), length(p)>0, all(is.finite(p) & p>=0 & p<=1), all(is.finite(truth)))
  reject <- p<alpha; null <- abs(truth)<1e-12
  c(fdp=sum(reject & null)/max(1,sum(reject)), false_reject=as.numeric(any(reject & null)),
    power=if(any(!null)) mean(reject[!null]) else NA_real_)
}

validation_data <- function(sc) {
  d <- expand.grid(treatment=factor(paste0("T",1:4)), block=factor(seq_len(sc$blocks)))
  truth <- stats::setNames(c(0,sc$effect,0,0),levels(d$treatment))
  b <- stats::rnorm(sc$blocks,0,.5)
  eta <- truth[d$treatment]+b[d$block]
  if(sc$family=="binomial") {
    d$total <- 20L; d$y <- stats::rbinom(nrow(d),d$total,stats::plogis(-.5+eta))
  } else {
    mu <- exp(1.5+eta)
    d$y <- if(sc$fault=="overdispersion") stats::rnbinom(nrow(d),mu=mu,size=.5) else stats::rpois(nrow(d),mu)
    if(sc$fault=="zero_inflation") d$y[stats::runif(nrow(d))<.4] <- 0L
  }
  list(data=d,truth=truth)
}

validation_fit <- function(sc,d) {
  des <- agriGLMflow::agri_design(d,"rcbd",treatment="treatment",block="block",block_effect=sc$block_effect)
  lhs <- if(sc$family=="binomial") "cbind(y,total-y)" else "y"
  rhs <- if(sc$block_effect=="fixed") "treatment + block" else "treatment + (1|block)"
  agriGLMflow::agri_model(d,design=des,formula=stats::as.formula(paste(lhs,"~",rhs)),family=sc$family,
    engine=if(sc$block_effect=="fixed") "stats" else "glmmTMB")
}

validation_inference <- function(fit, truth) {
  out <- list(); errors <- character()
  get <- function(expr,key) tryCatch(expr,error=function(e){errors[key] <<- conditionMessage(e); NULL})
  raw <- get(validation_pairs(agriGLMflow::agri_contrasts(fit,~treatment,adjust="none",scale="link")$table,truth),"raw")
  if(!is.null(raw)) {
    for(a in c("none","holm","BH","BY")) {
      p <- stats::p.adjust(raw$table$p.value,method=a)
      out[[a]] <- validation_fdp(p,raw$truth)
    }
    # Pointwise 95% interval for prespecified T1 minus T2, not simultaneous coverage.
    t <- raw$table; l <- intersect(c("lower.CL","asymp.LCL"),names(t)); u <- intersect(c("upper.CL","asymp.UCL"),names(t))
    if(length(l)==1L && length(u)==1L && all(is.finite(c(t[[l]][1L],t[[u]][1L]))))
      out$coverage <- as.numeric(t[[l]][1L]<=raw$truth[1L] && t[[u]][1L]>=raw$truth[1L])
  }
  tuk <- get(validation_pairs(agriGLMflow::agri_contrasts(fit,~treatment,adjust="tukey",scale="link")$table,truth),"tukey")
  if(!is.null(tuk)) {
    out$tukey <- validation_fdp(tuk$table$p.value,tuk$truth)
    out$cld_mismatch <- get({
      letters <- agriGLMflow::agri_cld(fit,~treatment,adjust="tukey")
      if(nrow(letters)!=length(truth) || anyDuplicated(letters$treatment) || !setequal(as.character(letters$treatment),names(truth))) stop("Incomplete CLD.")
      groups <- stats::setNames(as.character(letters$.cld),as.character(letters$treatment))
      if(anyNA(groups) || any(!nzchar(groups))) stop("Missing CLD symbols.")
      shared <- vapply(seq_len(ncol(tuk$pairs)),function(i) {
        a <- strsplit(groups[[tuk$pairs[1L,i]]],"",fixed=TRUE)[[1L]]
        b <- strsplit(groups[[tuk$pairs[2L,i]]],"",fixed=TRUE)[[1L]]
        length(intersect(a,b))>0L
      },logical(1))
      as.numeric(any(shared != (tuk$table$p.value>=.05)))
    },"cld")
  }
  dun <- get({
    t <- agriGLMflow::agri_contrasts(fit,~treatment,method="dunnett",control="T1",adjust="dunnett",scale="link")$table
    labs <- paste(names(truth)[-1L],"- T1")
    if(nrow(t)!=length(labs) || anyDuplicated(t$contrast) || !setequal(as.character(t$contrast),labs)) stop("Incomplete control family.")
    validation_fdp(t$p.value[match(labs,t$contrast)],unname(truth[-1L]-truth[1L]))
  },"dunnett")
  out$dunnett <- dun
  list(metrics=out,errors=errors)
}

validation_dharma <- function(fit, seed, n, nsim) {
  result <- list(); errors <- character()
  for(mode in c("conditional","unconditional")) {
    result[[mode]] <- tryCatch({
      dg <- agriGLMflow::agri_diagnose(fit,simulate=TRUE,nsim=nsim,seed=seed,dharma_mode=mode)
      details <- dg$DHARMa_details; t <- details$tests
      if(!details$status %in% c("available","review") || !identical(details$mode,mode) ||
          length(dg$DHARMa$scaledResiduals)!=n || any(!is.finite(dg$DHARMa$scaledResiduals))) stop("DHARMa simulation or alignment length invalid.")
      p <- stats::setNames(t$p.value,t$test)
      keep <- c("uniformity","dispersion","zeros")
      if(!all(keep %in% names(p))) stop("Missing diagnostic tests.")
      p <- p[keep]; p[!is.finite(p) | p<0 | p>1] <- NA_real_
      list(rejected=as.numeric(p<.05),tests=details$tests,warnings=details$warnings,version=details$version,mode=mode)
    },error=function(e){errors[mode] <<- conditionMessage(e); NULL})
  }
  list(metrics=result,errors=errors)
}

run_scientific_scenario <- function(sc,reps=2000L,nsim=500L) {
  stopifnot(nrow(sc)==1L, length(reps)==1L, is.finite(reps), reps>=1, reps==floor(reps), reps<=1e6,
    length(nsim)==1L,is.finite(nsim),nsim>=2,nsim==floor(nsim))
  old <- if(exists(".Random.seed",.GlobalEnv,inherits=FALSE)) get(".Random.seed",.GlobalEnv) else NULL
  kind <- RNGkind(); on.exit({do.call(RNGkind,as.list(kind)); if(is.null(old)) {if(exists(".Random.seed",.GlobalEnv,inherits=FALSE)) rm(".Random.seed",envir=.GlobalEnv)} else assign(".Random.seed",old,.GlobalEnv)},add=TRUE)
  set.seed(sc$seed,kind="Mersenne-Twister",normal.kind="Inversion",sample.kind="Rejection")
  seeds <- sample.int(2147483646L,as.integer(reps),replace=FALSE)
  rows <- vector("list",reps)
  required <- c(if(sc$block_effect=="random") "glmmTMB",if(sc$module=="inference") c("emmeans","multcompView") else "DHARMa")
  missing <- required[!vapply(required,requireNamespace,logical(1),quietly=TRUE)]
  if(length(missing)) return(list(status="missing_dependency",missing=missing,attempted=0L,requested=reps))
  for(i in seq_len(reps)) {
    set.seed(seeds[i]); warnings <- character()
    z <- tryCatch(withCallingHandlers({
      g <- validation_data(sc); fit <- validation_fit(sc,g$data)
      warnings <- unique(c(warnings, fit$warnings))
      if(!isTRUE(fit$convergence$admissible)) stop(paste("Inadmissible fit:",paste(fit$convergence$messages,collapse="; ")))
      result <- if(sc$module=="inference") validation_inference(fit,g$truth) else validation_dharma(fit,seeds[i],nrow(g$data),nsim)
      result$convergence <- fit$convergence
      result
    },warning=function(w){warnings <<- c(warnings,conditionMessage(w)); invokeRestart("muffleWarning")}),error=function(e) list(metrics=list(),errors=c(fit=conditionMessage(e))))
    rows[[i]] <- c(list(rep=i,seed=seeds[i],warnings=warnings),z)
  }
  pull <- function(fun) vapply(rows,function(z){v <- fun(z$metrics); if(length(v)==1L) as.numeric(v) else NA_real_},numeric(1))
  summary <- list(); add <- function(name,x,limit,direction="upper",bounded=FALSE){summary[[name]] <<- cbind(metric=name,validation_mc(x,limit,direction,bounded))}
  add("fit_failure",vapply(rows,function(z) "fit" %in% names(z$errors),logical(1)),.05)
  if(sc$module=="inference") {
    for(a in c("none","holm","BH","BY","tukey","dunnett")) {
      metric <- if(sc$effect==0 || !a %in% c("BH","BY")) "false_reject" else "fdp"
      x <- pull(function(m) m[[a]][metric]); bounded <- metric=="fdp"
      if(a!="none") add(paste(a,metric,sep="_"),x,.075,bounded=bounded)
      else {add("none_false_reject_descriptive",x,1); summary[["none_false_reject_descriptive"]]$gate <- "descriptive"}
      if(sc$effect!=0) {nm <- paste0(a,"_power"); add(nm,pull(function(m)m[[a]]["power"]),0,"lower",TRUE); summary[[nm]]$gate <- "descriptive"}
    }
    add("pointwise_coverage",pull(function(m)m$coverage),.925,"lower")
    add("cld_mismatch",pull(function(m)m$cld_mismatch),.005)
  } else {
    for(mode in c("conditional","unconditional")) for(j in seq_len(3L)) {
      nm <- paste(mode,c("uniformity","dispersion","zeros")[j],sep="_")
      add(nm,pull(function(m)m[[mode]]$rejected[j]),if(sc$fault=="none") .075 else 0,if(sc$fault=="none") "upper" else "lower")
      if(sc$fault!="none" || mode=="unconditional") summary[[nm]]$gate <- "descriptive"
    }
  }
  list(status="completed_runner",attempted=reps,requested=reps,scenario=sc,nsim=nsim,replicates=rows,summary=do.call(rbind,summary),session=utils::sessionInfo())
}

agri_run_scientific_validation <- function(reps=2000L, nsim=500L, ids=NULL, output_dir="scientific_validation_02c",
  grid=system.file("simulation","scientific_grid_02C.csv",package="agriGLMflow")) {
  sc <- utils::read.csv(grid,stringsAsFactors=FALSE)
  stopifnot(!anyDuplicated(sc$id),!anyDuplicated(sc$seed))
  if(!is.null(ids)) {stopifnot(all(ids %in% sc$id)); sc <- sc[sc$id %in% ids,,drop=FALSE]}
  stopifnot(nrow(sc)>0)
  dir.create(output_dir,recursive=TRUE,showWarnings=FALSE)
  manifest <- lapply(seq_len(nrow(sc)),function(i){
    z <- tryCatch(run_scientific_scenario(sc[i,,drop=FALSE],reps,nsim),error=function(e)list(status="failed",error=conditionMessage(e)))
    saveRDS(z,file.path(output_dir,paste0(sc$id[i],".rds")))
    if(!is.null(z$summary)) utils::write.csv(z$summary,file.path(output_dir,paste0(sc$id[i],"_metrics.csv")),row.names=FALSE)
    data.frame(id=sc$id[i],seed=sc$seed[i],requested=reps,nsim=nsim,status=z$status,note=paste(c(z$missing,z$error),collapse="; "))
  })
  manifest <- do.call(rbind,manifest); utils::write.csv(manifest,file.path(output_dir,"manifest.csv"),row.names=FALSE); invisible(manifest)
}
