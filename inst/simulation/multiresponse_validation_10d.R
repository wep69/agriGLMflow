# Run only after installing the exact development candidate. No release certification.
# Per-scenario bounds are not a simultaneous confidence statement over the grid.
summarise_multiresponse_gates_10d <- function(ledger, min_n = 2000L,
    tolerance = .075, failure_limit = .05, confidence = .95) {
  stopifnot(is.data.frame(ledger), nrow(ledger) > 0L,
    all(c("scenario", "method", "replicate", "valid", "FDP", "FWER_event") %in% names(ledger)),
    !anyNA(ledger[c("scenario", "method", "replicate", "valid")]),
    !anyDuplicated(ledger[c("scenario", "method", "replicate")]),
    all(is.finite(ledger$FDP[ledger$valid])),
    all(ledger$FDP[ledger$valid] >= 0 & ledger$FDP[ledger$valid] <= 1),
    !anyNA(ledger$FWER_event[ledger$valid]))
  rows <- lapply(split(ledger, list(ledger$scenario, ledger$method), drop = TRUE), function(x) {
    n <- nrow(x); failed <- sum(!x$valid); method <- as.character(x$method[1L])
    metric <- if (method %in% c("BH", "BY")) "FDR" else "FWER"
    # Hoeffding for bounded FDP; exact binomial for binary FWER and failures.
    # Missing values can contribute any value in [0,1]. Treat failures explicitly.
    if (metric == "FDR") {
      total <- sum(x$FDP[x$valid]); radius <- sqrt(log(2/(1-confidence))/(2*n))
      lower <- max(0, total/n-radius); upper <- min(1, (total+failed)/n+radius)
    } else {
      total <- sum(x$FWER_event[x$valid]);
      lower <- stats::binom.test(total,n,conf.level=confidence)$conf.int[1L]
      upper <- stats::binom.test(total+failed,n,conf.level=confidence)$conf.int[2L]
    }
    fc <- stats::binom.test(failed,n,conf.level=confidence)$conf.int
    decision <- if(n < min_n) "preliminary" else if(lower > tolerance || fc[1L] > failure_limit) "fail" else
      if(upper <= tolerance && fc[2L] <= failure_limit) "meets_pointwise_gate" else "inconclusive"
    data.frame(scenario=x$scenario[1L], method=method, metric=metric, requested=n,
      valid=n-failed, failure_rate=failed/n, failure_lower=fc[1L], failure_upper=fc[2L],
      metric_min=total/n, metric_max=(total+failed)/n, lower=lower, upper=upper,
      tolerance=tolerance, failure_limit=failure_limit, decision=decision,
      stringsAsFactors=FALSE)
  })
  out <- do.call(rbind,rows); rownames(out) <- NULL; out
}

run_multiresponse_validation_10d <- function(output_dir, mode=c("smoke","full")) {
  mode <- match.arg(mode)
  if (!requireNamespace("agriGLMflow",quietly=TRUE)) stop("Install the candidate first.")
  if (file.exists(output_dir) || !dir.create(output_dir,recursive=TRUE)) stop("Use a new evidence directory.")
  version <- as.character(utils::packageVersion("agriGLMflow"))
  records <- list()
  run <- function(task, fun) {
    warns <- character()
    ans <- tryCatch(withCallingHandlers(fun(), warning=function(w) {
      warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning")
    }), error=identity)
    fail <- inherits(ans,"error")
    saveRDS(list(task=task,mode=mode,version=version,result=if(fail) NULL else ans,
      error=if(fail) conditionMessage(ans) else NULL,warnings=unique(warns),session=utils::sessionInfo()),
      file.path(output_dir,paste0(task,".rds")))
    records[[task]] <<- data.frame(task=task, mode=mode,
      status=if(fail) "execution_failed" else "executed_review_required",
      reason=if(fail) conditionMessage(ans) else "Inspect evidence and remaining gates.")
    utils::write.csv(do.call(rbind,records),file.path(output_dir,"execution_manifest.csv"),row.names=FALSE)
    invisible(ans)
  }
  run("serial_psock",function() {
    d <- data.frame(trt=factor(rep(c("A","B"),each=8)),
      y=c(2,3,5,4,3,6,7,5,5,8,7,4,6,9,6,8),
      z=c(3,5,4,6,5,4,3,6,7,8,6,7,8,9,5,7), n=12L)
    d$bad <- d$y; d$bad[1L] <- NA
    h <- lapply(c("y","z"),function(nm) list(response=nm,source="anova",keys=c(source="trt",component="conditional")))
    names(h) <- c("H1","H2")
    args <- list(data=d,responses=c("y","z","bad"),treatment="trt",seed=123L,
      response_args=list(y=list(family="poisson"),z=list(family="binomial",denominator="n"),bad=list(family="poisson")),
      workflow_args=list(posthoc=FALSE,anova_args=list(type="I",test="LR")),
      adjustment_args=list(hypotheses=h,adjust="BY"))
    a <- do.call(agriGLMflow::agri_multiresponse,args)
    b <- do.call(agriGLMflow::agri_multiresponse,c(args,list(workers=2L)))
    checks <- c(identical(a$seeds,b$seeds),identical(a$ledger$status,b$ledger$status),
      all(a$ledger$status[1:2] %in% c("returned","partial")),
      identical(a$ledger$status[3L],"blocked"),
      identical(a$adjustment$status,"computed"),
      isTRUE(all.equal(a$adjustment$table,b$adjustment$table,tolerance=1e-8)),
      isTRUE(all.equal(lapply(a$results,function(w) if (is.data.frame(w$anova)) as.list(w$anova) else NULL),
        lapply(b$results,function(w) if (is.data.frame(w$anova)) as.list(w$anova) else NULL),tolerance=1e-8)))
    names(checks) <- c("seeds","statuses","valid_fits","blocked_response","computed_adjustment","adjustment_agreement","anodev_agreement")
    list(checks=checks, all_pass=all(checks), serial=a$ledger, parallel=b$ledger,
      serial_adjustment=a$adjustment$table, parallel_adjustment=b$adjustment$table)
  })
  run("multiplicity",function() {
    e <- new.env(parent=globalenv())
    f <- system.file("simulation","multiresponse_fdr_10b.R",package="agriGLMflow")
    if (!nzchar(f)) stop("Missing simulation script.")
    sys.source(f,envir=e)
    a <- if(mode=="full") e$run_multiresponse_fdr_10b() else e$run_multiresponse_fdr_10b(nsim=2L,blocks=6L,rho=0)
    gates <- summarise_multiresponse_gates_10d(a$ledger)
    utils::write.csv(a$summary,file.path(output_dir,"multiplicity_summary.csv"),row.names=FALSE)
    utils::write.csv(gates,file.path(output_dir,"multiplicity_gates.csv"),row.names=FALSE)
    list(simulation=a,gates=gates)
  })
  invisible(do.call(rbind,records))
}
