# Supplement to the frozen simulation battery. Run after installing the candidate.
# Fixed-block factorial, conditional link-scale truth, no model selection.
run_factorial_cld_05c <- function(reps=2000L, output_dir="factorial_cld_05c", ids=NULL) {
  stopifnot(length(reps)==1L,is.finite(reps),reps>=1,reps==floor(reps))
  for (p in c("agriGLMflow","emmeans","multcompView"))
    if (!requireNamespace(p,quietly=TRUE)) stop("Missing dependency: ",p)
  path <- system.file("simulation","14_scientific_validation.R",package="agriGLMflow")
  env <- new.env(); sys.source(path,envir=env)
  grid <- expand.grid(family=c("poisson","binomial"),blocks=c(3L,4L,6L,10L,20L),
    effect=c(0,.5),method=c("holm","BH","BY"),stringsAsFactors=FALSE)
  grid$id <- sprintf("CLD05C_%03d",seq_len(nrow(grid))); grid$seed <- 505300L+seq_len(nrow(grid))
  if(!is.null(ids)) {stopifnot(all(ids %in% grid$id)); grid <- grid[grid$id %in% ids,,drop=FALSE]}
  stopifnot(nrow(grid)>0)
  old <- if(exists(".Random.seed",.GlobalEnv,inherits=FALSE)) get(".Random.seed",.GlobalEnv) else NULL
  kind <- RNGkind(); on.exit({do.call(RNGkind,as.list(kind)); if(is.null(old)) {
    if(exists(".Random.seed",.GlobalEnv,inherits=FALSE)) rm(".Random.seed",envir=.GlobalEnv)
  } else assign(".Random.seed",old,.GlobalEnv)},add=TRUE)
  dir.create(output_dir,recursive=TRUE,showWarnings=FALSE)
  for(j in seq_len(nrow(grid))) {
    sc <- grid[j,,drop=FALSE]
    set.seed(sc$seed,kind="Mersenne-Twister",normal.kind="Inversion",sample.kind="Rejection")
    seeds <- sample.int(2147483646L,reps,replace=FALSE)
    rows <- lapply(seq_len(reps),function(i) {
      set.seed(seeds[i]); warnings <- character()
      z <- tryCatch(withCallingHandlers({
        d <- expand.grid(a=factor(1:3),b=factor(1:2),c=factor(1:2),block=factor(seq_len(sc$blocks)))
        eta <- sc$effect*(d$a==3 & d$b==2) + stats::rnorm(sc$blocks,sd=.4)[d$block]
        d$n <- 40L
        d$y <- if(sc$family=="poisson") stats::rpois(nrow(d),exp(1.5+eta)) else stats::rbinom(nrow(d),d$n,stats::plogis(-1+eta))
        m <- agriGLMflow::agri_model(d,formula=if(sc$family=="poisson") y~block+a*b*c else cbind(y,n-y)~block+a*b*c,
          family=sc$family,engine="stats")
        tab <- agriGLMflow::agri_factorial_cld(m,c("a","b","c"),scope="global",adjust=sc$method)
        p <- attr(tab,"agri_cld_pair_ledger"); f <- attr(tab,"agri_cld_families"); L <- attr(tab,"agri_cld_membership")
        if(nrow(p)!=24L || any(p$pair_status!="computed") || any(!is.finite(p$p.value))) stop("Incomplete planned family")
        truth <- vapply(seq_len(nrow(p)),function(k) {
          fr <- f[match(p$family_id[k],f$family_id),,drop=FALSE]; a <- b <- as.list(fr[c("a","b","c")]);
          a[[p$focal[k]]] <- p$level_1[k]; b[[p$focal[k]]] <- p$level_2[k]
          sc$effect*(as.numeric(a$a=="3" & a$b=="2")-as.numeric(b$a=="3" & b$b=="2"))
        },numeric(1))
        shared <- vapply(seq_len(nrow(p)),function(k){M <- L[[as.character(p$family_id[k])]]$matrix
          any(M[p$level_1[k],] & M[p$level_2[k],])},logical(1))
        mm <- env$validation_fdp(p$p.value,truth)
        list(failure=0,fdp=unname(mm["fdp"]),fwer=unname(mm["false_reject"]),mismatch=as.numeric(any(shared!=(p$p.value>=.05))),error="")
      },warning=function(w){warnings <<- c(warnings,conditionMessage(w)); invokeRestart("muffleWarning")}),
        error=function(e) list(failure=1,fdp=NA_real_,fwer=NA_real_,mismatch=NA_real_,error=conditionMessage(e)))
      as.data.frame(c(list(rep=i,seed=seeds[i],warnings=paste(warnings,collapse="; ")),z),stringsAsFactors=FALSE)
    })
    rows <- do.call(rbind,rows)
    metric <- if(sc$method=="holm" || sc$effect==0) "fwer" else "fdp"
    metrics <- rbind(cbind(metric="failure",env$validation_mc(rows$failure,.05)),
      cbind(metric=metric,env$validation_mc(rows[[metric]],.075,bounded_mean=metric=="fdp")),
      cbind(metric="mismatch",env$validation_mc(rows$mismatch,.005)))
    saveRDS(list(scenario=sc,replicates=rows,metrics=metrics,session=utils::sessionInfo()),file.path(output_dir,paste0(sc$id,".rds")))
    utils::write.csv(metrics,file.path(output_dir,paste0(sc$id,"_metrics.csv")),row.names=FALSE)
  }
  utils::write.csv(grid,file.path(output_dir,"manifest.csv"),row.names=FALSE)
  invisible(grid)
}
