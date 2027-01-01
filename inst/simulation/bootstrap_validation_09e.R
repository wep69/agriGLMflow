# Source after installing agriGLMflow. Each task has its own evidence files.
# Execution status is not a statistical gate result.
run_bootstrap_validation_09e <- function(tasks, output_dir, mode = c("smoke", "full")) {
  mode <- match.arg(mode)
  available <- c("reference", "distribution", "emmeans", "factorial")
  stopifnot(is.character(tasks), length(tasks) > 0L, !anyNA(tasks), !anyDuplicated(tasks), all(tasks %in% available))
  if (!requireNamespace("agriGLMflow", quietly = TRUE)) stop("Install the candidate before validation.")
  if (file.exists(output_dir)) stop("Use a new output directory to preserve earlier evidence.")
  if (!dir.create(output_dir, recursive = TRUE)) stop("Cannot create output directory.")
  nsim <- if (mode == "full") 2000L else 2L
  B <- if (mode == "full") 2000L else 500L
  records <- list()
  scripts <- c(reference="bootstrap_coverage_09b.R", distribution="bootstrap_coverage_09c.R",
    emmeans="bootstrap_emmeans_09d.R", factorial="factorial_cld_05c.R")
  for (task in tasks) {
    warns <- character()
    ans <- tryCatch(withCallingHandlers({
      e <- new.env(parent = globalenv())
      f <- system.file("simulation", scripts[[task]], package = "agriGLMflow")
      if (!nzchar(f)) stop("Missing installed simulation script: ", scripts[[task]])
      sys.source(f, envir = e)
      switch(task,
        reference = e$run_bootstrap_coverage_09b(nsim=nsim, B=B, blocks=if(mode=="full") c(3L,4L,6L,10L,20L) else 6L),
        distribution = e$run_distribution_coverage_09c(nsim=nsim, B=B),
        emmeans = e$run_bootstrap_emmeans_09d(nsim=nsim, B=B, blocks=if(mode=="full") c(3L,4L,6L,10L,20L) else 6L),
        factorial = e$run_factorial_cld_05c(reps=nsim, output_dir=file.path(output_dir,"factorial"), ids=if(mode=="smoke") "CLD05C_001" else NULL))
    }, warning=function(w) { warns <<- c(warns,conditionMessage(w)); invokeRestart("muffleWarning") }), error=identity)
    fail <- inherits(ans,"error")
    saveRDS(list(task=task, mode=mode, result=if(fail) NULL else ans, error=if(fail) conditionMessage(ans) else NULL,
      warnings=unique(warns), session=utils::sessionInfo(), version=as.character(utils::packageVersion("agriGLMflow"))), file.path(output_dir,paste0(task,".rds")))
    if (!fail && is.list(ans) && is.data.frame(ans$summary)) utils::write.csv(ans$summary,file.path(output_dir,paste0(task,"_summary.csv")),row.names=FALSE)
    records[[task]] <- data.frame(task=task,mode=mode,status=if(fail) "execution_failed" else "executed_not_certified",
      reason=if(fail) conditionMessage(ans) else "Inspect individual scenario gates and failure ledgers.", stringsAsFactors=FALSE)
    utils::write.csv(do.call(rbind,records),file.path(output_dir,"execution_manifest.csv"),row.names=FALSE)
  }
  invisible(do.call(rbind,records))
}
